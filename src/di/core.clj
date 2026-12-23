(ns di.core
  "Лёгкий DI-контейнер (Dependency Injection) для Clojure.

  Поддерживает:
  - внедрение зависимостей по протоколу Clojure (`defprotocol`);
  - внедрение по идентификатору-квалификатору (ключевому слову);
  - инициализацию полей типов `defrecord` (включая вложенные зависимости и `:props`);
  - управление жизненным циклом объектов: `:singleton` (по умолчанию) и `:prototype`;
  - пользовательские хуки `:post-construct` и `:pre-destroy` (аналоги `@PostConstruct` / `@PreDestroy`);
  - обнаружение циклических зависимостей (DFS по стеку разрешения);
  - внедрение экземпляров Java-классов через их интерфейсы (Java Reflection)."
  (:require [clojure.string :as str])
  (:import [clojure.lang IPersistentMap]
           [java.lang.reflect Constructor]))

(defn protocol?
  "Возвращает `true`, если `x` является протоколом Clojure (`defprotocol`).

  Под капотом протокол представляет собой отображение с ключами `:on-interface`
  (сгенерированный Java-интерфейс) и `:sigs` (описание сигнатур методов)."
  [x]
  (and (map? x)
       (class? (:on-interface x))
       (map? (:sigs x))))

(def ^:private primitive->wrapper
  "Соответствие примитивных типов JVM их классам-обёрткам для проверки аргументов конструктора."
  {Boolean/TYPE   Boolean
   Byte/TYPE      Byte
   Character/TYPE Character
   Short/TYPE     Short
   Integer/TYPE   Integer
   Long/TYPE      Long
   Float/TYPE     Float
   Double/TYPE    Double})

(defn- arg-compatible?
  "Проверяет, можно ли передать значение `arg` в параметр конструктора типа `param-type`."
  [^Class param-type arg]
  (if (nil? arg)
    (not (.isPrimitive param-type))
    (let [^Class expected (or (primitive->wrapper param-type) param-type)]
      (.isInstance expected arg))))

(defn- instantiate-java-class
  "Создаёт экземпляр Java-класса `cls` через подходящий публичный конструктор,
  используя Java Reflection и список уже разрешённых аргументов `args`."
  [^Class cls args]
  (let [arg-count (count args)
        arg-array (object-array args)
        matches   (->> (.getConstructors cls)
                       (filter (fn [^Constructor ctor]
                                 (let [param-types (.getParameterTypes ctor)]
                                   (and (= (alength param-types) arg-count)
                                        (every? true?
                                                (map (fn [pt a] (arg-compatible? pt a))
                                                     param-types
                                                     args))))))
                       vec)]
    (cond
      (empty? matches)
      (throw (ex-info (str "Не найден подходящий конструктор для Java-класса " (.getName cls)
                           " с аргументами типов " (mapv #(when (some? %) (class %)) args))
                      {:type  :constructor-not-found
                       :class cls
                       :args  args}))

      (> (count matches) 1)
      (throw (ex-info (str "Найдено несколько подходящих конструкторов для Java-класса "
                           (.getName cls))
                      {:type         :ambiguous-constructor
                       :class        cls
                       :constructors matches}))

      :else
      (.newInstance ^Constructor (first matches) arg-array))))

(defn- instantiate-record
  "Создаёт экземпляр типа `defrecord` через его статический метод
  `create(IPersistentMap)`, передавая отображение всех инициализированных полей."
  [^Class record-class fields-map]
  (let [method (.getMethod record-class "create"
                           (into-array Class [IPersistentMap]))]
    (.invoke method nil (into-array Object [fields-map]))))

(defn- apply-post-construct
  "Вызывает хук `:post-construct`, если он задан.

  Если хук возвращает не-`nil` значение, оно становится итоговым экземпляром
  компонента (удобно для иммутабельных `defrecord`). Если возвращает `nil`
  (например, Java `void`-метод или `swap!`), сохраняется исходный экземпляр."
  [hook instance]
  (if hook
    (let [updated (hook instance)]
      (if (some? updated) updated instance))
    instance))

(defn- satisfies-target?
  "Проверяет без создания экземпляра, удовлетворяет ли описание компонента `spec`
  целевому протоколу Clojure или Java-интерфейсу/классу `target`."
  [spec target]
  (let [declared (set (:provides spec))
        cls      (or (:class spec) (:record spec))]
    (cond
      (contains? declared target)
      true

      (and (protocol? target) (class? cls))
      (extends? target cls)

      (and (class? target) (class? cls))
      (.isAssignableFrom ^Class target ^Class cls)

      :else
      false)))

(defn- validate-spec!
  "Проверяет корректность описания одного компонента `spec` при создании контейнера."
  [id spec]
  (when-not (keyword? id)
    (throw (ex-info (str "Идентификатор компонента должен быть ключевым словом, получено: " (pr-str id))
                    {:type :invalid-config :id id})))
  (when-not (map? spec)
    (throw (ex-info (str "Описание компонента " id " должно быть отображением (map)")
                    {:type :invalid-config :id id :spec spec})))
  (let [kinds (filterv #(contains? spec %) [:record :class :factory])
        scope (get spec :scope :singleton)
        deps  (:deps spec)]
    (when (not= 1 (count kinds))
      (throw (ex-info (str "Компонент " id " должен задавать ровно один способ создания: "
                           ":record, :class или :factory (задано: " kinds ")")
                      {:type :invalid-config :id id :kinds kinds})))
    (when-not (#{:singleton :prototype} scope)
      (throw (ex-info (str "Неизвестный scope для компонента " id ": " (pr-str scope)
                           ". Допустимы :singleton и :prototype.")
                      {:type :invalid-config :id id :scope scope})))
    (when (and (contains? spec :record) (not (class? (:record spec))))
      (throw (ex-info (str "Значение :record для компонента " id " должно быть классом defrecord")
                      {:type :invalid-config :id id})))
    (when (and (contains? spec :class) (not (class? (:class spec))))
      (throw (ex-info (str "Значение :class для компонента " id " должно быть Java-классом")
                      {:type :invalid-config :id id})))
    (when (and (contains? spec :factory) (not (ifn? (:factory spec))))
      (throw (ex-info (str "Значение :factory для компонента " id " должно быть вызываемым (fn/ifn)")
                      {:type :invalid-config :id id})))
    (when (and (some? (:post-construct spec)) (not (ifn? (:post-construct spec))))
      (throw (ex-info (str "Хук :post-construct для компонента " id " должен быть функцией")
                      {:type :invalid-config :id id})))
    (when (and (some? (:pre-destroy spec)) (not (ifn? (:pre-destroy spec))))
      (throw (ex-info (str "Хук :pre-destroy для компонента " id " должен быть функцией")
                      {:type :invalid-config :id id})))
    (when (and (some? (:props spec)) (not (map? (:props spec))))
      (throw (ex-info (str "Поле :props для компонента " id " должно быть отображением (map)")
                      {:type :invalid-config :id id})))
    (when (and (some? (:provides spec))
               (not (or (sequential? (:provides spec)) (set? (:provides spec)))))
      (throw (ex-info (str "Поле :provides для компонента " id " должно быть вектором или множеством")
                      {:type :invalid-config :id id})))
    (when (and (contains? spec :record) (some? deps) (not (map? deps)))
      (throw (ex-info (str "Для :record компонента " id " поле :deps должно быть отображением {поле ссылка}")
                      {:type :invalid-config :id id})))
    (when (and (contains? spec :class) (some? deps) (not (sequential? deps)))
      (throw (ex-info (str "Для :class компонента " id " поле :deps должно быть последовательностью аргументов конструктора")
                      {:type :invalid-config :id id})))
    (when (and (contains? spec :factory) (some? deps) (not (or (map? deps) (sequential? deps))))
      (throw (ex-info (str "Для :factory компонента " id " поле :deps должно быть отображением или последовательностью")
                      {:type :invalid-config :id id})))))

(defn create-container
  "Создаёт новый DI-контейнер на основе отображения конфигурации `config`.

  Ключи `config` — уникальные идентификаторы компонентов (ключевые слова),
  значения — описания компонентов со следующими полями:
  - `:record` — класс `defrecord` (инициализируется через `create(IPersistentMap)`);
  - `:class` — Java-класс (инициализируется через конструктор с помощью Reflection);
  - `:factory` — фабричная функция `(fn [resolved-deps] ...)`;
  - `:deps` — зависимости: `{:field ref}` для `:record` / `:factory` или `[ref1 ref2]` для `:class` / `:factory`.
    Каждая ссылка `ref` может быть идентификатором (keyword), протоколом Clojure или Java-интерфейсом/классом;
  - `:props` — необязательная карта статических значений полей для `:record`;
  - `:provides` — необязательный вектор или множество протоколов/интерфейсов, реализуемых компонентом
    (для `:record` и `:class` определяются автоматически, для `:factory` указываются явно);
  - `:scope` — `:singleton` (по умолчанию) или `:prototype`;
  - `:post-construct` — необязательный хук `(fn [instance] ...)` (аналог `@PostConstruct`);
  - `:pre-destroy` — необязательный хук `(fn [instance] ...)` (аналог `@PreDestroy`, вызывается для `:singleton`)."
  [config]
  (when-not (map? config)
    (throw (ex-info "Конфигурация контейнера должна быть отображением (map)"
                    {:type :invalid-config :config config})))
  (doseq [[id spec] config]
    (validate-spec! id spec))
  {:registry       config
   :singletons     (atom {})
   :creation-order (atom [])
   :closed?        (atom false)
   :lock           (Object.)})

(defn- ensure-open!
  "Проверяет, что контейнер ещё не закрыт."
  [container]
  (when @(:closed? container)
    (throw (ex-info "Контейнер уже закрыт"
                    {:type :container-closed}))))

(defn bean-ids
  "Возвращает множество идентификаторов всех зарегистрированных компонентов."
  [container]
  (set (keys (:registry container))))

(defn find-ids-for-target
  "Возвращает вектор идентификаторов компонентов, реализующих указанный протокол
  Clojure или Java-интерфейс/класс `target`."
  [container target]
  (->> (:registry container)
       (keep (fn [[id spec]]
               (when (satisfies-target? spec target)
                 id)))
       vec))

(declare resolve-ref)

(defn- resolve-deps
  "Рекурсивно разрешает зависимости компонента (отображение или последовательность)."
  [container deps stack]
  (cond
    (nil? deps)        nil
    (map? deps)        (into {} (map (fn [[k ref]] [k (resolve-ref container ref stack)])) deps)
    (sequential? deps) (mapv #(resolve-ref container % stack) deps)))

(defn- instantiate-bean
  "Создаёт новый экземпляр компонента по описанию `spec`, разрешая его зависимости
  и применяя хук `:post-construct`."
  [container spec stack]
  (let [resolved-deps (resolve-deps container (:deps spec) stack)
        raw-instance  (cond
                        (contains? spec :record)
                        (instantiate-record (:record spec)
                                            (merge {} (:props spec) resolved-deps))

                        (contains? spec :class)
                        (instantiate-java-class (:class spec)
                                                (or resolved-deps []))

                        (contains? spec :factory)
                        ((:factory spec) resolved-deps))]
    (apply-post-construct (:post-construct spec) raw-instance)))

(defn- check-cycle!
  "Проверяет, не образует ли добавление `id` к текущему стеку разрешения `stack`
  циклическую зависимость. Если образует — выбрасывает `ex-info` с цепочкой цикла."
  [id stack]
  (when (some #{id} stack)
    (let [cycle-path (conj (vec (drop-while #(not= % id) stack)) id)]
      (throw (ex-info (str "Обнаружена циклическая зависимость: "
                           (str/join " -> " (map pr-str cycle-path)))
                      {:type  :circular-dependency
                       :cycle cycle-path})))))

(defn- resolve-by-id
  "Возвращает экземпляр компонента по его идентификатору `id` с учётом `:scope`,
  потокобезопасным кэшированием `:singleton` и отслеживанием циклов через `stack`."
  [container id stack]
  (ensure-open! container)
  (let [spec (get (:registry container) id)]
    (when-not spec
      (throw (ex-info (str "Компонент с идентификатором " (pr-str id) " не зарегистрирован")
                      {:type :bean-not-found :id id})))
    (check-cycle! id stack)
    (let [scope (get spec :scope :singleton)]
      (if (= scope :singleton)
        (locking (:lock container)
          (ensure-open! container)
          (if (contains? @(:singletons container) id)
            (get @(:singletons container) id)
            (let [instance (instantiate-bean container spec (conj stack id))]
              (swap! (:singletons container) assoc id instance)
              (swap! (:creation-order container) conj id)
              instance)))
        (instantiate-bean container spec (conj stack id))))))

(defn- resolve-ref
  "Разрешает ссылку на зависимость: идентификатор (keyword), протокол Clojure
  или Java-интерфейс/класс."
  [container target stack]
  (ensure-open! container)
  (cond
    (keyword? target)
    (resolve-by-id container target stack)

    (or (protocol? target) (class? target))
    (let [matches (find-ids-for-target container target)]
      (cond
        (empty? matches)
        (throw (ex-info (str "Не найден компонент для зависимости: " (pr-str target))
                        {:type   :bean-not-found
                         :target target}))

        (> (count matches) 1)
        (throw (ex-info (str "Найдено несколько компонентов для зависимости " (pr-str target)
                             ": " (pr-str matches)
                             ". Укажите конкретный идентификатор (:id) явно.")
                        {:type       :ambiguous-bean
                         :target     target
                         :candidates matches}))

        :else
        (resolve-by-id container (first matches) stack)))

    :else
    (throw (ex-info (str "Некорректная ссылка на зависимость: " (pr-str target))
                    {:type   :invalid-dependency-ref
                     :target target}))))

(defn get-bean
  "Получает экземпляр компонента из контейнера.

  Параметр `target` может быть:
  - ключевым словом (`:order-service`) — поиск по идентификатору (квалификатору);
  - протоколом Clojure (`NotificationService`) — поиск реализации протокола;
  - Java-интерфейсом или классом (`PaymentGateway`) — поиск совместимого компонента."
  [container target]
  (resolve-ref container target []))

(defn start!
  "Предварительно инициализирует все компоненты со скоупом `:singleton`.

  Позволяет обнаружить ошибки конфигурации, отсутствующие зависимости и циклы
  при запуске приложения (fail-fast), а не при первом вызове [[get-bean]].
  Возвращает `container`."
  [container]
  (ensure-open! container)
  (doseq [[id spec] (:registry container)]
    (when (= :singleton (get spec :scope :singleton))
      (resolve-by-id container id [])))
  container)

(defn close!
  "Закрывает контейнер и вызывает хуки `:pre-destroy` для всех созданных
  `:singleton`-компонентов в порядке, обратном порядку их создания (LIFO).

  Компоненты со скоупом `:prototype` контейнером не отслеживаются (как в Spring),
  чтобы избежать утечек памяти.

  Повторный вызов безопасен (идемпотентен). Если при уничтожении одного или
  нескольких компонентов возникли исключения, остальные всё равно будут
  уничтожены, после чего будет выброшено сводное исключение `ex-info`."
  [container]
  (locking (:lock container)
    (when-not @(:closed? container)
      (reset! (:closed? container) true)
      (let [singletons @(:singletons container)
            order      (rseq @(:creation-order container))
            errors     (atom [])]
        (reset! (:singletons container) {})
        (reset! (:creation-order container) [])
        (doseq [id order]
          (when-let [destroy-fn (get-in (:registry container) [id :pre-destroy])]
            (try
              (destroy-fn (get singletons id))
              (catch Throwable t
                (swap! errors conj {:id id :error t})))))
        (when (seq @errors)
          (throw (ex-info (str "Ошибки при закрытии контейнера для компонентов: "
                               (pr-str (mapv :id @errors)))
                          {:type   :destroy-errors
                           :errors @errors}))))))
  nil)

(defmacro with-container
  "Создаёт контейнер из конфигурации `config`, связывает его с символом `sym`,
  выполняет `body` и гарантированно вызывает [[close!]] в блоке `finally`."
  [[sym config] & body]
  `(let [~sym (create-container ~config)]
     (try
       ~@body
       (finally
         (close! ~sym)))))