(ns di.core-test
  "Компонентные тесты для DI-контейнера `di.core`."
  (:require [clojure.test :refer [deftest is testing]]
            [di.core :as di])
  (:import [demo AuditLogger FakeGateway MemoryAuditLogger PaymentGateway StripeGateway]))

(defprotocol Greeter
  (greet [this who]))

(defrecord SimpleGreeter [prefix initialized?])

(extend-type SimpleGreeter
  Greeter
  (greet [this who]
    (str (:prefix this) ", " who "!")))

(defprotocol MessageBus
  (publish [this msg]))

(defrecord InMemoryBus [inbox]
  MessageBus
  (publish [_ msg]
    (swap! inbox conj msg)
    msg))

(defrecord AppService [greeter bus env])

(defrecord JavaConsumer [gateway logger env])

(defrecord NodeA [b])
(defrecord NodeB [a])
(defrecord NodeEntry [b])
(defrecord NodeLoop1 [x])
(defrecord NodeLoop2 [y])

(deftest protocol-and-defrecord-injection-test
  (testing "Внедрение зависимостей по протоколу (inline и extend-type) и статических :props в defrecord"
    (let [cfg {:greeter {:record SimpleGreeter
                         :props  {:prefix "Привет"}}
               :bus     {:record         InMemoryBus
                         :post-construct (fn [b] (assoc b :inbox (atom [])))}
               :app     {:record AppService
                         :deps   {:greeter Greeter
                                  :bus     MessageBus}
                         :props  {:env "test"}}}]
      (di/with-container [c cfg]
        (let [app (di/get-bean c :app)]
          (is (instance? AppService app))
          (is (= "test" (:env app)))
          (is (= "Привет, мир!" (greet (:greeter app) "мир")))
          (publish (:bus app) "hello")
          (is (= ["hello"] @(:inbox (di/get-bean c MessageBus)))))))))

(deftest factory-with-provides-test
  (testing "Компонент через :factory с явным :provides"
    (let [cfg {:greeter {:factory  (fn [_]
                                     (reify Greeter
                                       (greet [_ who] (str "Yo, " who))))
                         :provides [Greeter]}}]
      (di/with-container [c cfg]
        (is (= "Yo, Clojure" (greet (di/get-bean c Greeter) "Clojure")))))))

(deftest singleton-vs-prototype-test
  (testing ":singleton возвращает один и тот же экземпляр, :prototype — каждый раз новый"
    (let [cfg {:greeter {:record SimpleGreeter
                         :props  {:prefix "Hi"}
                         :scope  :singleton}
               :bus     {:record         InMemoryBus
                         :post-construct (fn [b] (assoc b :inbox (atom [])))
                         :scope          :singleton}
               :app     {:record AppService
                         :deps   {:greeter Greeter
                                  :bus     MessageBus}
                         :props  {:env "dev"}
                         :scope  :prototype}}]
      (di/with-container [c cfg]
        (let [a1 (di/get-bean c :app)
              a2 (di/get-bean c :app)]
          (is (not (identical? a1 a2)))
          (is (identical? (:greeter a1) (:greeter a2)))
          (is (identical? (:bus a1) (:bus a2))))))))

(deftest lifecycle-hooks-and-lifo-order-test
  (testing "@PostConstruct модифицирует иммутабельный defrecord, а @PreDestroy вызывается в порядке LIFO только для singleton"
    (let [events (atom [])
          cfg    {:first  {:record         SimpleGreeter
                           :props          {:prefix "1"}
                           :scope          :singleton
                           :post-construct (fn [g]
                                             (swap! events conj :init-first)
                                             (assoc g :initialized? true))
                           :pre-destroy    (fn [g]
                                             (is (true? (:initialized? g)))
                                             (swap! events conj :destroy-first))}
                  :second {:record         SimpleGreeter
                           :props          {:prefix "2"}
                           :scope          :singleton
                           :post-construct (fn [g]
                                             (swap! events conj :init-second)
                                             (assoc g :initialized? true))
                           :pre-destroy    (fn [_]
                                             (swap! events conj :destroy-second))}
                  :proto  {:record         SimpleGreeter
                           :props          {:prefix "P"}
                           :scope          :prototype
                           :post-construct (fn [g]
                                             (swap! events conj :init-proto)
                                             g)
                           :pre-destroy    (fn [_]
                                             (swap! events conj :destroy-proto))}}
          c      (di/create-container cfg)]
      (is (true? (:initialized? (di/get-bean c :first))))
      (di/get-bean c :second)
      (di/get-bean c :proto)
      (di/close! c)
      (di/close! c) ;; повторный вызов идемпотентен
      (is (= [:init-first :init-second :init-proto :destroy-second :destroy-first]
             @events))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"закрыт"
                            (di/get-bean c :first))))))

(deftest destroy-continues-on-error-test
  (testing "Ошибка в одном :pre-destroy не мешает уничтожить остальные singleton-компоненты"
    (let [destroyed (atom [])
          cfg       {:first  {:record      SimpleGreeter
                              :props       {:prefix "1"}
                              :pre-destroy (fn [_] (swap! destroyed conj :first))}
                     :second {:record      SimpleGreeter
                              :props       {:prefix "2"}
                              :pre-destroy (fn [_]
                                             (swap! destroyed conj :second)
                                             (throw (RuntimeException. "boom")))}}
          c         (di/create-container cfg)]
      (di/get-bean c :first)
      (di/get-bean c :second)
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Ошибки при закрытии"
                            (di/close! c)))
      (is (= [:second :first] @destroyed)))))

(deftest java-interface-injection-test
  (testing "Внедрение Java-классов через интерфейсы, конструктор Java и в defrecord"
    (let [cfg {:gateway  {:class StripeGateway}
               :logger   {:class          MemoryAuditLogger
                          :deps           [PaymentGateway]
                          :post-construct #(.init ^MemoryAuditLogger %)
                          :pre-destroy    #(.shutdown ^MemoryAuditLogger %)}
               :consumer {:record JavaConsumer
                          :deps   {:gateway PaymentGateway
                                   :logger  AuditLogger}
                          :props  {:env "ci"}}}
          c   (di/create-container cfg)]
      (let [consumer (di/get-bean c :consumer)
            ^MemoryAuditLogger logger (di/get-bean c AuditLogger)]
        (is (instance? StripeGateway (:gateway consumer)))
        (is (identical? (:gateway consumer) (.getGateway logger)))
        (is (true? (.isInitialized logger)))
        (is (false? (.isDestroyed logger)))
        (is (= "stripe-charged:4200" (.charge ^PaymentGateway (:gateway consumer) 4200)))
        (.log ^AuditLogger (:logger consumer) "paid")
        (is (= ["paid"] (vec (.getEntries logger))))
        (di/close! c)
        (is (true? (.isDestroyed logger)))))))

(deftest java-constructor-not-found-test
  (testing "Ошибка при отсутствии подходящего Java-конструктора"
    (di/with-container [c {:bad {:class MemoryAuditLogger}}]
      (let [ex (try (di/get-bean c :bad) nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= :constructor-not-found (:type (ex-data ex))))))))

(deftest ambiguity-and-qualifier-test
  (testing "Ошибка неоднозначности при двух реализациях интерфейса и выбор по :id"
    (di/with-container [c {:stripe {:class StripeGateway}
                           :fake   {:class FakeGateway}}]
      (is (= #{:stripe :fake} (set (di/find-ids-for-target c PaymentGateway))))
      (let [ex (try (di/get-bean c PaymentGateway) nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= :ambiguous-bean (:type (ex-data ex)))))
      (is (instance? StripeGateway (di/get-bean c :stripe)))
      (is (instance? FakeGateway (di/get-bean c :fake)))
      (is (= "fake-charged:100" (.charge ^PaymentGateway (di/get-bean c :fake) 100))))))

(deftest missing-bean-and-invalid-config-test
  (testing "Понятные ошибки для отсутствующих компонентов и некорректной конфигурации"
    (di/with-container [c {}]
      (is (= :bean-not-found (:type (try (di/get-bean c :missing) nil
                                         (catch clojure.lang.ExceptionInfo e (ex-data e))))))
      (is (= :bean-not-found (:type (try (di/get-bean c Greeter) nil
                                         (catch clojure.lang.ExceptionInfo e (ex-data e))))))
      (is (= :bean-not-found (:type (try (di/get-bean c PaymentGateway) nil
                                         (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
    (is (thrown? clojure.lang.ExceptionInfo (di/create-container {:a {:scope :invalid :class StripeGateway}})))
    (is (thrown? clojure.lang.ExceptionInfo (di/create-container {:a {}})))
    (is (thrown? clojure.lang.ExceptionInfo (di/create-container {:a {:class StripeGateway :record SimpleGreeter}})))
    (is (thrown? clojure.lang.ExceptionInfo (di/create-container {:a {:record nil}})))))

(deftest circular-dependency-test
  (testing "Прямой цикл A -> B -> A"
    (di/with-container [c {:a {:record NodeA :deps {:b :b}}
                           :b {:record NodeB :deps {:a :a}}}]
      (let [data (try (di/get-bean c :a) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :circular-dependency (:type data)))
        (is (= [:a :b :a] (:cycle data))))))

  (testing "Цикл с префиксом entry -> loop1 -> loop2 -> loop1"
    (di/with-container [c {:entry {:record NodeEntry :deps {:b :loop1}}
                           :loop1 {:record NodeLoop1 :deps {:x :loop2}}
                           :loop2 {:record NodeLoop2 :deps {:y :loop1}}}]
      (let [data (try (di/get-bean c :entry) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :circular-dependency (:type data)))
        (is (= [:loop1 :loop2 :loop1] (:cycle data))))))

  (testing "Цикл с участием prototype: p -> s -> p"
    (di/with-container [c {:p {:record NodeA :deps {:b :s} :scope :prototype}
                           :s {:record NodeB :deps {:a :p} :scope :singleton}}]
      (let [data (try (di/get-bean c :p) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :circular-dependency (:type data)))
        (is (= [:p :s :p] (:cycle data)))))))

(deftest start-fail-fast-test
  (testing "start! инициализирует только singleton-компоненты"
    (let [created (atom [])
          cfg     {:s {:record         SimpleGreeter
                       :props          {:prefix "S"}
                       :post-construct (fn [g] (swap! created conj :s) g)}
                   :p {:record         SimpleGreeter
                       :props          {:prefix "P"}
                       :scope          :prototype
                       :post-construct (fn [g] (swap! created conj :p) g)}}]
      (di/with-container [c cfg]
        (is (= c (di/start! c)))
        (is (= [:s] @created))
        (is (= #{:s :p} (di/bean-ids c)))))))

(deftest thread-safe-singleton-test
  (testing "Параллельные запросы к singleton создают ровно один экземпляр"
    (let [counter (atom 0)
          cfg     {:svc {:record         SimpleGreeter
                         :props          {:prefix "Hi"}
                         :post-construct (fn [g]
                                           (Thread/sleep 30)
                                           (swap! counter inc)
                                           g)}}]
      (di/with-container [c cfg]
        (let [futs (doall (repeatedly 8 #(future (di/get-bean c :svc))))
              objs (mapv deref futs)]
          (is (= 1 @counter))
          (is (every? #(identical? (first objs) %) objs)))))))

(deftest with-container-closes-on-exception-test
  (testing "with-container гарантированно закрывает контейнер при исключении в теле"
    (let [closed? (atom false)]
      (is (thrown? RuntimeException
                   (di/with-container [c {:s {:record      SimpleGreeter
                                              :props       {:prefix "Hi"}
                                              :pre-destroy (fn [_] (reset! closed? true))}}]
                     (di/get-bean c :s)
                     (throw (RuntimeException. "fail")))))
      (is (true? @closed?)))))