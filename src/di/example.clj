(ns di.example
  "Демонстрация возможностей DI-контейнера.

  Запуск: `lein run`."
  (:require [di.core :as di])
  (:import [demo AuditLogger FakeGateway MemoryAuditLogger PaymentGateway StripeGateway])
  (:gen-class))

(defprotocol NotificationService
  "Протокол сервиса отправки уведомлений."
  (notify [this message] "Отправляет текстовое уведомление `message`."))

(defrecord ConsoleNotifier [prefix initialized? messages]
  NotificationService
  (notify [_ message]
    (let [text (str prefix " " message)]
      (swap! messages conj text)
      (println "  [NOTIFY]" text)
      text)))

(defrecord OrderService [notifier gateway logger env]
  Object
  (toString [_]
    (str "OrderService{env=" env ", notifier-ready?=" (:initialized? notifier) "}")))

(defrecord CycleA [b])
(defrecord CycleB [a])

(defn place-order
  "Оформляет заказ, используя внедрённые зависимости `defrecord`:
  протокол Clojure (`NotificationService`) и Java-интерфейсы (`PaymentGateway`, `AuditLogger`)."
  [^OrderService service item amount-cents]
  (let [tx-id (.charge ^PaymentGateway (:gateway service) amount-cents)
        msg   (str "Заказ '" item "' оплачен (" tx-id ", env=" (:env service) ")")]
    (.log ^AuditLogger (:logger service) msg)
    (notify (:notifier service) msg)
    tx-id))

(def demo-config
  "Пример декларативной конфигурации контейнера на Clojure."
  {:notifier      {:record         ConsoleNotifier
                   :props          {:prefix "[SHOP]"}
                   :scope          :singleton
                   :post-construct (fn [n]
                                     (println "  [@PostConstruct] ConsoleNotifier")
                                     (assoc n
                                            :initialized? true
                                            :messages (atom [])))
                   :pre-destroy    (fn [_]
                                     (println "  [@PreDestroy] ConsoleNotifier"))}

   :gateway       {:class StripeGateway
                   :scope :singleton}

   :audit-logger  {:class          MemoryAuditLogger
                   :deps           [PaymentGateway]
                   :scope          :singleton
                   :post-construct (fn [^MemoryAuditLogger logger]
                                     (println "  [@PostConstruct] MemoryAuditLogger")
                                     (.init logger))
                   :pre-destroy    (fn [^MemoryAuditLogger logger]
                                     (println "  [@PreDestroy] MemoryAuditLogger")
                                     (.shutdown logger))}

   :order-service {:record OrderService
                   :deps   {:notifier NotificationService
                            :gateway  PaymentGateway
                            :logger   AuditLogger}
                   :props  {:env "prod"}
                   :scope  :prototype}})

(defn -main
  "Точка входа для демонстрации основных сценариев работы DI-контейнера."
  [& _args]
  (println "=== 1. Основной сценарий (протоколы, defrecord, Java-интерфейсы, lifecycle) ===")
  (di/with-container [c demo-config]
    (di/start! c)
    (let [s1 (di/get-bean c :order-service)
          s2 (di/get-bean c :order-service)
          ^MemoryAuditLogger logger (di/get-bean c AuditLogger)]
      (println "  s1 =" (str s1))
      (println "  prototype (s1 и s2 разные?):" (not (identical? s1 s2)))
      (println "  singleton notifier общий?:" (identical? (:notifier s1) (:notifier s2)))
      (println "  тот же StripeGateway внутри Java-класса и defrecord?:"
               (identical? (:gateway s1) (.getGateway logger)))
      (place-order s1 "Книга по Clojure" 1990)
      (println "  Записи в AuditLogger:" (vec (.getEntries logger))))
    (println "  Выход из with-container -> вызов @PreDestroy в порядке LIFO:"))

  (println "\n=== 2. Обнаружение циклической зависимости ===")
  (di/with-container [c {:a {:record CycleA :deps {:b :b}}
                         :b {:record CycleB :deps {:a :a}}}]
    (try
      (di/get-bean c :a)
      (catch clojure.lang.ExceptionInfo e
        (println "  Перехвачено:" (.getMessage e)))))

  (println "\n=== 3. Неоднозначность интерфейса и выбор по квалификатору (:id) ===")
  (di/with-container [c {:stripe {:class StripeGateway}
                         :fake   {:class FakeGateway}}]
    (try
      (di/get-bean c PaymentGateway)
      (catch clojure.lang.ExceptionInfo e
        (println "  Перехвачено:" (.getMessage e))))
    (println "  Явный выбор :fake ->" (.charge ^PaymentGateway (di/get-bean c :fake) 500))))