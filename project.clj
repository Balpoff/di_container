(defproject di-container "0.1.0-SNAPSHOT"
  :description "DI-контейнер для Clojure с поддержкой протоколов, defrecord, жизненного цикла и Java-интерфейсов"
  :dependencies [[org.clojure/clojure "1.12.8"]]
  :source-paths ["src"]
  :test-paths ["test"]
  :java-source-paths ["java"]
  :main ^:skip-aot di.example
  :jvm-opts ["-Dfile.encoding=UTF-8" "-Dstdout.encoding=UTF-8" "-Dstderr.encoding=UTF-8"]
  :plugins [[lein-codox "0.10.8"]]
  :codox {:output-path "target/doc"
          :metadata {:doc/format :markdown}
          :namespaces [di.core di.example]}
  :profiles {:uberjar {:aot :all}})