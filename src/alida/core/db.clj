(ns alida.core.db
  (:require [clojure.data.json :as json]
            [migratus.core :as migratus]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [com.zaxxer.hikari HikariConfig HikariDataSource]
           [java.sql Connection]
           [org.postgresql.util PGobject]))

(def jdbc-opts
  {:builder-fn rs/as-unqualified-lower-maps})

(def default-max-pool-size 10)
(def default-pool-name "alida")

(defn jsonb
  [value]
  (doto (PGobject.)
    (.setType "jsonb")
    (.setValue (if (string? value) value (json/write-str value)))))

(defn jsonb-value
  [value]
  (cond
    (instance? PGobject value)
    (json/read-str (.getValue ^PGobject value) :key-fn keyword)

    (string? value)
    (json/read-str value :key-fn keyword)

    :else value))

(defn uuid-value
  [value]
  (cond
    (uuid? value) value
    (some? value) (java.util.UUID/fromString (str value))
    :else nil))

(defn connection?
  [value]
  (instance? Connection value))

(defn with-connection
  [connectable f]
  (if (connection? connectable)
    (f connectable)
    (with-open [conn (jdbc/get-connection connectable)]
      (f conn))))

(defn text-array
  [^Connection conn values]
  (.createArrayOf conn "text" (into-array String values)))

(defn datasource
  ([database-cfg]
   (datasource database-cfg {}))
  ([{:keys [jdbc_url user username password max_pool_size read_only]}
    {:keys [pool-name]}]
   (let [cfg (HikariConfig.)]
     (.setJdbcUrl cfg jdbc_url)
     (when (or username user)
       (.setUsername cfg (or username user)))
     (when password
       (.setPassword cfg password))
     (when read_only
       (.setReadOnly cfg true))
     ;; Must comfortably exceed per-run concurrency: a run holds one connection
     ;; for its advisory lock plus a transaction connection plus its own queries,
     ;; and concurrent runs multiply that.
     (.setMaximumPoolSize cfg (or max_pool_size default-max-pool-size))
     (.setPoolName cfg (or pool-name default-pool-name))
     (HikariDataSource. cfg))))

(defn migratus-config
  "`migration-dir` is a classpath directory of migratus migrations, owned by the
   application."
  [ds migration-dir]
  {:store :database
   :migration-dir migration-dir
   :db {:datasource ds}})

(defn migrate!
  ([database-cfg migration-dir]
   (migrate! database-cfg migration-dir {}))
  ([database-cfg migration-dir datasource-opts]
   (with-open [ds (datasource database-cfg datasource-opts)]
     (migratus/migrate (migratus-config ds migration-dir)))))

(defn rollback-migration!
  ([database-cfg migration-dir]
   (rollback-migration! database-cfg migration-dir {}))
  ([database-cfg migration-dir datasource-opts]
   (with-open [ds (datasource database-cfg datasource-opts)]
     (migratus/rollback (migratus-config ds migration-dir)))))
