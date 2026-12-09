(ns alida.core.lock
  "PostgreSQL session-level advisory locks keyed by a namespace and a name, such
   as one lock per index or per monitored scope."
  (:require [alida.core.db :as db]
            [next.jdbc :as jdbc])
  (:import [java.nio ByteBuffer]
           [java.security MessageDigest]))

(defn lock-key
  "Return a stable signed 64-bit PostgreSQL advisory lock key. Changing either
   input changes the key, so a namespace must stay fixed once runs rely on it."
  [lock-namespace lock-name]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (str lock-namespace lock-name) "UTF-8"))]
    (.getLong (ByteBuffer/wrap digest))))

(defn- require-connection!
  [connectable]
  (when-not (db/connection? connectable)
    (throw (ex-info "Session-level advisory locks require a checked-out JDBC Connection"
                    {:type ::connection-required})))
  connectable)

(defn try-lock!
  [connectable lock-namespace lock-name]
  (:acquired
   (jdbc/execute-one!
    (require-connection! connectable)
    ["SELECT pg_try_advisory_lock(?) AS acquired" (lock-key lock-namespace lock-name)]
    db/jdbc-opts)))

(defn unlock!
  [connectable lock-namespace lock-name]
  (:released
   (jdbc/execute-one!
    (require-connection! connectable)
    ["SELECT pg_advisory_unlock(?) AS released" (lock-key lock-namespace lock-name)]
    db/jdbc-opts)))

(defn with-lock!
  "Run `f` while holding the lock on one pooled connection, or throw a
   ::locked ex-info when another session holds it."
  [connectable lock-namespace lock-name f]
  (db/with-connection connectable
    (fn [conn]
      (if (try-lock! conn lock-namespace lock-name)
        (try
          (f)
          (finally
            (unlock! conn lock-namespace lock-name)))
        (throw (ex-info (str "Already locked: " lock-name)
                        {:type ::locked
                         :lock-name lock-name
                         :lock-key (lock-key lock-namespace lock-name)}))))))

(defn locked?
  [e]
  (= ::locked (:type (ex-data e))))
