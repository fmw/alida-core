(ns alida.core.system
  (:require [com.brunobonacci.mulog :as u]
            [integrant.core :as ig]))

(defn system-config
  "Integrant config for the shared keys. `load-config` is the application's
   loader: it receives the config path and returns the validated config."
  [config-path load-config]
  {:alida/config {:path config-path
                  :load load-config}
   :alida/log {:type :console-json}})

(defmethod ig/init-key :alida/config
  [_ {:keys [path load]}]
  (load path))

(defmethod ig/init-key :alida/log
  [_ opts]
  (u/start-publisher! opts))

(defmethod ig/halt-key! :alida/log
  [_ stop-publisher!]
  (when stop-publisher!
    (stop-publisher!)))
