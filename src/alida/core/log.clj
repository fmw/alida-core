(ns alida.core.log
  "mulog events with caller-chosen names. An application sets
   :alida/event-names in its system map, {component {:namespace :prefix}}, so
   that its log queries and alerts keep matching events emitted from here."
  (:require [com.brunobonacci.mulog.core :as mulog-core]))

(def default-event-names
  {:retry {:namespace "alida.core.retry"}
   :verify {:namespace "alida.core.verify"}})

(defn event-name
  [sys component suffix]
  (let [{:keys [namespace prefix]} (get-in sys [:alida/event-names component]
                                           (default-event-names component))]
    (keyword namespace (str prefix (name suffix)))))

(defn event!
  "Log `suffix` for `component` with the caller's `fields` and the given pairs.
   :mulog/namespace is the event's namespace rather than this one."
  [sys component suffix fields & pairs]
  (let [event (event-name sys component suffix)]
    (mulog-core/log* mulog-core/*default-logger*
                     event
                     (merge {:mulog/namespace (namespace event)}
                            fields
                            (apply hash-map pairs)))))
