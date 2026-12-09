(ns alida.core.system-test
  (:require [alida.core.system :as system]
            [clojure.test :refer [deftest is]]
            [integrant.core :as ig]))

(deftest system-config-uses-json-console-logs
  (is (= {:type :console-json}
         (:alida/log (system/system-config "alida.yml" identity)))))

(deftest config-key-loads-with-the-application-loader
  (let [loaded (atom nil)
        sys (ig/init (system/system-config "alida.yml"
                                           (fn [path]
                                             (reset! loaded path)
                                             {:notifications {:label "test"}}))
                     [:alida/config])]
    (try
      (is (= "alida.yml" @loaded))
      (is (= {:notifications {:label "test"}} (:alida/config sys)))
      (finally
        (ig/halt! sys)))))

(deftest log-key-starts-the-json-console-publisher
  (let [sys (ig/init (system/system-config "alida.yml" identity) [:alida/log])]
    (try
      (is (fn? (:alida/log sys)))
      (finally
        (ig/halt! sys)))))
