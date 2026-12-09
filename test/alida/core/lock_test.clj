(ns alida.core.lock-test
  (:require [alida.core.lock :as lock]
            [clojure.test :refer [deftest is]]))

(deftest lock-key-is-stable
  (is (= 1849900176771858938
         (lock/lock-key "alida:index:" "support-knowledge-base"))))

(deftest lock-key-depends-on-the-namespace
  (is (not= (lock/lock-key "alida:index:" "docs")
            (lock/lock-key "alida:scope:" "docs"))))

(deftest locks-require-a-checked-out-connection
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"checked-out JDBC Connection"
                        (lock/try-lock! :datasource "alida:scope:" "docs"))))
