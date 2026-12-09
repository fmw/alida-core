(ns alida.core.ledger-test
  (:require [alida.core.ledger :as ledger]
            [clojure.test :refer [deftest is]]))

(deftest the-default-spec-is-valid
  (is (= ledger/default-spec (ledger/require-spec! ledger/default-spec))))

(deftest malformed-specs-fail-before-any-sql
  (doseq [[change message] [[{:statuses #{}} #":statuses must be"]
                            [{:initial-status "queued"} #":initial-status must be one of"]
                            [{:error-status "failed"} #":error-status must be one of"]
                            [{:finished-statuses #{}} #":finished-statuses must be a non-empty subset"]
                            [{:active-statuses #{"queued"}} #":active-statuses must be a non-empty subset"]
                            [{:status-timestamps {"archived" "archived_at"}} #":status-timestamps keys"]
                            [{:lock-namespace ""} #":lock-namespace"]
                            [{:list-columns []} #":list-columns"]
                            [{:status-timestamps {"complete" "done at"}} #"Invalid SQL identifier"]
                            [{:scope-column nil} #":scope-column must be"]
                            [{:actor ""} #":actor must be"]
                            [{:scale {:verdicts ["pass"]}} #"Invalid verdict scale"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          message
                          (ledger/update-run-status! :ds
                                                     (merge ledger/default-spec change)
                                                     (random-uuid)
                                                     "complete"))
        (pr-str change))))
