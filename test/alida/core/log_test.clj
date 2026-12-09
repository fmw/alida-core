(ns alida.core.log-test
  (:require [alida.core.log :as log]
            [alida.core.retry :as retry]
            [clojure.test :refer [deftest is]]
            [com.brunobonacci.mulog.core :as mulog-core]))

(defn- captured-events
  [f]
  (let [events (atom [])]
    (with-redefs [mulog-core/log* (fn [_logger event-name pairs]
                                    (swap! events conj (assoc pairs :mulog/event-name event-name)))]
      (f))
    @events))

(def vector-names
  {:alida/event-names {:retry {:namespace "alida.retry"}
                       :verify {:namespace "alida.crawl" :prefix "verification-"}}})

(deftest event-names-default-to-core-namespaces
  (is (= :alida.core.verify/prompt-start (log/event-name {} :verify :prompt-start)))
  (is (= :alida.crawl/verification-prompt-start
         (log/event-name vector-names :verify :prompt-start))))

(deftest events-carry-caller-fields-and-namespace
  (is (= [{:mulog/event-name :alida.crawl/verification-attestation-reused
           :mulog/namespace "alida.crawl"
           :index-name "docs"
           :run-id "run-1"
           :attestor "candidate"}]
         (captured-events
          #(log/event! vector-names :verify :attestation-reused
                       {:index-name "docs" :run-id "run-1"}
                       :attestor "candidate")))))

(deftest retry-sleeps-log-under-the-configured-name
  (let [events (captured-events
                #(try
                   (retry/with-retries
                    (assoc vector-names :alida/sleep (fn [_]))
                    {:max_retries 2 :retry_initial_ms 1 :retry_jitter_ms 0 :operation "test"}
                    (fn [] (throw (ex-info "unavailable" {:retryable true}))))
                   (catch clojure.lang.ExceptionInfo _)))]
    (is (= [:alida.retry/retry-sleep] (mapv :mulog/event-name events)))
    (is (= "test" (:operation (first events))))))
