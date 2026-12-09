(ns alida.core.verify-test
  (:require [alida.core.attestation :as attestation]
            [alida.core.llm.openai]
            [alida.core.verify :as verify]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [com.brunobonacci.mulog.core :as mulog-core]))

(def policy
  {:system-prompt "Judge the supplied input."
   :prose-summary {:system-prompt "Summarize the supplied results."
                   :version "3"}})

(def provider-cfg
  {:provider "openai"
   :model "gpt-test"
   :api_key "test-key"
   :inter_prompt_delay_ms 25
   :attestations {:enabled false}})

(defn- verdict-response
  [verdict reasoning]
  {:status 200
   :body (json/write-str
          {:choices [{:message {:content (json/write-str {:verdict verdict
                                                          :reasoning reasoning})}}]})})

(defn- fake-sys
  [responses requests sleeps]
  {:alida/http-request (fn [request]
                         (swap! requests conj (json/read-str (:body request) :key-fn keyword))
                         (let [response (first @responses)]
                           (swap! responses subvec 1)
                           response))
   :alida/sleep #(swap! sleeps conj %)})

(defn- system-prompts
  [requests]
  (mapv #(get-in % [:messages 0 :content]) requests))

(deftest provider-results-are-combined-across-prompts
  (let [requests (atom [])
        sleeps (atom [])
        result (verify/resolve-llm-verification!
                (fake-sys (atom [(verdict-response "pass" "First is fine.")
                                 (verdict-response "caution" "Review the second.")])
                          requests
                          sleeps)
                :ds
                provider-cfg
                policy
                {:run-id "run-1"}
                ["first prompt" "second prompt"])]
    (is (= "provider" (:source result)))
    (is (nil? (:attestor result)))
    (is (= 64 (count (:verification-input-hash result))))
    (is (= "caution" (get-in result [:llm-result :verdict])))
    (is (= ["Judge the supplied input." "Judge the supplied input."]
           (system-prompts @requests)))
    (is (= [25] @sleeps))))

(deftest prose-synthesis-summarizes-three-review-reasons
  (let [requests (atom [])
        responses (atom [(verdict-response "caution" "Review A.")
                         (verdict-response "caution" "Review B.")
                         (verdict-response "fail" "C is broken.")
                         (verdict-response "fail" "A, B and C need attention.")])
        result (verify/complete-prompts! (fake-sys responses requests (atom []))
                                         provider-cfg
                                         policy
                                         {}
                                         ["a" "b" "c"])]
    (is (= "Summarize the supplied results." (last (system-prompts @requests))))
    (is (= (str "3 verification batches reviewed: 2 flagged for review; 1 failed."
                "\n\nReview summary:\nA, B and C need attention.")
           (:reasoning result)))
    (is (= "3" (get-in result [:raw_response :prose_summary_version])))
    (testing "a policy without :prose-summary makes no synthesis call"
      (let [requests (atom [])]
        (verify/complete-prompts! (fake-sys (atom [(verdict-response "caution" "Review A.")
                                                   (verdict-response "caution" "Review B.")
                                                   (verdict-response "fail" "C is broken.")])
                                            requests
                                            (atom []))
                                  provider-cfg
                                  (dissoc policy :prose-summary)
                                  {}
                                  ["a" "b" "c"])
        (is (= 3 (count @requests)))))))

(deftest failed-prose-synthesis-keeps-the-combined-result
  (let [responses (atom [(verdict-response "caution" "Review A.")
                         (verdict-response "caution" "Review B.")
                         (verdict-response "fail" "C is broken.")
                         {:status 400 :body "{}"}])
        result (verify/complete-prompts! (fake-sys responses (atom []) (atom []))
                                         provider-cfg
                                         policy
                                         {}
                                         ["a" "b" "c"])]
    (is (= "fail" (:verdict result)))
    (is (nil? (get-in result [:raw_response :prose_summary])))))

(deftest attested-results-skip-the-provider
  (with-redefs [attestation/find-result
                (fn [ds cfg given-policy input-hash]
                  (is (= :ds ds))
                  (is (= provider-cfg cfg))
                  (is (= policy given-policy))
                  (is (= 64 (count input-hash)))
                  {:llm-result {:verdict "pass"
                                :reasoning "Previously verified"
                                :raw_response {:verdict "pass"}}
                   :source "trusted:pre-production"
                   :attestor "pre-production"})]
    (let [requests (atom [])
          result (verify/resolve-llm-verification! (fake-sys (atom []) requests (atom []))
                                                   :ds
                                                   provider-cfg
                                                   policy
                                                   {}
                                                   ["prompt"])]
      (is (= "trusted:pre-production" (:source result)))
      (is (= "pass" (get-in result [:llm-result :verdict])))
      (is (= [] @requests)))))

(deftest final-verdict-applies-the-policy-rule
  (is (= "caution" (verify/final-verdict policy "pass" nil)))
  (is (= "fail" (verify/final-verdict policy "pass" "fail")))
  (is (= "pass"
         (verify/final-verdict (assoc policy :final-verdict (fn [_scale _deterministic llm] (or llm "pass")))
                               "fail"
                               nil))))

(deftest review-events-use-the-configured-names-and-fields
  (let [events (atom [])]
    (with-redefs [mulog-core/log* (fn [_logger event-name pairs]
                                    (swap! events conj [event-name (select-keys pairs [:index-name :run-id])]))]
      (verify/complete-prompts!
       (assoc (fake-sys (atom [(verdict-response "pass" "Fine.")]) (atom []) (atom []))
              :alida/event-names {:verify {:namespace "alida.crawl" :prefix "verification-"}})
       provider-cfg
       policy
       {:index-name "docs" :run-id "run-1"}
       ["prompt"]))
    (is (= [[:alida.crawl/verification-prompt-start {:index-name "docs" :run-id "run-1"}]]
           @events))))

(deftest provider-errors-keep-their-established-type
  (let [e (try
            (verify/complete-prompts! (fake-sys (atom [{:status 400 :body "{}"}]) (atom []) (atom []))
                                      provider-cfg
                                      policy
                                      {}
                                      ["prompt"])
            nil
            (catch clojure.lang.ExceptionInfo e e))]
    (is (= :alida.verify/http-error (:type (ex-data e))))))
