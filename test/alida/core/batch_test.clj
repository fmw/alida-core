(ns alida.core.batch-test
  (:require [alida.core.batch :as batch]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(def policy
  {:system-prompt "Judge the supplied input."
   :prose-summary {:system-prompt "Summarize the supplied results."
                   :version "3"}})

(deftest combine-single-batch-preserves-provider-reasoning
  (is (= {:verdict "caution"
          :reasoning "Review the redirect chain."
          :findings []
          :security_findings []
          :raw_response
          {:summary {:batch_count 1
                     :verdict_counts {"pass" 0 "caution" 1 "fail" 0}}
           :batches [{:verdict "caution"
                      :reasoning "Review the redirect chain."}]}}
         (batch/combine-batch-results policy
          [{:verdict "caution"
            :reasoning "Review the redirect chain."
            :findings []
            :security_findings []
            :raw_response {:verdict "caution"
                           :reasoning "Review the redirect chain."}}]))))

(deftest combine-passing-batches-retains-change-summaries-as-a-fallback
  (let [results [{:verdict "pass"
                  :reasoning "Added the English and Dutch setup guides."
                  :findings [{:type "informational"}]
                  :security_findings []
                  :raw_response {:verdict "pass"
                                 :reasoning "Added the English and Dutch setup guides."
                                 :findings [{:type "informational"}]}}
                 {:verdict "pass"
                  :reasoning "Updated billing terms in three locales."
                  :findings [{:type "informational"}]
                  :security_findings []
                  :raw_response {:verdict "pass"
                                 :reasoning "Updated billing terms in three locales."
                                 :findings [{:type "informational"}]}}]
        combined (batch/combine-batch-results policy results)]
    (is (= "pass" (:verdict combined)))
    (is (= (str "All 2 verification batches passed."
                "\n\nChange summaries:"
                "\n- Batch 1: Added the English and Dutch setup guides."
                "\n- Batch 2: Updated billing terms in three locales.")
           (:reasoning combined)))
    (is (= [{:type "informational"}
            {:type "informational"}]
           (:findings combined)))
    (is (= {:batch_count 2
            :verdict_counts {"pass" 2 "caution" 0 "fail" 0}}
           (get-in combined [:raw_response :summary])))
    (is (= (mapv :raw_response results)
           (get-in combined [:raw_response :batches])))))

(deftest combine-mixed-batches-groups-reasons-without-collapsing-findings
  (let [duplicate-finding {:type "suspicious-link"}
        results [{:verdict "pass"
                  :reasoning "No concerns."
                  :raw_response {:verdict "pass" :reasoning "No concerns."}}
                 {:verdict "caution"
                  :reasoning "Review the unexpected links."
                  :security_findings [duplicate-finding]
                  :raw_response {:verdict "caution"
                                 :reasoning "Review the unexpected links."
                                 :security_findings [duplicate-finding]}}
                 {:verdict "pass"
                  :reasoning "No concerns in this batch."
                  :raw_response {:verdict "pass" :reasoning "No concerns in this batch."}}
                 {:verdict "caution"
                  :reasoning "Review the unexpected links."
                  :security_findings [duplicate-finding]
                  :raw_response {:verdict "caution"
                                 :reasoning "Review the unexpected links."
                                 :security_findings [duplicate-finding]}}
                 {:verdict "fail"
                  :reasoning "A credential is exposed."
                  :raw_response {:verdict "fail" :reasoning "A credential is exposed."}}]
        combined (batch/combine-batch-results policy results)]
    (is (= "fail" (:verdict combined)))
    (is (= (str "5 verification batches reviewed: 2 passed; 2 flagged for review; 1 failed."
                "\n\nReview reasons:"
                "\n- Batches 2 and 4 (caution): Review the unexpected links."
                "\n- Batch 5 (fail): A credential is exposed.")
           (:reasoning combined)))
    (is (not (str/includes? (:reasoning combined) "No concerns")))
    (is (= [duplicate-finding duplicate-finding]
           (:security_findings combined)))))

(deftest normalize-cached-batch-results-only-updates-presentation-fields
  (let [raw-batches [{:verdict "pass" :reasoning "First batch passed."}
                     {:verdict "caution" :reasoning "Review this batch."}]
        curated-finding {:type "curated-finding"}
        curated-security-finding {:type "curated-security-finding"}
        normalized (batch/normalize-batched-result policy
                    {:verdict "caution"
                     :reasoning "First batch passed.\n\nReview this batch."
                     :findings [curated-finding]
                     :security_findings [curated-security-finding]
                     :raw_response {:provider_request_id "request-1"
                                    :batches raw-batches}})]
    (is (= (str "2 verification batches reviewed: 1 passed; 1 flagged for review."
                "\n\nReview reason:"
                "\n- Batch 2 (caution): Review this batch.")
           (:reasoning normalized)))
    (is (= "caution" (:verdict normalized)))
    (is (= [curated-finding] (:findings normalized)))
    (is (= [curated-security-finding] (:security_findings normalized)))
    (is (= "request-1"
           (get-in normalized [:raw_response :provider_request_id])))
    (is (= raw-batches (get-in normalized [:raw_response :batches])))))

(deftest normalize-cached-batch-results-skips-divergent-raw-verdicts
  (let [cached {:verdict "fail"
                :reasoning "Attested failure."
                :findings [{:type "curated"}]
                :security_findings []
                :raw_response {:batches [{:verdict "pass" :reasoning "Looks fine."}
                                          {:verdict "pass" :reasoning "Still fine."}]}}]
    (is (= cached (batch/normalize-batched-result policy cached)))))

(deftest normalize-cached-batch-results-tolerates-malformed-raw-batches
  (let [cached {:verdict "pass"
                :reasoning "Attested pass."
                :findings [{:type "curated"}]
                :security_findings []
                :raw_response {:batches [{:reasoning "Missing verdict."}]}}]
    (is (= cached (batch/normalize-batched-result policy cached)))))

(deftest normalize-current-batch-results-preserves-synthesized-reasoning
  (let [current {:verdict "caution"
                 :reasoning "Concise synthesized reasoning."
                 :findings []
                 :security_findings []
                 :raw_response {:summary {:batch_count 2}
                                :batches [{:reasoning "Malformed but already normalized."}]}}]
    (is (= current (batch/normalize-batched-result policy current)))))

(deftest prose-synthesis-requires-multiple-pass-summaries-or-three-review-reasons
  (let [single-pass [{:verdict "pass" :reasoning "Added one guide."}]
        two-pass-summaries [{:verdict "pass" :reasoning "Added two guides."}
                            {:verdict "pass" :reasoning "Updated billing terms."}]
        one-reason [{:verdict "pass" :reasoning "Fine."}
                    {:verdict "caution" :reasoning "Review links."}]
        duplicate-reasons [{:verdict "caution" :reasoning "Review links."}
                           {:verdict "caution" :reasoning " Review links. "}]
        two-reasons [{:verdict "caution" :reasoning "Review links."}
                     {:verdict "fail" :reasoning "A credential is exposed."}]
        three-reasons [{:verdict "caution" :reasoning "Review links."}
                       {:verdict "caution" :reasoning "Review redirects."}
                       {:verdict "fail" :reasoning "A credential is exposed."}]
        combined (batch/combine-batch-results policy three-reasons)
        database-shaped
        (update-in combined
                   [:raw_response :summary :verdict_counts]
                   #(into {} (map (fn [[verdict n]] [(keyword verdict) n]) %)))]
    (doseq [results [single-pass one-reason duplicate-reasons two-reasons]]
      (is (false? (batch/prose-synthesis-needed? policy
                   (batch/combine-batch-results policy results)
                   results))))
    (is (true? (batch/prose-synthesis-needed? policy
                (batch/combine-batch-results policy two-pass-summaries)
                two-pass-summaries)))
    (is (true? (batch/prose-synthesis-needed? policy combined three-reasons)))
    (is (true? (batch/prose-synthesis-needed? policy database-shaped three-reasons)))
    (is (false? (batch/prose-synthesis-needed? policy
                 (assoc combined :verdict "pass")
                 three-reasons)))))

(deftest prose-summary-prompt-contains-only-review-groups
  (let [prompt (batch/build-prose-summary-prompt policy
                [{:verdict "pass" :reasoning "No concerns."}
                 {:verdict "caution"
                  :reasoning "Review the redirect."
                  :findings [{:url "https://example.test/redirect"}]}])
        input (json/read-str (last (str/split prompt #"\n\n")) :key-fn keyword)]
    (is (= "caution" (:authoritative_verdict input)))
    (is (= [{:batch_numbers [2]
             :verdict "caution"
             :reasoning "Review the redirect."
             :findings [{:url "https://example.test/redirect"}]
             :security_findings []}]
           (:review_groups input)))
    (is (str/includes? prompt "Do not include the verdict tally"))))

(deftest prose-summary-prompt-includes-passing-change-summaries
  (let [prompt (batch/build-prose-summary-prompt policy
                [{:verdict "pass" :reasoning "Added two localized guides."}
                 {:verdict "pass" :reasoning "Updated the billing terms."}])
        input (json/read-str (last (str/split prompt #"\n\n")) :key-fn keyword)]
    (is (= "pass" (:authoritative_verdict input)))
    (is (= [] (:review_groups input)))
    (is (= [{:batch_numbers [1]
             :reasoning "Added two localized guides."}
            {:batch_numbers [2]
             :reasoning "Updated the billing terms."}]
           (:change_summaries input)))))

(deftest prose-summary-prompt-groups-duplicate-reasons-without-losing-findings
  (let [results (vec
                 (concat
                  [{:verdict "pass" :reasoning "No concerns."}]
                  (for [batch-number (range 2 12)]
                    {:verdict "caution"
                     :reasoning " Review the redirect. "
                     :findings [{:resource (str "page-" batch-number)}]})
                  [{:verdict "caution"
                    :reasoning "Review missing metadata."
                    :security_findings [{:type "metadata"}]}
                   {:verdict "fail"
                    :reasoning "A credential is exposed."
                    :findings [{:type "credential"}]}]))
        prompt (batch/build-prose-summary-prompt policy results)
        input (json/read-str (last (str/split prompt #"\n\n")) :key-fn keyword)
        groups (:review_groups input)]
    (is (= 3 (count groups)))
    (is (= (vec (range 2 12)) (:batch_numbers (first groups))))
    (is (= 10 (count (:findings (first groups)))))
    (is (= "Review the redirect." (:reasoning (first groups))))))

(deftest prose-summary-cannot-change-authoritative-result-data
  (let [results [{:verdict "caution"
                  :reasoning "Review redirect A."
                  :findings [{:url "https://example.test/a"}]
                  :raw_response {:verdict "caution" :reasoning "Review redirect A."}}
                 {:verdict "caution"
                  :reasoning "Redirect B looks unexpected."
                  :security_findings [{:url "https://example.test/b"}]
                  :raw_response {:verdict "caution"
                                 :reasoning "Redirect B looks unexpected."}}]
        combined (batch/combine-batch-results policy results)
        synthesis {:verdict "caution"
                   :reasoning "Two unexpected redirects require review."
                   :findings []
                   :security_findings []
                   :raw_response {:verdict "caution"
                                  :reasoning "Two unexpected redirects require review."}}
        summarized (batch/apply-prose-summary policy combined results synthesis)]
    (is (= (str "2 verification batches reviewed: 2 flagged for review."
                "\n\nReview summary:\nTwo unexpected redirects require review.")
           (:reasoning summarized)))
    (is (= (:verdict combined) (:verdict summarized)))
    (is (= (:findings combined) (:findings summarized)))
    (is (= (:security_findings combined) (:security_findings summarized)))
    (is (= (:raw_response synthesis)
           (get-in summarized [:raw_response :prose_summary])))
    (is (= (get-in policy [:prose-summary :version])
           (get-in summarized [:raw_response :prose_summary_version])))
    (is (= (str "Review reasons:\n"
                "- Batch 1 (caution): Review redirect A.\n"
                "- Batch 2 (caution): Redirect B looks unexpected.")
           (get-in summarized [:raw_response :batch_review_details])))
    (is (batch/prose-summary-current? policy summarized))
    (is (false? (batch/prose-summary-current? policy
                 (update summarized :raw_response dissoc :prose_summary_version))))
    (is (false? (batch/prose-summary-current? policy {:raw_response "opaque"})))
    (is (= combined
           (batch/apply-prose-summary policy combined
                                       results
                                       (assoc synthesis :verdict "fail"))))
    (let [divergent (assoc combined :verdict "fail")]
      (is (= divergent
             (batch/apply-prose-summary policy divergent
                                         results
                                         (assoc synthesis :verdict "fail")))))))

(deftest prose-summary-combines-passing-change-summaries
  (let [results [{:verdict "pass"
                  :reasoning "Added two localized guides."
                  :raw_response {:verdict "pass"
                                 :reasoning "Added two localized guides."}}
                 {:verdict "pass"
                  :reasoning "Updated billing terms in three locales."
                  :raw_response {:verdict "pass"
                                 :reasoning "Updated billing terms in three locales."}}]
        combined (batch/combine-batch-results policy results)
        synthesis {:verdict "pass"
                   :reasoning "Added localized guides and updated multilingual billing terms."
                   :findings []
                   :security_findings []
                   :raw_response {:verdict "pass"
                                  :reasoning (str "Added localized guides and updated multilingual "
                                                  "billing terms.")}}
        summarized (batch/apply-prose-summary policy combined results synthesis)]
    (is (= (str "All 2 verification batches passed."
                "\n\nChange summary:\n"
                "Added localized guides and updated multilingual billing terms.")
           (:reasoning summarized)))
    (is (= "pass" (:verdict summarized)))
    (is (= (:findings combined) (:findings summarized)))
    (is (= (:security_findings combined) (:security_findings summarized)))
    (is (nil? (get-in summarized [:raw_response :batch_review_details])))
    (is (= (str "Change summaries:\n"
                "- Batch 1: Added two localized guides.\n"
                "- Batch 2: Updated billing terms in three locales.")
           (get-in summarized [:raw_response :batch_change_details])))
    (is (batch/prose-summary-current? policy summarized))))

(deftest combine-batch-results-requires-at-least-one-result
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"empty set"
                        (batch/combine-batch-results policy []))))

(deftest combine-batch-results-rejects-invalid-verdicts
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Invalid verification verdict"
                        (batch/combine-batch-results policy
                         [{:verdict nil :reasoning "Missing verdict."}]))))

(deftest combine-uses-the-policy-scale
  (let [urgency {:scale {:verdicts ["none" "low" "high"]
                         :outcome-labels {"none" "need no action"
                                          "low" "are low urgency"
                                          "high" "are urgent"}}}
        results [{:verdict "none" :reasoning "Not reachable."}
                 {:verdict "high" :reasoning "Exploited in the wild."}
                 {:verdict "none" :reasoning "Not reachable."}]
        combined (batch/combine-batch-results urgency results)]
    (is (= "high" (:verdict combined)))
    (is (= (str "3 verification batches reviewed: 2 need no action; 1 are urgent."
                "\n\nReview reason:"
                "\n- Batch 2 (high): Exploited in the wild.")
           (:reasoning combined)))
    (is (= {:batch_count 3
            :verdict_counts {"none" 2 "low" 0 "high" 1}}
           (get-in combined [:raw_response :summary])))
    (is (= (str "All 2 verification batches need no action."
                "\n\nChange summaries:"
                "\n- Batches 1 and 2: Not reachable.")
           (:reasoning (batch/combine-batch-results
                        urgency
                        [{:verdict "none" :reasoning "Not reachable."}
                         {:verdict "none" :reasoning "Not reachable."}]))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Invalid verification verdict: pass"
                          (batch/combine-batch-results urgency [{:verdict "pass"}])))))

(deftest prose-summary-is-not-current-without-a-policy-version
  (let [combined (batch/combine-batch-results
                  policy
                  [{:verdict "caution" :reasoning "A."}
                   {:verdict "caution" :reasoning "B."}])
        summarized (batch/apply-prose-summary
                    policy
                    combined
                    [{:verdict "caution" :reasoning "A."}
                     {:verdict "caution" :reasoning "B."}]
                    {:verdict "caution" :reasoning "A and B." :raw_response {}})]
    (is (batch/prose-summary-current? policy summarized))
    (is (false? (batch/prose-summary-current?
                 (assoc-in policy [:prose-summary :version] "4")
                 summarized)))))
