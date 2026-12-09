(ns alida.core.batch
  "Combines per-prompt verdicts into one run-level result, and the optional
   presentation-only prose summary over them."
  (:require [alida.core.verdict :as verdict]
            [clojure.data.json :as json]
            [clojure.string :as str]))

(def minimum-prose-summary-review-reasons 3)

(defn scale
  [policy]
  (or (:scale policy) verdict/default-scale))

(defn- verdict-count
  [summary verdict]
  (let [counts (:verdict_counts summary)]
    (or (get counts verdict)
        (get counts (keyword verdict))
        0)))

(defn- batch-summary
  [scale results]
  {:batch_count (count results)
   :verdict_counts (merge (zipmap (verdict/verdicts scale) (repeat 0))
                          (frequencies (map :verdict results)))})

(defn- summary-verdict
  [scale summary]
  (let [verdicts (filter #(pos? (verdict-count summary %))
                         (verdict/verdicts scale))]
    (when (seq verdicts)
      (apply verdict/strictest scale verdicts))))

(defn- clear?
  [scale verdict]
  (= (verdict/clear-verdict scale) verdict))

(defn- outcome-summary
  [scale summary]
  (let [batch-count (:batch_count summary)]
    (if (= batch-count (verdict-count summary (verdict/clear-verdict scale)))
      (str "All " batch-count " verification batches "
           (verdict/outcome-label scale (verdict/clear-verdict scale)) ".")
      (str batch-count
           " verification batches reviewed: "
           (str/join "; "
                     (keep (fn [verdict]
                             (let [n (verdict-count summary verdict)]
                               (when (pos? n)
                                 (str n " " (verdict/outcome-label scale verdict)))))
                           (verdict/verdicts scale)))
           "."))))

(defn- joined-batch-numbers
  [numbers]
  (case (count numbers)
    1 (str (first numbers))
    2 (str (first numbers) " and " (second numbers))
    (str (str/join ", " (butlast numbers)) ", and " (last numbers))))

(defn- review-reason-groups
  [scale results]
  (->> results
       (map-indexed
        (fn [index {:keys [verdict reasoning findings security_findings]}]
          {:batch_number (inc index)
           :verdict verdict
           :reasoning (str/trim (or reasoning ""))
           :findings (vec (or findings []))
           :security_findings (vec (or security_findings []))}))
       (remove #(clear? scale (:verdict %)))
       (group-by (juxt :verdict :reasoning))
       vals
       (sort-by (comp :batch_number first))))

(defn- review-reason-line
  [group]
  (let [{:keys [verdict reasoning]} (first group)
        numbers (mapv :batch_number group)]
    (str "- "
         (if (= 1 (count numbers)) "Batch " "Batches ")
         (joined-batch-numbers numbers)
         " (" verdict "): "
         (if (seq reasoning) reasoning "No reasoning was provided."))))

(defn- batch-review-details
  [scale results]
  (let [groups (review-reason-groups scale results)]
    (when (seq groups)
      (str (if (= 1 (count groups)) "Review reason:" "Review reasons:")
           "\n"
           (str/join "\n" (map review-reason-line groups))))))

(defn- clear-change-summary-groups
  [scale results]
  (->> results
       (map-indexed
        (fn [index {:keys [verdict reasoning]}]
          {:batch_number (inc index)
           :verdict verdict
           :reasoning (str/trim (or reasoning ""))}))
       (filter #(and (clear? scale (:verdict %))
                     (seq (:reasoning %))))
       (group-by :reasoning)
       vals
       (sort-by (comp :batch_number first))))

(defn- clear-change-summary-line
  [group]
  (let [numbers (mapv :batch_number group)]
    (str "- "
         (if (= 1 (count numbers)) "Batch " "Batches ")
         (joined-batch-numbers numbers)
         ": "
         (:reasoning (first group)))))

(defn- clear-change-summary-details
  [scale results]
  (let [groups (clear-change-summary-groups scale results)]
    (when (seq groups)
      (str "Change summaries:\n"
           (str/join "\n" (map clear-change-summary-line groups))))))

(defn- batch-details
  [scale verdict results]
  (if (clear? scale verdict)
    (clear-change-summary-details scale results)
    (batch-review-details scale results)))

(defn- combined-reasoning
  [scale results summary]
  (if (= 1 (count results))
    (:reasoning (first results))
    (str (outcome-summary scale summary)
         (when-let [details (batch-details scale (summary-verdict scale summary) results)]
           (str "\n\n" details)))))

(defn- prose-synthesis-compatible?
  [scale combined results]
  (let [stored-summary (get-in combined [:raw_response :summary])
        parsed-summary (batch-summary scale results)]
    (and (= (:verdict combined)
            (summary-verdict scale stored-summary)
            (summary-verdict scale parsed-summary))
         (= (:batch_count stored-summary) (:batch_count parsed-summary))
         (every? #(= (verdict-count stored-summary %)
                     (verdict-count parsed-summary %))
                 (verdict/verdicts scale)))))

(defn combine-batch-results
  "Combine provider results into one run-level result. Multi-batch clear-verdict
   summaries and distinct review reasons remain visible as a deterministic
   fallback, and all raw provider responses remain available for auditing."
  [policy results]
  (when-not (seq results)
    (throw (ex-info "Cannot combine an empty set of verification batch results"
                    {:type :alida.verify/empty-batch-results})))
  (let [scale (scale policy)
        results (mapv #(update % :verdict (partial verdict/require-verdict! scale)) results)
        summary (batch-summary scale results)]
    {:verdict (apply verdict/strictest scale (map :verdict results))
     :reasoning (combined-reasoning scale results summary)
     :findings (vec (mapcat #(or (:findings %) []) results))
     :security_findings (vec (mapcat #(or (:security_findings %) []) results))
     :raw_response {:summary summary
                    :batches (mapv :raw_response results)}}))

(defn prose-synthesis-needed?
  "True when multiple clear-verdict change summaries or at least three distinct
   review reasons would benefit from semantic grouping, and the raw batch tally
   agrees with the authoritative result."
  [policy combined results]
  (let [scale (scale policy)]
    (boolean
     (and (or (and (clear? scale (:verdict combined))
                   (< 1 (count results))
                   (seq (clear-change-summary-groups scale results)))
              (<= minimum-prose-summary-review-reasons
                  (count (review-reason-groups scale results))))
          (prose-synthesis-compatible? scale combined results)))))

(defn prose-summary-current?
  [policy result]
  (let [raw-response (:raw_response result)]
    (and (map? raw-response)
         (contains? raw-response :prose_summary)
         (= (get-in policy [:prose-summary :version])
            (:prose_summary_version raw-response)))))

(defn- prose-summary-review-group
  [group]
  (let [{:keys [verdict reasoning]} (first group)]
    {:batch_numbers (mapv :batch_number group)
     :verdict verdict
     :reasoning reasoning
     :findings (vec (mapcat :findings group))
     :security_findings (vec (mapcat :security_findings group))}))

(defn build-prose-summary-prompt
  [policy results]
  (let [scale (scale policy)
        authoritative-verdict (apply verdict/strictest scale (map :verdict results))
        change-summaries (when (clear? scale authoritative-verdict)
                           (mapv (fn [group]
                                   {:batch_numbers (mapv :batch_number group)
                                    :reasoning (:reasoning (first group))})
                                 (clear-change-summary-groups scale results)))
        review-groups (mapv prose-summary-review-group
                            (review-reason-groups scale results))]
    (str "Summarize these review results for a human operator. The authoritative verdict is `"
         authoritative-verdict
         "`. Do not include the verdict tally; it is added separately.\n\n"
         (json/write-str (cond-> {:authoritative_verdict authoritative-verdict
                                  :review_groups review-groups}
                           (seq change-summaries)
                           (assoc :change_summaries change-summaries))))))

(defn apply-prose-summary
  "Use a presentation-only synthesis result without allowing it to change the
   authoritative verdict or findings. Returns the deterministic result when the
   synthesis response is empty, the stored and raw tallies disagree, or the
   synthesis verdict disagrees with the authoritative verdict."
  [policy combined results synthesis-result]
  (let [scale (scale policy)
        reasoning (str/trim (or (:reasoning synthesis-result) ""))
        summary (get-in combined [:raw_response :summary])
        clear-result? (clear? scale (:verdict combined))]
    (if (and (prose-synthesis-compatible? scale combined results)
             (= (:verdict combined) (:verdict synthesis-result))
             (seq reasoning))
      (let [summarized (-> combined
                           (assoc :reasoning (str (outcome-summary scale summary)
                                                  (if clear-result?
                                                    "\n\nChange summary:\n"
                                                    "\n\nReview summary:\n")
                                                  reasoning))
                           (assoc-in [:raw_response :prose_summary]
                                     (:raw_response synthesis-result))
                           (assoc-in [:raw_response :prose_summary_version]
                                     (get-in policy [:prose-summary :version])))]
        (if-let [details (batch-details scale (:verdict combined) results)]
          (assoc-in summarized
                    [:raw_response
                     (if clear-result? :batch_change_details :batch_review_details)]
                    details)
          summarized))
      combined)))

(defn normalize-batched-result
  "Refresh only the presentation metadata of older batched attestations. The
   attested verdict and findings remain authoritative, and malformed foreign
   raw responses leave the stored result unchanged."
  [policy result]
  (if-let [raw-batches (and (nil? (get-in result [:raw_response :summary]))
                            (seq (get-in result [:raw_response :batches])))]
    (try
      (let [scale (scale policy)
            results (mapv (partial verdict/parse-structured scale) raw-batches)
            combined (combine-batch-results policy results)
            normalized (assoc result
                              :raw_response (merge (:raw_response result)
                                                   (:raw_response combined)))]
        (if (prose-synthesis-compatible? scale normalized results)
          (assoc normalized :reasoning (:reasoning combined))
          result))
      (catch Exception _
        result))
    result))

