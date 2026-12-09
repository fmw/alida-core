(ns alida.core.verify
  "Runs an LLM review over caller-built prompts under a verification policy:
   {:system-prompt   required
    :scale           verdict scale, default `verdict/default-scale`
    :final-verdict   (fn [scale deterministic llm]), default
                     `verdict/default-final-verdict-policy`
    :prose-summary   {:system-prompt :version}, optional; omitted disables it}"
  (:require [alida.core.attestation :as attestation]
            [alida.core.batch :as batch]
            [alida.core.llm :as llm]
            [alida.core.retry :as retry]
            [alida.core.verdict :as verdict]
            [com.brunobonacci.mulog :as u]))

(def default-inter-prompt-delay-ms 0)

(def scale batch/scale)

(defn final-verdict
  "Apply the policy's :final-verdict rule, by default
   `verdict/default-final-verdict-policy`. `llm-verdict` is nil when the LLM
   review did not run."
  [policy deterministic-verdict llm-verdict]
  (let [scale (scale policy)
        rule (or (:final-verdict policy)
                 (verdict/default-final-verdict-policy scale))]
    (rule scale deterministic-verdict llm-verdict)))

(defn- completion-options
  [policy system-prompt]
  {:system-prompt system-prompt
   :scale (scale policy)})

(defn- wait-between-prompts!
  [sys provider-cfg]
  (let [delay-ms (or (:inter_prompt_delay_ms provider-cfg)
                     default-inter-prompt-delay-ms)]
    (when (pos? delay-ms)
      (retry/sleep! sys delay-ms))))

(defn- maybe-synthesize-prose!
  [sys provider-cfg policy log-context results combined]
  (if (or (nil? (:prose-summary policy))
          (batch/prose-summary-current? policy combined)
          (not (batch/prose-synthesis-needed? policy combined results)))
    combined
    (do
      (wait-between-prompts! sys provider-cfg)
      (u/log ::prose-summary-start
             :context log-context
             :batch-count (count results))
      (try
        (let [synthesis-result
              (llm/complete-with-retries
               sys
               provider-cfg
               (completion-options policy (get-in policy [:prose-summary :system-prompt]))
               (batch/build-prose-summary-prompt policy results))
              synthesized (batch/apply-prose-summary policy combined results synthesis-result)
              accepted? (batch/prose-summary-current? policy synthesized)]
          (u/log ::prose-summary-complete
                 :context log-context
                 :accepted accepted?)
          synthesized)
        (catch Exception e
          (u/log ::prose-summary-failed
                 :context log-context
                 :message (ex-message e)
                 :type (:type (ex-data e)))
          combined)))))

(defn- maybe-synthesize-cached-prose!
  [sys provider-cfg policy log-context result]
  (if (batch/prose-summary-current? policy result)
    result
    (try
      (if-let [raw-batches (seq (get-in result [:raw_response :batches]))]
        (let [results (mapv (partial verdict/parse-structured (scale policy)) raw-batches)]
          (maybe-synthesize-prose! sys provider-cfg policy log-context results result))
        result)
      (catch Exception e
        (u/log ::cached-prose-summary-skipped
               :context log-context
               :message (ex-message e)
               :type (:type (ex-data e)))
        result))))

(defn complete-prompts!
  "Send each prompt to the provider, pausing :inter_prompt_delay_ms between
   them, and combine the verdicts into one result."
  [sys provider-cfg policy log-context prompts]
  (let [options (completion-options policy (llm/system-prompt! policy))
        results (mapv (fn [index prompt]
                        (when (pos? index)
                          (wait-between-prompts! sys provider-cfg))
                        (u/log ::prompt-start
                               :context log-context
                               :prompt-number (inc index)
                               :prompt-count (count prompts))
                        (llm/complete-with-retries sys provider-cfg options prompt))
                      (range)
                      prompts)
        combined (batch/combine-batch-results policy results)]
    (maybe-synthesize-prose! sys provider-cfg policy log-context results combined)))

(defn resolve-llm-verification!
  "Return the LLM result for `prompts`, reusing an attestation for the same
   verification input when one exists and calling the provider otherwise.
   :source is \"trusted:<name>\", \"cache\" or \"provider\". The caller persists
   its run's reference to the result before `attestation/save-result!`."
  [sys ds provider-cfg policy log-context prompts]
  (let [verification-input-hash (attestation/verification-input-hash provider-cfg policy prompts)]
    (if-let [cached (attestation/find-result ds provider-cfg policy verification-input-hash)]
      (let [cached (if (= "cache" (:source cached))
                     (update cached
                             :llm-result
                             #(maybe-synthesize-cached-prose!
                               sys provider-cfg policy log-context %))
                     cached)]
        (u/log ::attestation-reused
               :context log-context
               :verification-input-hash verification-input-hash
               :llm-result-source (:source cached)
               :attestor (:attestor cached))
        (assoc cached :verification-input-hash verification-input-hash))
      {:llm-result (complete-prompts! sys provider-cfg policy log-context prompts)
       :verification-input-hash verification-input-hash
       :source "provider"
       :attestor (when (attestation/enabled? provider-cfg)
                   (attestation/attestor provider-cfg))})))
