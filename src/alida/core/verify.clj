(ns alida.core.verify
  "Runs an LLM review over caller-built prompts under a verification policy:
   {:system-prompt   required
    :scale           verdict scale, default `verdict/default-scale`
    :final-verdict   (fn [scale deterministic llm]), default
                     `verdict/default-final-verdict-policy`
    :prose-summary   {:system-prompt :version}, optional; omitted disables it}"
  (:require [alida.core.attestation :as attestation]
            [alida.core.batch :as batch]
            [alida.core.ledger :as ledger]
            [alida.core.llm :as llm]
            [alida.core.log :as log]
            [alida.core.retry :as retry]
            [alida.core.verdict :as verdict]
            [clojure.string :as str]))

(def default-inter-prompt-delay-ms 0)

(def scale batch/scale)

(defn- non-blank-string?
  [value]
  (and (string? value) (not (str/blank? value))))

(defn require-policy!
  "Check a policy before any provider call, so a malformed one fails at once
   rather than inside a run."
  [{:keys [system-prompt final-verdict prose-summary] :as policy}]
  (letfn [(invalid! [message]
            (throw (ex-info (str "Invalid verification policy: " message)
                            {:type :alida.verify/invalid-policy})))]
    (scale policy)
    (when-not (non-blank-string? system-prompt)
      (invalid! ":system-prompt must be a non-blank string"))
    (when (and (some? final-verdict) (not (fn? final-verdict)))
      (invalid! ":final-verdict must be a function"))
    (when (and (some? prose-summary)
               (not (and (non-blank-string? (:system-prompt prose-summary))
                         (non-blank-string? (:version prose-summary)))))
      (invalid! ":prose-summary needs a non-blank :system-prompt and :version")))
  policy)

(defn- require-prompts!
  [prompts]
  (when-not (seq prompts)
    (throw (ex-info "An LLM review needs at least one prompt"
                    {:type :alida.verify/no-prompts})))
  prompts)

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
  [sys provider-cfg policy log-fields results combined]
  (if (or (nil? (:prose-summary policy))
          (batch/prose-summary-current? policy combined)
          (not (batch/prose-synthesis-needed? policy combined results)))
    combined
    (do
      (wait-between-prompts! sys provider-cfg)
      (log/event! sys :verify :prose-summary-start log-fields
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
          (log/event! sys :verify :prose-summary-complete log-fields
                      :accepted accepted?)
          synthesized)
        (catch Exception e
          (log/event! sys :verify :prose-summary-failed log-fields
                      :message (ex-message e)
                      :type (:type (ex-data e)))
          combined)))))

(defn- maybe-synthesize-cached-prose!
  [sys provider-cfg policy log-fields result]
  (if (batch/prose-summary-current? policy result)
    result
    (try
      (if-let [raw-batches (seq (get-in result [:raw_response :batches]))]
        (let [results (mapv (partial verdict/parse-structured (scale policy)) raw-batches)]
          (maybe-synthesize-prose! sys provider-cfg policy log-fields results result))
        result)
      (catch Exception e
        (log/event! sys :verify :cached-prose-summary-skipped log-fields
                    :message (ex-message e)
                    :type (:type (ex-data e)))
        result))))

(defn complete-prompts!
  "Send each prompt to the provider, pausing :inter_prompt_delay_ms between
   them, and combine the verdicts into one result."
  [sys provider-cfg policy log-fields prompts]
  (require-policy! policy)
  (require-prompts! prompts)
  (let [options (completion-options policy (llm/system-prompt! policy))
        results (mapv (fn [index prompt]
                        (when (pos? index)
                          (wait-between-prompts! sys provider-cfg))
                        (log/event! sys :verify :prompt-start log-fields
                                    :prompt-number (inc index)
                                    :prompt-count (count prompts))
                        (llm/complete-with-retries sys provider-cfg options prompt))
                      (range)
                      prompts)
        combined (batch/combine-batch-results policy results)]
    (maybe-synthesize-prose! sys provider-cfg policy log-fields results combined)))

(defn resolve-llm-verification!
  "Return the LLM result for `prompts`, reusing an attestation for the same
   verification input when one exists and calling the provider otherwise.
   :source is \"trusted:<name>\", \"cache\" or \"provider\". Pass the result to
   `record-verification!`."
  [sys ds provider-cfg policy log-fields prompts]
  (require-policy! policy)
  (require-prompts! prompts)
  (let [verification-input-hash (attestation/verification-input-hash provider-cfg policy prompts)]
    (if-let [cached (attestation/find-result ds provider-cfg policy verification-input-hash)]
      (let [cached (if (= "cache" (:source cached))
                     (update cached
                             :llm-result
                             #(maybe-synthesize-cached-prose!
                               sys provider-cfg policy log-fields %))
                     cached)]
        (log/event! sys :verify :attestation-reused log-fields
                    :verification-input-hash verification-input-hash
                    :llm-result-source (:source cached)
                    :attestor (:attestor cached))
        (assoc cached :verification-input-hash verification-input-hash))
      {:llm-result (complete-prompts! sys provider-cfg policy log-fields prompts)
       :verification-input-hash verification-input-hash
       :source "provider"
       :attestor (when (attestation/enabled? provider-cfg)
                   (attestation/attestor provider-cfg))})))

(defn require-ledger-scale!
  "The ledger validates stored verdicts against the spec's :scale, so it must
   be the policy's scale. Call it at startup: `record-verification!` also checks,
   but only once the provider calls are made."
  [policy spec]
  (let [policy-verdicts (verdict/verdicts (scale policy))
        ledger-verdicts (verdict/verdicts (verdict/require-scale! (:scale spec)))]
    (when-not (= policy-verdicts ledger-verdicts)
      (throw (ex-info (str "The ledger spec's verdict scale " (pr-str ledger-verdicts)
                           " differs from the policy's " (pr-str policy-verdicts))
                      {:type :alida.verify/scale-mismatch
                       :policy-verdicts policy-verdicts
                       :ledger-verdicts ledger-verdicts})))
    policy))

(defn record-verification!
  "Save a run's verification record and return it. `llm-details` is the result
   of `resolve-llm-verification!`, or nil when the LLM review did not run.
   The record is saved before the attestation, so a concurrent prune either
   sees the run's reference and keeps the attestation, or runs first and lets
   this save recreate it."
  [ds spec provider-cfg policy run-id
   {:keys [deterministic_verdict deterministic_findings]}
   llm-details]
  (require-ledger-scale! policy spec)
  (let [llm-result (:llm-result llm-details)
        verification (merge
                      {:provider (if llm-result (:provider provider-cfg) "disabled")
                       :model (if llm-result
                                (llm/verifier-model provider-cfg)
                                "llm-verification-disabled")
                       :deterministic_verdict deterministic_verdict
                       :deterministic_findings deterministic_findings
                       :final_verdict (final-verdict policy
                                                     deterministic_verdict
                                                     (:verdict llm-result))
                       :reasoning (if llm-result
                                    (:reasoning llm-result)
                                    "LLM verification was disabled by config.")
                       :raw_response (if llm-result
                                       (:raw_response llm-result)
                                       {:llm_verification_enabled false})}
                      (when llm-result
                        {:llm_verdict (:verdict llm-result)
                         :llm_security_findings (:security_findings llm-result)
                         :verification_input_hash (:verification-input-hash llm-details)
                         :llm_result_source (:source llm-details)
                         :attestation_attestor (:attestor llm-details)}))]
    (ledger/save-verification! ds spec run-id verification)
    (when (contains? #{"cache" "provider"} (:source llm-details))
      (attestation/save-result! ds
                                provider-cfg
                                policy
                                (:verification-input-hash llm-details)
                                llm-result))
    verification))
