(ns alida.core.attestation
  "Reusable LLM verdicts keyed by a hash of the verification input. A run that
   reaches the same input as an earlier one, in this database or a trusted
   one, reuses that verdict instead of calling the provider again."
  (:require [alida.core.batch :as batch]
            [alida.core.db :as db]
            [alida.core.digest :as digest]
            [alida.core.llm :as llm]
            [alida.core.verdict :as verdict]
            [clojure.data.json :as json]
            [next.jdbc :as jdbc]))

(def verification-input-version "2")
(def default-attestor "local")

(defn- canonical-key
  [value]
  (if (keyword? value) (name value) (str value)))

(defn- canonical-value
  [value]
  (cond
    (map? value)
    (into (sorted-map)
          (map (fn [[k v]] [(canonical-key k) (canonical-value v)]))
          value)

    (set? value)
    (mapv canonical-value (sort-by str value))

    (sequential? value)
    (mapv canonical-value value)

    (uuid? value)
    (str value)

    :else value))

(defn verification-input-hash
  "Hash the provider-facing prompts and their semantic configuration. Callers
   keep run identifiers out of the prompts, so equivalent inputs receive the same
   hash across independent environments."
  [provider-cfg policy prompts]
  (let [verdicts (verdict/verdicts (batch/scale policy))]
    (-> {:verification_input_version verification-input-version
         :provider (:provider provider-cfg)
         :model (llm/verifier-model provider-cfg)
         :provider_endpoint_semantics (llm/provider-endpoint-semantics provider-cfg)
         :prompt_policy_version (:prompt_policy_version provider-cfg)
         :deterministic_gate_version (:deterministic_gate_version provider-cfg)
         :provider_parameters (llm/chat-completion-parameters provider-cfg)
         :system_prompt (llm/system-prompt! policy)
         :prompts prompts}
        ;; Only a non-default scale is hashed, so that hashes stored before the
        ;; scale became an input stay valid.
        (cond-> (not= verdicts (verdict/verdicts verdict/default-scale))
          (assoc :verdict_scale verdicts))
        canonical-value
        json/write-str
        digest/sha-256)))

(defn- decode-attestation
  [row]
  (some-> row
          (update :llm_findings db/jsonb-value)
          (update :llm_security_findings db/jsonb-value)
          (update :raw_response db/jsonb-value)))

(defn find-attestation
  "The attestation for `verification-input-hash` by the first of `attestors`
   that has one."
  [connectable verification-input-hash attestors]
  (when (seq attestors)
    (db/with-connection
      connectable
      (fn [conn]
        (let [attestors-array (db/text-array conn attestors)]
          (decode-attestation
           (jdbc/execute-one!
            conn
            ["SELECT *
              FROM alida_verification_attestations
              WHERE verification_input_hash = ?
                AND attestor = ANY(?)
              ORDER BY array_position(?, attestor), created_at DESC
              LIMIT 1"
             verification-input-hash
             attestors-array
             attestors-array]
            db/jdbc-opts)))))))

(defn save-attestation!
  [connectable scale {:keys [verification_input_hash attestor provider model prompt_policy_version
                             deterministic_gate_version verification_input_version llm_verdict
                             reasoning llm_findings llm_security_findings raw_response]}]
  (verdict/require-verdict! scale llm_verdict)
  (jdbc/execute-one!
   connectable
   ["INSERT INTO alida_verification_attestations
       (verification_input_hash, attestor, provider, model, prompt_policy_version,
        deterministic_gate_version, verification_input_version, llm_verdict, reasoning,
        llm_findings, llm_security_findings, raw_response)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
     ON CONFLICT (verification_input_hash, attestor) DO UPDATE
     SET provider = EXCLUDED.provider,
         model = EXCLUDED.model,
         prompt_policy_version = EXCLUDED.prompt_policy_version,
         deterministic_gate_version = EXCLUDED.deterministic_gate_version,
         verification_input_version = EXCLUDED.verification_input_version,
         llm_verdict = EXCLUDED.llm_verdict,
         reasoning = EXCLUDED.reasoning,
         llm_findings = EXCLUDED.llm_findings,
         llm_security_findings = EXCLUDED.llm_security_findings,
         raw_response = EXCLUDED.raw_response,
         last_used_at = now()
     RETURNING *"
    verification_input_hash
    attestor
    provider
    model
    (or prompt_policy_version "")
    (or deterministic_gate_version "")
    verification_input_version
    llm_verdict
    reasoning
    (db/jsonb (or llm_findings []))
    (db/jsonb (or llm_security_findings []))
    (db/jsonb (or raw_response {}))]
   db/jdbc-opts))

(defn prune-unreferenced-attestations!
  "Delete the given attestations unless a verification record still references
   them. `references` are the {:verification_input_hash :attestation_attestor}
   pairs of the runs being pruned."
  [connectable references]
  (if (seq references)
    (db/with-connection
      connectable
      (fn [conn]
        (let [input-hashes (db/text-array conn (mapv :verification_input_hash references))
              attestors (db/text-array conn (mapv :attestation_attestor references))]
          (:pruned_count
           (jdbc/execute-one!
            conn
            ["WITH candidates AS (
                SELECT *
                FROM unnest(?::text[], ?::text[])
                  AS candidate(verification_input_hash, attestor)
              ),
              deleted AS (
                DELETE FROM alida_verification_attestations AS attestation
                USING candidates AS candidate
                WHERE attestation.verification_input_hash = candidate.verification_input_hash
                  AND attestation.attestor = candidate.attestor
                  AND NOT EXISTS (
                    SELECT 1
                    FROM alida_verifications AS verification
                    WHERE verification.verification_input_hash = attestation.verification_input_hash
                      AND verification.attestation_attestor = attestation.attestor
                  )
                RETURNING 1
              )
              SELECT count(*) AS pruned_count FROM deleted"
             input-hashes
             attestors]
            db/jdbc-opts)))))
    0))

(defn enabled?
  [verification-cfg]
  (not= false (get-in verification-cfg [:attestations :enabled])))

(defn attestor
  [verification-cfg]
  (or (get-in verification-cfg [:attestations :attestor])
      default-attestor))

(defn- trusted-source-database
  [source]
  (-> source
      (dissoc :name :type :attestors)
      (assoc :read_only true)
      (update :max_pool_size #(or % 1))))

(defn- attestation->llm-result
  [policy {:keys [llm_verdict reasoning llm_findings llm_security_findings raw_response]}]
  (batch/normalize-batched-result
   policy
   {:verdict (verdict/require-verdict! (batch/scale policy) llm_verdict)
    :reasoning (or reasoning "")
    :findings (vec (or llm_findings []))
    :security_findings (vec (or llm_security_findings []))
    :raw_response (or raw_response {})}))

(defn- trusted-attestation
  [policy source verification-input-hash]
  (with-open [trusted-ds (db/datasource (trusted-source-database source))]
    (when-let [record (find-attestation trusted-ds
                                        verification-input-hash
                                        (:attestors source))]
      {:llm-result (attestation->llm-result policy record)
       :source (str "trusted:" (:name source))
       :attestor (:attestor record)})))

(defn find-result
  "A trusted source's attestation, in configured order, else this database's
   own. `verification-cfg` is the provider config with its :attestations."
  [local-ds verification-cfg policy verification-input-hash]
  (when (enabled? verification-cfg)
    (or (some #(trusted-attestation policy % verification-input-hash)
              (get-in verification-cfg [:attestations :trusted_sources]))
        (when-let [record (find-attestation local-ds
                                            verification-input-hash
                                            [(attestor verification-cfg)])]
          {:llm-result (attestation->llm-result policy record)
           :source "cache"
           :attestor (:attestor record)}))))

(defn save-result!
  "Save `llm-result` as this database's attestation and return its attestor, or
   nil when attestations are disabled."
  [local-ds verification-cfg policy verification-input-hash llm-result]
  (when (enabled? verification-cfg)
    (let [local-attestor (attestor verification-cfg)]
      (save-attestation!
       local-ds
       (batch/scale policy)
       {:verification_input_hash verification-input-hash
        :attestor local-attestor
        :provider (:provider verification-cfg)
        :model (llm/verifier-model verification-cfg)
        :prompt_policy_version (:prompt_policy_version verification-cfg)
        :deterministic_gate_version (:deterministic_gate_version verification-cfg)
        :verification_input_version verification-input-version
        :llm_verdict (:verdict llm-result)
        :reasoning (:reasoning llm-result)
        :llm_findings (:findings llm-result)
        :llm_security_findings (:security_findings llm-result)
        :raw_response (:raw_response llm-result)})
      local-attestor)))
