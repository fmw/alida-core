(ns alida.core.config
  (:require [alida.core.digest :as digest]
            [alida.core.env :as env]
            [clj-yaml.core :as yaml]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]))

(defn read-yaml
  [path]
  (with-open [reader (io/reader path)]
    (yaml/parse-stream reader :keywords true)))

(defn load-yaml
  "Read a YAML config and resolve its ${VAR} references from the environment."
  [path]
  (env/interpolate (read-yaml path)))

(defn- humanized-errors
  [schema config]
  (env/redact (me/humanize (m/explain schema config))))

(defn validate-schema!
  "Throw with secret values redacted from the message when `config` does not
   match `schema`."
  [schema config]
  (when-not (m/validate schema config)
    (let [errors (humanized-errors schema config)]
      (throw (ex-info (str "Invalid Alida config: " (pr-str errors))
                      {:type :alida.config/invalid
                       :errors errors}))))
  config)

(defn structural-config
  "Return the config shape used for hashing. Resolved secret values are never included."
  [raw-config]
  (env/redact raw-config))

(defn structural-config-hash
  [raw-config]
  (digest/sha-256 (pr-str (structural-config raw-config))))

(def required-verification-keys
  {"openai" [:model :api_key]
   "azure-openai" [:endpoint :deployment_name :model :api_key]
   "vertex-ai" [:project :location :model]})

(defn verification-enabled?
  [verification]
  (not= false (:enabled verification)))

(defn- validate-required-verification-keys!
  [verification]
  (let [provider (:provider verification)
        required-keys (required-verification-keys provider)]
    (when (verification-enabled? verification)
      (when-not provider
        (throw (ex-info "Invalid verification config: provider is required when verification is enabled"
                        {:type :alida.config/missing-verification-provider-config
                         :key :provider})))
      (doseq [k required-keys
              :when (nil? (get verification k))]
        (throw (ex-info (str "Invalid verification config: provider "
                             provider
                             " requires "
                             (name k))
                        {:type :alida.config/missing-verification-provider-config
                         :provider provider
                         :key k})))))
  verification)

(defn- invalid-option!
  [message data]
  (throw (ex-info (str "Invalid verification config: " message)
                  (assoc data :type :alida.config/invalid-verification-provider-config))))

(defn- validate-verification-options!
  [verification]
  (let [provider (:provider verification)
        temperature (:temperature verification)
        top-p (:top_p verification)
        max-completion-tokens (:max_completion_tokens verification)
        max-prompt-tokens (:max_prompt_tokens verification)]
    (when (and (some? temperature) (not (<= 0.0 temperature 2.0)))
      (invalid-option! "temperature must be between 0.0 and 2.0"
                       {:key :temperature :value temperature}))
    (when (and (some? top-p) (not (<= 0.0 top-p 1.0)))
      (invalid-option! "top_p must be between 0.0 and 1.0"
                       {:key :top_p :value top-p}))
    (when (and (some? temperature) (some? top-p))
      (invalid-option! "configure temperature or top_p, not both"
                       {:keys [:temperature :top_p]}))
    (when (and (some? max-completion-tokens) (not (pos-int? max-completion-tokens)))
      (invalid-option! "max_completion_tokens must be positive"
                       {:key :max_completion_tokens :value max-completion-tokens}))
    (when (and (not (#{"openai" "azure-openai"} provider))
               (some #(contains? verification %)
                     [:temperature :top_p :max_completion_tokens :reasoning_effort :verbosity]))
      (invalid-option! (str "provider " provider
                            " does not support OpenAI chat completion parameters")
                       {:provider provider}))
    (when (and (some? max-prompt-tokens) (not (pos-int? max-prompt-tokens)))
      (invalid-option! "max_prompt_tokens must be positive"
                       {:key :max_prompt_tokens :value max-prompt-tokens}))
    (doseq [k [:max_retries :retry_initial_ms :retry_max_delay_ms]
            :let [v (get verification k)]
            :when (and (some? v) (not (pos-int? v)))]
      (invalid-option! (str (name k) " must be positive") {:key k :value v}))
    (doseq [k [:retry_jitter_ms :inter_prompt_delay_ms]
            :let [v (get verification k)]
            :when (and (some? v) (not (nat-int? v)))]
      (invalid-option! (str (name k) " must be zero or positive") {:key k :value v})))
  verification)

(defn- invalid-attestations!
  [message data]
  (throw (ex-info (str "Invalid verification attestations config: " message)
                  (assoc data :type :alida.config/invalid-verification-attestations))))

(defn- validate-verification-attestations!
  [verification]
  (let [{:keys [attestor trusted_sources]} (:attestations verification)
        source-names (map :name trusted_sources)]
    (when (and (some? attestor) (str/blank? attestor))
      (invalid-attestations! "attestor must not be blank" {:key :attestor}))
    (when-not (= (count source-names) (count (distinct source-names)))
      (invalid-attestations! "trusted source names must be unique" {:key :trusted_sources}))
    (doseq [{:keys [name attestors max_pool_size]} trusted_sources]
      (when (str/blank? name)
        (invalid-attestations! "trusted source name must not be blank" {:key :name}))
      (when-not (seq attestors)
        (invalid-attestations! (str "trusted source " name " requires at least one attestor")
                               {:source name :key :attestors}))
      (when (some str/blank? attestors)
        (invalid-attestations! (str "trusted source " name " contains a blank attestor")
                               {:source name :key :attestors}))
      (when (and (some? max_pool_size) (not (pos-int? max_pool_size)))
        (invalid-attestations! (str "trusted source " name " max_pool_size must be positive")
                               {:source name :key :max_pool_size :value max_pool_size}))))
  verification)

(defn validate-verification!
  "Checks a `schema/Verification` section beyond its shape: provider-specific
   required keys, option ranges and attestation sources."
  [verification]
  (-> verification
      validate-required-verification-keys!
      validate-verification-options!
      validate-verification-attestations!))
