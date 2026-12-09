(ns alida.core.llm
  "Error :type keywords across alida.core keep the alida.verify and alida.config
   names they had in alida-vector: stored run metadata and log queries key on them."
  (:require [alida.core.retry :as retry]
            [alida.core.verdict :as verdict]
            [hato.client :as http]))

(def default-request-timeout-ms 60000)
(def default-max-retries 3)
(def default-retry-initial-ms 1000)
(def default-retry-jitter-ms 0)
(def default-azure-openai-api-version "2024-02-01")

(def chat-completion-parameter-keys
  [:temperature :top_p :max_completion_tokens :reasoning_effort :verbosity])

(defn verifier-model
  [provider-cfg]
  (or (:model provider-cfg)
      (:deployment_name provider-cfg)
      (:provider provider-cfg)))

(defn provider-endpoint-semantics
  "Endpoint settings that can change a provider's answer. Hosts, deployments and
   projects are deliberately absent so that environments sharing a model agree."
  [provider-cfg]
  (case (:provider provider-cfg)
    "azure-openai" {:api_version (or (:api_version provider-cfg)
                                      default-azure-openai-api-version)}
    "vertex-ai" {:location (:location provider-cfg)}
    {}))

(defn chat-completion-parameters
  "Build optional OpenAI-compatible chat completion parameters. Use
   temperature=0 when no sampling or reasoning control is present. An explicit
   null temperature omits the field so a model can use its default."
  [provider-cfg]
  (let [configured (into {}
                         (keep (fn [k]
                                 (when-some [value (get provider-cfg k)]
                                   [k value])))
                         chat-completion-parameter-keys)]
    (if (or (contains? provider-cfg :temperature)
            (contains? provider-cfg :top_p)
            (contains? provider-cfg :reasoning_effort)
            (contains? provider-cfg :verbosity))
      configured
      (assoc configured :temperature 0))))

(defn require-config!
  [provider-cfg k]
  (or (get provider-cfg k)
      (throw (ex-info (str "Missing verification provider config: " (name k))
                      {:type :alida.verify/missing-config
                       :provider (:provider provider-cfg)
                       :key k}))))

(defn system-prompt!
  [options]
  (or (:system-prompt options)
      (throw (ex-info "An LLM completion requires a system prompt"
                      {:type :alida.verify/missing-system-prompt}))))

(defn request!
  [sys request]
  (let [request-fn (or (:alida/http-request sys) http/request)]
    (request-fn
     (merge {:throw-exceptions false
             :connect-timeout default-request-timeout-ms
             :request-timeout default-request-timeout-ms}
            request))))

(defn request-json!
  [sys request]
  (let [response (request! sys request)
        status (:status response)]
    (if (<= 200 status 299)
      (verdict/parse-json (:body response))
      (throw (ex-info (str "Verification provider request failed with HTTP " status)
                      {:type :alida.verify/http-error
                       :status status
                       :body (:body response)
                       :headers (:headers response)
                       :retry-after-ms (retry/retry-after-ms (:headers response))
                       :retryable (retry/retryable-status? status)})))))

(defn parse-structured-verdict
  [options content]
  (verdict/parse-structured (:scale options) content))

(defn- dispatch-provider
  [_sys provider-cfg & _]
  (keyword (:provider provider-cfg)))

(defmulti complete
  "Send one prompt and return the parsed structured verdict. `options` carries
   the required :system-prompt and an optional verdict :scale."
  {:arglists '([sys provider-cfg options prompt])}
  dispatch-provider)

(defmethod complete :default
  [_sys provider-cfg _options _prompt]
  (throw (ex-info (str "Unsupported verification provider: " (:provider provider-cfg))
                  {:type :alida.verify/unsupported-provider
                   :provider (:provider provider-cfg)})))

(defn complete-with-retries
  [sys provider-cfg options prompt]
  (retry/with-retries sys
                      (merge {:max_retries default-max-retries
                              :retry_initial_ms default-retry-initial-ms
                              :retry_jitter_ms default-retry-jitter-ms
                              :operation "verification-provider"}
                             provider-cfg)
                      #(complete sys provider-cfg options prompt)))
