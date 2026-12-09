(ns alida.core.llm-test
  (:require [alida.core.llm :as llm]
            [alida.core.llm.azure-openai]
            [alida.core.llm.openai]
            [alida.core.llm.vertex-ai]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]))

(def system-prompt "Judge the supplied input. Return JSON with a verdict.")

(def options {:system-prompt system-prompt})

(defn- json-response
  [body]
  {:status 200
   :body (json/write-str body)})

(defn- fake-sys
  [responses requests sleeps]
  {:alida/http-request (fn [request]
                         (swap! requests conj request)
                         (let [response (first @responses)]
                           (swap! responses subvec 1)
                           response))
   :alida/sleep (fn [millis]
                  (swap! sleeps conj millis))})

(deftest azure-openai-completion-retries-retryable-errors
  (let [responses (atom [{:status 429
                          :headers {"Retry-After" "2"}
                          :body "{\"error\":\"rate limited\"}"}
                         (json-response
                          {:choices [{:message
                                      {:content
                                       (json/write-str
                                        {:verdict "pass"
                                         :reasoning "Looks consistent"
                                         :findings []
                                         :security_findings []})}}]})])
        requests (atom [])
        sleeps (atom [])
        result (llm/complete-with-retries
                (fake-sys responses requests sleeps)
                {:provider "azure-openai"
                 :endpoint "https://example.openai.azure.com/"
                 :deployment_name "gpt"
                 :api_key "azure-key"
                 :max_retries 2
                 :retry_initial_ms 5}
                options
                "verify this")]
    (is (= "pass" (:verdict result)))
    (is (= 2 (count @requests)))
    (is (= [2000] @sleeps))))

(deftest chat-completion-parameters-preserve-defaults-and-overrides
  (is (= {:temperature 0}
         (llm/chat-completion-parameters {})))
  (is (= {:temperature 1.0
          :max_completion_tokens 512
          :reasoning_effort "low"
          :verbosity "low"}
         (llm/chat-completion-parameters
          {:temperature 1.0
           :max_completion_tokens 512
           :reasoning_effort "low"
           :verbosity "low"})))
  (is (= {:top_p 0.25}
         (llm/chat-completion-parameters {:top_p 0.25})))
  (is (= {:reasoning_effort "low"
          :verbosity "low"}
         (llm/chat-completion-parameters
          {:reasoning_effort "low"
           :verbosity "low"})))
  (is (= {:temperature 0
          :max_completion_tokens 512}
         (llm/chat-completion-parameters
          {:max_completion_tokens 512})))
  (is (= {}
         (llm/chat-completion-parameters {:temperature nil}))))

(deftest openai-complete-requests-json-verdict
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:choices [{:message {:content (json/write-str
                                                       {:verdict "pass"
                                                        :reasoning "Looks good"
                                                        :findings []
                                                        :security_findings []})}}]})})}
        result (llm/complete sys
                                {:provider "openai"
                                 :api_key "test-key"
                                 :model "gpt-4.1-mini"}
                                options
                                "verify this")]
    (is (= "pass" (:verdict result)))
    (is (= "https://api.openai.com/v1/chat/completions" (:url (first @requests))))
    (is (= "Bearer test-key" (get-in (first @requests) [:headers "Authorization"])))
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= "gpt-4.1-mini" (:model body)))
      (is (= 0 (:temperature body)))
      (is (= {:type "json_object"} (:response_format body)))
      (is (= ["system" "user"] (mapv :role (:messages body))))
      (is (= system-prompt (get-in body [:messages 0 :content]))))))

(deftest openai-complete-sends-the-given-system-prompt
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:choices [{:message {:content (json/write-str
                                                       {:verdict "caution"
                                                        :reasoning "Concise summary."
                                                        :findings []
                                                        :security_findings []})}}]})})}]
    (llm/complete-with-retries
     sys
     {:provider "openai"
      :api_key "test-key"
      :model "gpt-4.1-mini"}
     {:system-prompt "Summarize these results."}
     "summarize this")
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= "Summarize these results."
             (get-in body [:messages 0 :content])))
      (is (= "summarize this" (get-in body [:messages 1 :content]))))))

(deftest openai-complete-forwards-chat-completion-parameters
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:choices [{:message {:content (json/write-str
                                                       {:verdict "pass"
                                                        :reasoning "Looks good"
                                                        :findings []
                                                        :security_findings []})}}]})})}]
    (llm/complete sys
                     {:provider "openai"
                      :model "reasoning-model"
                      :api_key "test-key"
                      :top_p 0.25
                      :max_completion_tokens 512
                      :reasoning_effort "low"
                      :verbosity "low"}
                     options
                     "verify this")
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= {:top_p 0.25
              :max_completion_tokens 512
              :reasoning_effort "low"
              :verbosity "low"}
             (select-keys body
                          [:top_p
                           :max_completion_tokens
                           :reasoning_effort
                           :verbosity])))
      (is (not (contains? body :temperature))))))

(deftest azure-openai-complete-requests-json-verdict
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:choices [{:message {:content (json/write-str
                                                       {:verdict "pass"
                                                        :reasoning "Looks good"
                                                        :findings []
                                                        :security_findings []})}}]})})}
        result (llm/complete sys
                                {:provider "azure-openai"
                                 :endpoint "https://example.openai.azure.com/"
                                 :deployment_name "gpt deployment"
                                 :api_version "2024-02-01"
                                 :api_key "test-key"}
                                options
                                "verify this")]
    (is (= "pass" (:verdict result)))
    (is (= "https://example.openai.azure.com/openai/deployments/gpt%20deployment/chat/completions?api-version=2024-02-01"
           (:url (first @requests))))
    (is (= "test-key" (get-in (first @requests) [:headers "api-key"])))
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= 0 (:temperature body)))
      (is (= {:type "json_object"} (:response_format body)))
      (is (= ["system" "user"] (mapv :role (:messages body)))))))

(deftest azure-openai-complete-forwards-chat-completion-parameters
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:choices [{:message {:content (json/write-str
                                                       {:verdict "pass"
                                                        :reasoning "Looks good"
                                                        :findings []
                                                        :security_findings []})}}]})})}]
    (llm/complete sys
                     {:provider "azure-openai"
                      :endpoint "https://example.openai.azure.com/"
                      :deployment_name "reasoning-model"
                      :api_key "test-key"
                      :temperature 1.0
                      :max_completion_tokens 512
                      :reasoning_effort "low"
                      :verbosity "low"}
                     options
                     "verify this")
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= {:temperature 1.0
              :max_completion_tokens 512
              :reasoning_effort "low"
              :verbosity "low"}
             (select-keys body
                          [:temperature
                           :max_completion_tokens
                           :reasoning_effort
                           :verbosity]))))))

(deftest vertex-ai-complete-requests-json-verdict
  (let [requests (atom [])
        sys {:alida/http-request
             (fn [request]
               (swap! requests conj request)
               {:status 200
                :body (json/write-str
                       {:candidates [{:content {:parts [{:text (json/write-str
                                                                {:verdict "pass"
                                                                 :reasoning "Looks good"
                                                                 :findings []
                                                                 :security_findings []})}]}}]})})}
        result (llm/complete sys
                                {:provider "vertex-ai"
                                 :project "alida-project"
                                 :location "europe-west4"
                                 :model "gemini-2.5-flash-lite"
                                 :access_token "vertex-token"}
                                options
                                "verify this")]
    (is (= "pass" (:verdict result)))
    (is (= "https://europe-west4-aiplatform.googleapis.com/v1/projects/alida-project/locations/europe-west4/publishers/google/models/gemini-2.5-flash-lite:generateContent"
           (:url (first @requests))))
    (is (= "Bearer vertex-token"
           (get-in (first @requests) [:headers "Authorization"])))
    (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
      (is (= {:parts [{:text system-prompt}]}
             (:systemInstruction body)))
      (is (= [{:role "user" :parts [{:text "verify this"}]}]
             (:contents body)))
      (is (= {:temperature 0
              :responseMimeType "application/json"}
             (:generationConfig body))))))

(deftest completion-requires-a-system-prompt
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"requires a system prompt"
                        (llm/complete {:alida/http-request (fn [_] (throw (ex-info "no request" {})))}
                                      {:provider "openai"
                                       :api_key "test-key"
                                       :model "gpt-test"}
                                      {}
                                      "verify this"))))

(deftest completion-parses-verdicts-on-the-given-scale
  (let [sys {:alida/http-request
             (fn [_]
               (json-response
                {:choices [{:message {:content (json/write-str {:verdict "critical"
                                                                :reasoning "Exploited in the wild"})}}]}))}
        provider-cfg {:provider "openai"
                      :api_key "test-key"
                      :model "gpt-test"}]
    (is (= "critical"
           (:verdict (llm/complete sys
                                   provider-cfg
                                   (assoc options :scale {:verdicts ["none" "low" "high" "critical"]})
                                   "judge this"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Invalid verification verdict: critical"
                          (llm/complete sys provider-cfg options "judge this")))))

(deftest unsupported-providers-are-rejected
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Unsupported verification provider: other"
                        (llm/complete {} {:provider "other"} options "verify this"))))
