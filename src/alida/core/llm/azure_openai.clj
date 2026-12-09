(ns alida.core.llm.azure-openai
  (:require [alida.core.llm :as llm]
            [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.net URLEncoder]))

(defn- encode
  [value]
  (str/replace (URLEncoder/encode (str value) "UTF-8") "+" "%20"))

(defn- endpoint
  [provider-cfg]
  (let [base-url (llm/require-config! provider-cfg :endpoint)
        deployment-name (llm/require-config! provider-cfg :deployment_name)
        api-version (or (:api_version provider-cfg) llm/default-azure-openai-api-version)]
    (str (if (.endsWith base-url "/")
           (subs base-url 0 (dec (count base-url)))
           base-url)
         "/openai/deployments/"
         (encode deployment-name)
         "/chat/completions?api-version="
         (encode api-version))))

(defn- response-content
  [response]
  (or (get-in response [:choices 0 :message :content])
      (throw (ex-info "Azure OpenAI verification response did not include message content"
                      {:type :alida.verify.azure-openai/missing-content
                       :response response}))))

(defmethod llm/complete :azure-openai
  [sys provider-cfg options prompt]
  (let [api-key (llm/require-config! provider-cfg :api_key)
        response (llm/request-json!
                  sys
                  {:method :post
                   :url (endpoint provider-cfg)
                   :headers {"api-key" api-key
                             "Content-Type" "application/json"}
                   :body (json/write-str
                          (merge
                           (llm/chat-completion-parameters provider-cfg)
                           {:response_format {:type "json_object"}
                            :messages [{:role "system"
                                        :content (llm/system-prompt! options)}
                                       {:role "user"
                                        :content prompt}]}))})]
    (llm/parse-structured-verdict options (response-content response))))
