(ns alida.core.llm.openai
  (:require [alida.core.llm :as llm]
            [clojure.data.json :as json]))

(def endpoint
  "https://api.openai.com/v1/chat/completions")

(defn- response-content
  [response]
  (or (get-in response [:choices 0 :message :content])
      (throw (ex-info "Verification provider response did not include message content"
                      {:type :alida.verify.openai/missing-content
                       :response response}))))

(defmethod llm/complete :openai
  [sys provider-cfg options prompt]
  (let [api-key (llm/require-config! provider-cfg :api_key)
        model (llm/require-config! provider-cfg :model)
        response (llm/request-json!
                  sys
                  {:method :post
                   :url endpoint
                   :headers {"Authorization" (str "Bearer " api-key)
                             "Content-Type" "application/json"}
                   :body (json/write-str
                          (merge
                           (llm/chat-completion-parameters provider-cfg)
                           {:model model
                            :response_format {:type "json_object"}
                            :messages [{:role "system"
                                        :content (llm/system-prompt! options)}
                                       {:role "user"
                                        :content prompt}]}))})]
    (llm/parse-structured-verdict options (response-content response))))
