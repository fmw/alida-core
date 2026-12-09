(ns alida.core.config-test
  (:require [alida.core.config :as config]
            [alida.core.config.schema :as schema]
            [clj-yaml.core :as yaml]
            [clojure.test :refer [deftest is testing]]))

(def Config
  [:map {:closed true}
   [:database {:optional true} schema/Database]
   [:verification schema/Verification]
   [:notifications {:optional true} schema/Notifications]])

(def valid-config
  {:database {:jdbc_url "jdbc:postgresql://localhost/alida"}
   :verification {:provider "openai"
                  :model "gpt-4.1-mini"
                  :api_key "test-key"}
   :notifications {:slack_webhook_url "https://example.test/slack"
                   :label "staging"}})

(defn- load-config
  [path]
  (let [loaded (config/validate-schema! Config (config/load-yaml path))]
    (config/validate-verification! (:verification loaded))
    loaded))

(defn- load-from-map
  "Round-trip a config map through YAML to exercise the loading path."
  [cfg]
  (let [file (java.io.File/createTempFile "alida-config" ".yml")]
    (try
      (spit file (yaml/generate-string cfg))
      (load-config (.getPath file))
      (finally (.delete file)))))

(defn- rejects
  "A nil override removes the key."
  [message verification-overrides]
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        message
                        (load-from-map (update valid-config
                                              :verification
                                              #(into {}
                                                     (remove (comp nil? val))
                                                     (merge % verification-overrides)))))))

(deftest valid-config-loads
  (is (= valid-config (load-from-map valid-config))))

(deftest environment-references-are-required
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Environment variable ALIDA_CORE_TEST_UNSET_VARIABLE is required"
                        (load-from-map (assoc-in valid-config
                                                 [:verification :api_key]
                                                 "${ALIDA_CORE_TEST_UNSET_VARIABLE}")))))

(deftest schema-errors-redact-secret-values
  (let [e (try
            (config/validate-schema! Config (assoc-in valid-config [:verification :api_key] 42))
            nil
            (catch clojure.lang.ExceptionInfo e e))]
    (is (re-find #"Invalid Alida config" (ex-message e)))
    (is (= {:verification {:api_key "<redacted>"}} (:errors (ex-data e)))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"disallowed key"
                        (config/validate-schema! Config (assoc valid-config :unknown true)))))

(deftest structural-hash-redacts-secrets
  (testing "secret values do not change the structural hash"
    (is (= (config/structural-config-hash (assoc-in valid-config [:verification :api_key] "a"))
           (config/structural-config-hash (assoc-in valid-config [:verification :api_key] "b")))))
  (testing "other values do"
    (is (not= (config/structural-config-hash (assoc-in valid-config [:verification :model] "a"))
              (config/structural-config-hash (assoc-in valid-config [:verification :model] "b"))))))

(deftest verification-provider-keys-are-required
  (rejects #"provider openai requires api_key" {:api_key nil})
  (rejects #"provider azure-openai requires endpoint"
           {:provider "azure-openai" :deployment_name "verifier"})
  (rejects #"provider azure-openai requires model"
           {:provider "azure-openai"
            :endpoint "https://example.openai.azure.com"
            :deployment_name "verifier"
            :model nil})
  (rejects #"provider vertex-ai requires project"
           {:provider "vertex-ai" :location "europe-west4" :api_key nil}))

(deftest disabled-verification-does-not-require-provider-secrets
  (is (some? (load-from-map (assoc valid-config :verification {:enabled false})))))

(deftest verification-options-are-validated
  (rejects #"temperature must be between 0.0 and 2.0" {:temperature 2.5})
  (rejects #"top_p must be between 0.0 and 1.0" {:top_p 1.5})
  (rejects #"configure temperature or top_p, not both" {:temperature 1 :top_p 0.5})
  (rejects #"max_completion_tokens must be positive" {:max_completion_tokens 0})
  (rejects #"does not support OpenAI chat completion parameters"
           {:provider "vertex-ai" :project "p" :location "l" :verbosity "low"})
  (rejects #"max_prompt_tokens must be positive" {:max_prompt_tokens 0})
  (rejects #"max_retries must be positive" {:max_retries 0})
  (rejects #"retry_jitter_ms must be zero or positive" {:retry_jitter_ms -1})
  (rejects #"inter_prompt_delay_ms must be zero or positive" {:inter_prompt_delay_ms -1})
  (is (some? (load-from-map (update valid-config :verification merge
                                    {:temperature nil
                                     :retry_jitter_ms 0
                                     :inter_prompt_delay_ms 0})))))

(deftest verification-attestations-config-loads
  (let [attestations {:attestor "candidate"
                      :trusted_sources [{:name "pre-production"
                                         :type "postgres"
                                         :jdbc_url "jdbc:postgresql://example.test/attestations"
                                         :user "reader"
                                         :password "secret"
                                         :attestors ["pre-production"]}]}
        loaded (load-from-map (assoc-in valid-config [:verification :attestations] attestations))]
    (is (= attestations (get-in loaded [:verification :attestations])))
    (is (= (config/structural-config-hash
            (assoc-in valid-config
                      [:verification :attestations :trusted_sources]
                      [(assoc (first (:trusted_sources attestations)) :password "first")]))
           (config/structural-config-hash
            (assoc-in valid-config
                      [:verification :attestations :trusted_sources]
                      [(assoc (first (:trusted_sources attestations)) :password "second")]))))))

(deftest verification-attestations-config-is-validated
  (doseq [[attestations message]
          [[{:attestor " "} #"attestor must not be blank"]
           [{:trusted_sources [{:name "source"
                                :type "postgres"
                                :jdbc_url "jdbc:postgresql://example.test/attestations"
                                :attestors []}]}
            #"requires at least one attestor"]
           [{:trusted_sources [{:name "source"
                                :type "postgres"
                                :jdbc_url "jdbc:postgresql://example.test/attestations"
                                :attestors ["one" " "]}]}
            #"contains a blank attestor"]
           [{:trusted_sources [{:name "source"
                                :type "postgres"
                                :jdbc_url "jdbc:postgresql://example.test/attestations"
                                :max_pool_size 0
                                :attestors ["one"]}]}
            #"max_pool_size must be positive"]
           [{:trusted_sources [{:name "source"
                                :type "postgres"
                                :jdbc_url "jdbc:postgresql://example.test/one"
                                :attestors ["one"]}
                               {:name "source"
                                :type "postgres"
                                :jdbc_url "jdbc:postgresql://example.test/two"
                                :attestors ["two"]}]}
            #"source names must be unique"]]]
    (rejects message {:attestations attestations})))
