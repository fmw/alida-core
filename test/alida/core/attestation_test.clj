(ns alida.core.attestation-test
  (:require [alida.core.attestation :as attestation]
            [alida.core.db :as db]
            [alida.core.verdict :as verdict]
            [clojure.test :refer [deftest is]]))

(def policy
  {:system-prompt "Fixture system prompt"})

(deftest verification-input-hash-matches-the-established-format
  ;; Values computed by the original crawl verifier for the same inputs. A
  ;; change here invalidates every stored attestation.
  (is (= "d6df44ba307b5a9083c585b496bd75e9fe5542edae8b38d343b655553c2341b3"
         (attestation/verification-input-hash
          {:provider "azure-openai"
           :model "gpt-test"
           :api_version "2025-01-01"
           :prompt_policy_version "policy-1"
           :deterministic_gate_version "gate-1"
           :temperature 1}
          policy
          ["first prompt" "second prompt"])))
  (is (= "d1bbffe8db165825de417d51c98a8f98d04c51feaab37c92a69bbf1e640f99a3"
         (attestation/verification-input-hash
          {:provider "openai" :model "gpt-test"}
          policy
          ["only prompt"]))))

(deftest verification-input-hash-covers-the-system-prompt
  (is (not= (attestation/verification-input-hash {:provider "openai" :model "gpt-test"}
                                                 policy
                                                 ["only prompt"])
            (attestation/verification-input-hash {:provider "openai" :model "gpt-test"}
                                                 {:system-prompt "Another prompt"}
                                                 ["only prompt"]))))

(deftest verification-input-hash-covers-model-policy-gate-and-content
  (let [provider-cfg {:provider "openai"
                      :model "gpt-test"
                      :prompt_policy_version "policy-1"
                      :deterministic_gate_version "gate-1"}
        prompts ["first prompt"]
        baseline (attestation/verification-input-hash provider-cfg policy prompts)]
    (doseq [changed [(assoc provider-cfg :model "other-model")
                     (assoc provider-cfg :prompt_policy_version "policy-2")
                     (assoc provider-cfg :deterministic_gate_version "gate-2")
                     (assoc provider-cfg :temperature 1)]]
      (is (not= baseline (attestation/verification-input-hash changed policy prompts))))
    (is (not= baseline
              (attestation/verification-input-hash provider-cfg policy ["changed prompt"])))))

(deftest verification-input-hash-covers-provider-endpoint-semantics
  (let [prompts ["verify this"]
        azure-cfg {:provider "azure-openai"
                   :endpoint "https://pre-production.openai.azure.com"
                   :deployment_name "pre-production-verifier"
                   :model "gpt-test-2026-08-01"
                   :api_version "2024-02-01"}
        azure-hash (attestation/verification-input-hash azure-cfg policy prompts)
        vertex-cfg {:provider "vertex-ai"
                    :project "pre-production-project"
                    :location "europe-west4"
                    :model "gemini-test"}
        vertex-hash (attestation/verification-input-hash vertex-cfg policy prompts)]
    (is (not= azure-hash
              (attestation/verification-input-hash
               (assoc azure-cfg :api_version "2026-01-01")
               policy
               prompts)))
    (is (= azure-hash
           (attestation/verification-input-hash
            (dissoc azure-cfg :api_version)
            policy
            prompts)))
    (is (= azure-hash
           (attestation/verification-input-hash
            (assoc azure-cfg
                   :endpoint "https://candidate.openai.azure.com"
                   :deployment_name "candidate-verifier")
            policy
            prompts)))
    (is (not= vertex-hash
              (attestation/verification-input-hash
               (assoc vertex-cfg :location "us-central1")
               policy
               prompts)))
    (is (= vertex-hash
           (attestation/verification-input-hash
            (assoc vertex-cfg :project "candidate-project")
            policy
            prompts)))))

(def cached-record
  {:verification_input_hash "input-hash"
   :attestor "pre-production"
   :llm_verdict "pass"
   :reasoning "Previously verified"
   :llm_findings [{:type "consistent"}]
   :llm_security_findings []
   :raw_response {:verdict "pass"}})

(deftest attested-verdicts-are-normalized-and-validated-on-read
  (let [result (#'attestation/attestation->llm-result
                policy
                (assoc cached-record :llm_verdict "FAIL"))]
    (is (= "fail" (:verdict result)))
    (is (= "fail" (verdict/strictest nil (:verdict result) "pass"))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Invalid verification verdict"
                        (#'attestation/attestation->llm-result
                         policy
                         (assoc cached-record :llm_verdict "unknown")))))

(deftest trusted-attestations-take-precedence-over-the-local-cache
  (let [opened-config (atom nil)
        closed? (atom false)
        trusted-ds (reify java.io.Closeable
                     (close [_] (reset! closed? true)))
        verification-cfg {:attestations
                          {:attestor "production"
                           :trusted_sources
                           [{:name "pre-production"
                             :type "postgres"
                             :jdbc_url "jdbc:postgresql://example.test/attestations"
                             :user "reader"
                             :password "secret"
                             :attestors ["pre-production"]}]}}]
    (with-redefs [db/datasource (fn [database]
                                  (reset! opened-config database)
                                  trusted-ds)
                  attestation/find-attestation
                  (fn [ds input-hash attestors]
                    (is (= trusted-ds ds))
                    (is (= "input-hash" input-hash))
                    (is (= ["pre-production"] attestors))
                    cached-record)]
      (is (= {:llm-result {:verdict "pass"
                           :reasoning "Previously verified"
                           :findings [{:type "consistent"}]
                           :security_findings []
                           :raw_response {:verdict "pass"}}
              :source "trusted:pre-production"
              :attestor "pre-production"}
             (attestation/find-result :local-ds verification-cfg policy "input-hash"))))
    (is (= {:jdbc_url "jdbc:postgresql://example.test/attestations"
            :user "reader"
            :password "secret"
            :read_only true
            :max_pool_size 1}
           @opened-config))
    (is @closed?)))

(deftest local-cache-is-used-when-no-trusted-attestation-matches
  (let [verification-cfg {:attestations {:attestor "candidate"}}]
    (with-redefs [attestation/find-attestation
                  (fn [ds input-hash attestors]
                    (is (= :local-ds ds))
                    (is (= "input-hash" input-hash))
                    (is (= ["candidate"] attestors))
                    (assoc cached-record :attestor "candidate"))]
      (is (= "cache"
             (:source (attestation/find-result :local-ds
                                               verification-cfg
                                               policy
                                               "input-hash")))))))

(deftest cached-batch-reasoning-is-normalized-for-current-reports
  (let [raw-batches [{:verdict "pass" :reasoning "Batch one passed."}
                     {:verdict "caution" :reasoning "Review batch two."}]
        verification-cfg {:attestations {:attestor "candidate"}}]
    (with-redefs [attestation/find-attestation
                  (fn [& _]
                    (assoc cached-record
                           :attestor "candidate"
                           :llm_verdict "caution"
                           :reasoning "Batch one passed.\n\nReview batch two."
                           :raw_response {:batches raw-batches}))]
      (let [result (:llm-result
                    (attestation/find-result :local-ds
                                             verification-cfg
                                             policy
                                             "input-hash"))]
        (is (= (str "2 verification batches reviewed: 1 passed; 1 flagged for review."
                    "\n\nReview reason:"
                    "\n- Batch 2 (caution): Review batch two.")
               (:reasoning result)))
        (is (= raw-batches (get-in result [:raw_response :batches])))))))

(deftest provider-results-are-saved-as-local-attestations
  (let [saved (atom nil)
        verification-cfg {:provider "openai"
                          :model "gpt-test"
                          :prompt_policy_version "policy-1"
                          :deterministic_gate_version "gate-1"
                          :attestations {:attestor "candidate"}}
        llm-result {:verdict "caution"
                    :reasoning "Review this"
                    :findings [{:type "possible-issue"}]
                    :security_findings []
                    :raw_response {:verdict "caution"}}]
    (with-redefs [attestation/save-attestation!
                  (fn [ds _scale record]
                    (is (= :local-ds ds))
                    (reset! saved record))]
      (is (= "candidate"
             (attestation/save-result! :local-ds
                                       verification-cfg
                                       policy
                                       "input-hash"
                                       llm-result))))
    (is (= {:verification_input_hash "input-hash"
            :attestor "candidate"
            :provider "openai"
            :model "gpt-test"
            :prompt_policy_version "policy-1"
            :deterministic_gate_version "gate-1"
            :verification_input_version "2"
            :llm_verdict "caution"
            :reasoning "Review this"
            :llm_findings [{:type "possible-issue"}]
            :llm_security_findings []
            :raw_response {:verdict "caution"}}
           @saved))))

(deftest attestations-can-be-disabled
  (with-redefs [attestation/find-attestation
                (fn [& _] (throw (ex-info "cache should not be read" {})))
                attestation/save-attestation!
                (fn [& _] (throw (ex-info "cache should not be written" {})))]
    (is (nil? (attestation/find-result :local-ds
                                       {:attestations {:enabled false}}
                                       policy
                                       "input-hash")))
    (is (nil? (attestation/save-result! :local-ds
                                        {:attestations {:enabled false}}
                                        policy
                                        "input-hash"
                                        {:verdict "pass"})))))

(deftest verification-input-hash-covers-a-non-default-scale
  (let [provider-cfg {:provider "openai" :model "gpt-test"}
        hash-for #(attestation/verification-input-hash provider-cfg
                                                        (assoc policy :scale {:verdicts %})
                                                        ["only prompt"])]
    (is (= "d1bbffe8db165825de417d51c98a8f98d04c51feaab37c92a69bbf1e640f99a3"
           (hash-for ["pass" "caution" "fail"])))
    (is (not= (hash-for ["none" "low" "high"])
              (hash-for ["low" "none" "high"])))
    (is (not= (hash-for ["none" "low" "high"])
              (hash-for ["none" "high"])))))
