(ns alida.core.integration.postgres-test
  (:require [alida.core.attestation :as attestation]
            [alida.core.db :as db]
            [alida.core.ledger :as ledger]
            [alida.core.lock :as lock]
            [alida.core.verify :as verify]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]))

(def migration-dir "alida/core/sql")

(def test-database-url
  (System/getenv "ALIDA_TEST_DATABASE_URL"))

(defn- random-db-name
  []
  (str "alida_core_test_" (str/replace (str (random-uuid)) "-" "_")))

(defn- replace-database
  [db-url db-name]
  (str/replace db-url #"/[^/?]+(\?.*)?$" (str "/" db-name "$1")))

(defn- test-db-config
  [jdbc-url]
  {:jdbc_url jdbc-url
   :user (System/getenv "ALIDA_TEST_DATABASE_USER")
   :password (System/getenv "ALIDA_TEST_DATABASE_PASSWORD")})

(defn- with-temp-database
  "Run `f` against a fresh database migrated with the reference DDL. Without
   ALIDA_TEST_DATABASE_URL the test is skipped."
  [f]
  (if-not test-database-url
    (is true "Skipping PostgreSQL integration test; ALIDA_TEST_DATABASE_URL is not set.")
    (let [db-name (random-db-name)
          admin-config (test-db-config (replace-database test-database-url "postgres"))
          db-config (test-db-config (replace-database test-database-url db-name))]
      (with-open [admin-ds (db/datasource admin-config)]
        (jdbc/execute! admin-ds [(str "CREATE DATABASE " db-name)])
        (try
          (db/migrate! db-config migration-dir)
          (with-open [ds (db/datasource db-config)]
            (f db-config ds))
          (finally
            (jdbc/execute! admin-ds [(str "DROP DATABASE IF EXISTS " db-name " WITH (FORCE)")])))))))

(defn- attestation-record
  [overrides]
  (merge {:verification_input_hash "input-hash"
          :attestor "candidate"
          :provider "openai"
          :model "gpt-test"
          :prompt_policy_version "policy-1"
          :deterministic_gate_version "gate-1"
          :verification_input_version "2"
          :llm_verdict "pass"
          :reasoning "Verified"
          :llm_findings []
          :llm_security_findings []
          :raw_response {:verdict "pass"}}
         overrides))

(deftest ^:integration attestations-round-trip-with-trust-order
  (with-temp-database
    (fn [_ ds]
      (attestation/save-attestation! ds nil (attestation-record
                                             {:llm_verdict "caution"
                                              :reasoning "Candidate needs review"
                                              :llm_findings [{:type "possible-issue"}]
                                              :raw_response {:verdict "caution"}}))
      (attestation/save-attestation! ds nil (attestation-record
                                             {:attestor "pre-production"
                                              :reasoning "Pre-production passed"}))
      (let [preferred (attestation/find-attestation ds "input-hash" ["pre-production" "candidate"])
            candidate (attestation/find-attestation ds "input-hash" ["candidate"])]
        (is (= "pre-production" (:attestor preferred)))
        (is (= "pass" (:llm_verdict preferred)))
        (is (= {:verdict "pass"} (:raw_response preferred)))
        (is (= "candidate" (:attestor candidate)))
        (is (= [{:type "possible-issue"}] (:llm_findings candidate)))
        (is (nil? (attestation/find-attestation ds "other-hash" ["candidate"])))))))

(deftest ^:integration attestation-upsert-preserves-created-at
  (with-temp-database
    (fn [_ ds]
      (let [record (attestation-record {:verification_input_hash "stable-input-hash"})]
        (attestation/save-attestation! ds nil record)
        (jdbc/execute! ds
                       ["UPDATE alida_verification_attestations
                         SET created_at = TIMESTAMPTZ '2000-01-01 00:00:00+00',
                             last_used_at = TIMESTAMPTZ '2000-01-01 00:00:00+00'
                         WHERE verification_input_hash = ? AND attestor = ?"
                        (:verification_input_hash record)
                        (:attestor record)])
        (attestation/save-attestation! ds nil record)
        (let [result (jdbc/execute-one!
                      ds
                      ["SELECT created_at = TIMESTAMPTZ '2000-01-01 00:00:00+00'
                                 AS created_at_preserved,
                               last_used_at > TIMESTAMPTZ '2000-01-01 00:00:00+00'
                                 AS last_used_at_advanced
                        FROM alida_verification_attestations
                        WHERE verification_input_hash = ? AND attestor = ?"
                       (:verification_input_hash record)
                       (:attestor record)]
                      db/jdbc-opts)]
          (is (true? (:created_at_preserved result)))
          (is (true? (:last_used_at_advanced result))))))))

(deftest ^:integration attestations-accept-only-verdicts-on-the-scale
  (with-temp-database
    (fn [_ ds]
      (let [urgency {:verdicts ["none" "low" "high"]}]
        (attestation/save-attestation! ds urgency (attestation-record {:llm_verdict "high"}))
        (is (= "high" (:llm_verdict (attestation/find-attestation ds "input-hash" ["candidate"]))))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"Invalid verification verdict: pass"
                              (attestation/save-attestation! ds urgency (attestation-record {}))))))))

(deftest ^:integration prune-keeps-attestations-a-verification-still-references
  (with-temp-database
    (fn [_ ds]
      (let [run (ledger/create-run! ds ledger/default-spec {:scope "docs"})]
        (attestation/save-attestation! ds nil (attestation-record {:verification_input_hash "kept"}))
        (attestation/save-attestation! ds nil (attestation-record {:verification_input_hash "pruned"}))
        (ledger/save-verification! ds ledger/default-spec (:id run)
                                   {:provider "openai"
                                    :model "gpt-test"
                                    :deterministic_verdict "pass"
                                    :llm_verdict "pass"
                                    :final_verdict "pass"
                                    :verification_input_hash "kept"
                                    :llm_result_source "provider"
                                    :attestation_attestor "candidate"})
        (is (= 1 (attestation/prune-unreferenced-attestations!
                  ds
                  [{:verification_input_hash "kept" :attestation_attestor "candidate"}
                   {:verification_input_hash "pruned" :attestation_attestor "candidate"}])))
        (is (some? (attestation/find-attestation ds "kept" ["candidate"])))
        (is (nil? (attestation/find-attestation ds "pruned" ["candidate"])))
        (is (zero? (attestation/prune-unreferenced-attestations! ds [])))))))

(deftest ^:integration run-lifecycle-round-trips-with-events
  (with-temp-database
    (fn [_ ds]
      (let [spec ledger/default-spec
            run (ledger/create-run! ds spec {:scope "docs" :metadata {:inputs 2}})]
        (is (= "created" (:lifecycle_status run)))
        (is (= "docs" (:scope run)))
        (ledger/update-run-status! ds spec (:id run) "running" {:metadata {:step "fetch"}})
        (let [done (ledger/update-run-status! ds spec (:id run) "complete"
                                              {:verification_verdict "caution"})]
          (is (= "complete" (:lifecycle_status done)))
          (is (= "caution" (:verification_verdict done)))
          (is (some? (:finished_at done)))
          (is (= {:inputs 2 :step "fetch"} (db/jsonb-value (:metadata done)))))
        (is (= [(:id run)] (mapv :id (ledger/list-runs ds spec {:scope "docs"}))))
        (is (= [] (ledger/list-runs ds spec {:scope "other"})))
        (is (= ["run-created" "run-status-updated" "run-status-updated"]
               (mapv :event_type
                     (jdbc/execute! ds
                                    ["SELECT event_type FROM alida_events
                                      WHERE run_id = ? AND scope = 'docs' AND actor = 'alida'
                                      ORDER BY created_at, event_type"
                                     (:id run)]
                                    db/jdbc-opts))))
        (testing "unknown statuses, verdicts and runs are rejected"
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid lifecycle status"
                                (ledger/update-run-status! ds spec (:id run) "crawling")))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid verification verdict"
                                (ledger/update-run-status! ds spec (:id run) "complete"
                                                           {:verification_verdict "maybe"})))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown run"
                                (ledger/update-run-status! ds spec (random-uuid) "error"))))))))

(deftest ^:integration verification-records-round-trip
  (with-temp-database
    (fn [_ ds]
      (let [spec ledger/default-spec
            run (ledger/create-run! ds spec {:scope "docs"})]
        (ledger/save-verification! ds spec (:id run)
                                   {:provider "disabled"
                                    :model "llm-verification-disabled"
                                    :deterministic_verdict "pass"
                                    :final_verdict "caution"
                                    :raw_response {:llm_verification_enabled false}})
        (let [record (ledger/get-verification ds (:id run))]
          (is (= "caution" (:final_verdict record)))
          (is (nil? (:llm_verdict record)))
          (is (= {:llm_verification_enabled false} (db/jsonb-value (:raw_response record)))))))))

(deftest ^:integration recorded-verifications-keep-their-attestation
  (with-temp-database
    (fn [_ ds]
      (let [spec ledger/default-spec
            run (ledger/create-run! ds spec {:scope "docs"})
            provider-cfg {:provider "openai" :model "gpt-test" :attestations {:attestor "candidate"}}
            llm-result {:verdict "caution"
                        :reasoning "Review this."
                        :findings []
                        :security_findings []
                        :raw_response {:verdict "caution"}}]
        (verify/record-verification! ds spec provider-cfg {:system-prompt "Judge."} (:id run)
                                     {:deterministic_verdict "pass" :deterministic_findings []}
                                     {:llm-result llm-result
                                      :verification-input-hash "input-hash"
                                      :source "provider"
                                      :attestor "candidate"})
        (is (= {:final_verdict "caution"
                :llm_verdict "caution"
                :verification_input_hash "input-hash"
                :attestation_attestor "candidate"}
               (select-keys (ledger/get-verification ds (:id run))
                            [:final_verdict :llm_verdict :verification_input_hash
                             :attestation_attestor])))
        (is (= "caution" (:llm_verdict (attestation/find-attestation ds "input-hash" ["candidate"]))))
        (is (zero? (attestation/prune-unreferenced-attestations!
                    ds
                    [{:verification_input_hash "input-hash" :attestation_attestor "candidate"}])))))))

(deftest ^:integration advisory-locks-use-held-database-sessions
  (with-temp-database
    (fn [db-config _]
      (with-open [ds (db/datasource db-config)]
        (let [result (lock/with-lock!
                       ds "alida:scope:" "docs"
                       #(try
                          (lock/with-lock! ds "alida:scope:" "docs" (constantly :unexpected))
                          (catch clojure.lang.ExceptionInfo e
                            e)))]
          (is (lock/locked? result))
          (is (= :released
                 (lock/with-lock! ds "alida:scope:" "docs" (constantly :released)))))))))

(deftest ^:integration orphan-reconciliation-marks-unlocked-unfinished-runs
  (with-temp-database
    (fn [_ ds]
      (let [spec ledger/default-spec
            running (ledger/create-run! ds spec {:scope "docs"})
            fresh (ledger/create-run! ds spec {:scope "blog"})
            locked (ledger/create-run! ds spec {:scope "news"})]
        (ledger/update-run-status! ds spec (:id running) "running")
        (ledger/update-run-status! ds spec (:id locked) "running")
        (ledger/with-scope-lock! ds spec "news"
          #(ledger/reconcile-orphaned-runs! ds spec {:stale-after-minutes 360}))
        (is (= {:lifecycle_status "error"
                :error_summary "Marked as orphaned after startup reconciliation"}
               (select-keys (ledger/get-run ds (:id running)) [:lifecycle_status :error_summary])))
        (is (= "created" (:lifecycle_status (ledger/get-run ds (:id fresh)))))
        (is (= "running" (:lifecycle_status (ledger/get-run ds (:id locked)))))
        (ledger/reconcile-orphaned-runs! ds spec {:stale-after-minutes 0})
        (is (= "error" (:lifecycle_status (ledger/get-run ds (:id fresh)))))))))

(def index-spec
  "An application ledger with its own scope column, statuses and run columns."
  {:scope-column "index_name"
   :statuses #{"created" "crawling" "complete" "error" "activated" "rejected"}
   :initial-status "created"
   :error-status "error"
   :active-statuses #{"created" "crawling"}
   :finished-statuses #{"complete" "error"}
   :status-timestamps {"activated" "activated_at" "rejected" "rejected_at"}
   :list-columns ["id" "index_name" "lifecycle_status" "embedding_dimensions" "activated_at"]
   :lock-namespace "alida:index:"
   :actor "indexer"})

(def index-ddl
  ["CREATE TABLE alida_runs (
      id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
      index_name text NOT NULL,
      lifecycle_status text NOT NULL,
      verification_verdict text,
      embedding_dimensions integer NOT NULL,
      started_at timestamptz NOT NULL DEFAULT now(),
      finished_at timestamptz,
      activated_at timestamptz,
      rejected_at timestamptz,
      error_summary text,
      metadata jsonb NOT NULL DEFAULT '{}'::jsonb)"
   "CREATE TABLE alida_events (
      id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
      run_id uuid REFERENCES alida_runs(id) ON DELETE SET NULL,
      index_name text,
      event_type text NOT NULL,
      actor text NOT NULL,
      details jsonb NOT NULL DEFAULT '{}'::jsonb,
      created_at timestamptz NOT NULL DEFAULT now())"])

(deftest ^:integration ledger-spec-adapts-to-an-application-schema
  (with-temp-database
    (fn [db-config _]
      (db/rollback-migration! db-config migration-dir)
      (with-open [ds (db/datasource db-config)]
        (doseq [statement index-ddl]
          (jdbc/execute! ds [statement]))
        (let [run (ledger/create-run! ds index-spec {:scope "docs"
                                                     :columns {:embedding_dimensions 1536}})]
          (is (= 1536 (:embedding_dimensions run)))
          (ledger/update-run-status! ds index-spec (:id run) "crawling")
          (let [activated (ledger/update-run-status! ds index-spec (:id run) "activated")]
            (is (some? (:activated_at activated)))
            (is (nil? (:rejected_at activated)))
            (is (nil? (:finished_at activated))))
          (is (= [{:id (:id run)
                   :index_name "docs"
                   :lifecycle_status "activated"
                   :embedding_dimensions 1536}]
                 (mapv #(dissoc % :activated_at) (ledger/list-runs ds index-spec))))
          (is (= #{"indexer"}
                 (set (map :actor (jdbc/execute! ds ["SELECT actor FROM alida_events WHERE index_name = 'docs'"]
                                                 db/jdbc-opts))))))))))

(deftest ^:integration migration-rollback-removes-the-reference-tables
  (with-temp-database
    (fn [db-config ds]
      (db/rollback-migration! db-config migration-dir)
      (is (= []
             (jdbc/execute!
              ds
              ["SELECT relname FROM pg_class WHERE relname LIKE 'alida_%' ORDER BY relname"]
              db/jdbc-opts))))))

(deftest ledger-spec-identifiers-are-checked
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Invalid SQL identifier"
                        (ledger/list-runs :ds (assoc ledger/default-spec :scope-column "scope; DROP")))))
