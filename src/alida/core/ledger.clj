(ns alida.core.ledger
  "The run ledger: one row per run in alida_runs, an audit row per change in
   alida_events, and a run's verification record in alida_verifications. The
   reference DDL is resources/alida/core/sql. A ledger spec describes the
   application's columns and lifecycle:

   {:scope-column       column naming what a run covers, also in alida_events
    :statuses           every lifecycle status
    :initial-status     status of a new run
    :error-status       status reconciliation gives an orphaned run
    :active-statuses    statuses of a run that has not finished
    :finished-statuses  statuses that stamp finished_at
    :status-timestamps  optional {status column}, stamped on entering status
    :list-columns       optional columns `list-runs` returns
    :lock-namespace     advisory lock namespace, one lock per scope
    :actor              alida_events.actor for the application's own events
    :scale              verdict scale, default `verdict/default-scale`}"
  (:require [alida.core.db :as db]
            [alida.core.lock :as lock]
            [alida.core.verdict :as verdict]
            [clojure.string :as str]
            [next.jdbc :as jdbc]))

(def default-spec
  "Matches the reference DDL."
  {:scope-column "scope"
   :statuses #{"created" "running" "complete" "error"}
   :initial-status "created"
   :error-status "error"
   :active-statuses #{"created" "running"}
   :finished-statuses #{"complete" "error"}
   :lock-namespace "alida:scope:"
   :actor "alida"})

(def default-stale-run-timeout-minutes 360)
(def default-list-limit 50)

(defn- identifier
  [value]
  (let [s (name value)]
    (when-not (re-matches #"[a-z_][a-z0-9_]*" s)
      (throw (ex-info (str "Invalid SQL identifier in ledger spec: " s)
                      {:type ::invalid-identifier
                       :identifier s})))
    s))

(defn require-spec!
  "Check a ledger spec: its status sets are non-empty and drawn from :statuses,
   and its column names are plain identifiers. Every ledger function calls it,
   so a malformed spec fails before any SQL runs."
  [{:keys [statuses initial-status error-status active-statuses finished-statuses
           status-timestamps list-columns scope-column lock-namespace actor scale]
    :as spec}]
  (letfn [(invalid! [message]
            (throw (ex-info (str "Invalid ledger spec: " message)
                            {:type ::invalid-spec})))
          (status-subset! [k value]
            (when-not (and (set? value) (seq value) (every? statuses value))
              (invalid! (str k " must be a non-empty subset of :statuses"))))]
    (when-not (or (string? scope-column) (keyword? scope-column))
      (invalid! ":scope-column must be a string or keyword"))
    (when-not (and (set? statuses) (seq statuses) (every? string? statuses))
      (invalid! ":statuses must be a non-empty set of strings"))
    (doseq [[k status] {:initial-status initial-status :error-status error-status}]
      (when-not (contains? statuses status)
        (invalid! (str k " must be one of :statuses"))))
    (status-subset! :active-statuses active-statuses)
    (status-subset! :finished-statuses finished-statuses)
    (when-not (every? statuses (keys status-timestamps))
      (invalid! ":status-timestamps keys must be in :statuses"))
    (when-not (and (string? lock-namespace) (seq lock-namespace))
      (invalid! ":lock-namespace must be a non-empty string"))
    (when-not (and (string? actor) (seq actor))
      (invalid! ":actor must be a non-empty string"))
    (verdict/require-scale! scale)
    (when (and (some? list-columns) (empty? list-columns))
      (invalid! ":list-columns must not be empty"))
    (run! identifier (concat [scope-column] (vals status-timestamps) list-columns)))
  spec)

(defn- scope-column
  [spec]
  (identifier (:scope-column spec)))

(defn- require-status!
  [spec status]
  (when-not (contains? (:statuses spec) status)
    (throw (ex-info (str "Invalid lifecycle status: " status)
                    {:status status
                     :valid (:statuses spec)})))
  status)

(defn- require-verdict!
  [spec value]
  (when-not (contains? (verdict/valid-verdicts (:scale spec)) value)
    (throw (ex-info (str "Invalid verification verdict: " value)
                    {:verdict value
                     :valid (verdict/valid-verdicts (:scale spec))})))
  value)

(defn record-event!
  [connectable spec {:keys [run_id scope event_type actor details]}]
  (require-spec! spec)
  (jdbc/execute-one!
   connectable
   [(str "INSERT INTO alida_events (run_id, " (scope-column spec) ", event_type, actor, details)
          VALUES (?, ?, ?, ?, ?)
          RETURNING *")
    (db/uuid-value run_id)
    scope
    event_type
    (or actor (:actor spec))
    (db/jsonb (or details {}))]
   db/jdbc-opts))

(defn create-run!
  "Insert a run in the initial status and record a run-created event. `columns`
   holds the application's own NOT NULL run columns."
  [connectable spec {:keys [scope columns metadata]}]
  (require-spec! spec)
  (let [column-names (mapv identifier (keys columns))
        status (:initial-status spec)]
    (jdbc/with-transaction [tx connectable]
      (let [run (jdbc/execute-one!
                 tx
                 (into [(str "INSERT INTO alida_runs ("
                             (str/join ", " (concat [(scope-column spec) "lifecycle_status"]
                                                    column-names
                                                    ["metadata"]))
                             ") VALUES ("
                             (str/join ", " (repeat (+ 3 (count column-names)) "?"))
                             ") RETURNING *")
                        scope
                        (require-status! spec status)]
                       (concat (vals columns)
                               [(db/jsonb (or metadata {}))]))
                 db/jdbc-opts)]
        (record-event! tx spec {:run_id (:id run)
                                :scope scope
                                :event_type "run-created"
                                :details {:lifecycle_status (:lifecycle_status run)}})
        run))))

(defn get-run
  [connectable run-id]
  (jdbc/execute-one!
   connectable
   ["SELECT * FROM alida_runs WHERE id = ?" (db/uuid-value run-id)]
   db/jdbc-opts))

(defn- list-columns
  [spec]
  (or (some->> (:list-columns spec) (map identifier) (str/join ", "))
      (str "id, " (scope-column spec)
           ", lifecycle_status, verification_verdict, started_at, finished_at")))

(defn list-runs
  "Newest first, optionally restricted to one scope."
  ([connectable spec]
   (list-runs connectable spec {}))
  ([connectable spec {:keys [scope limit]}]
   (require-spec! spec)
   (let [limit (or limit default-list-limit)
         select (str "SELECT " (list-columns spec) " FROM alida_runs")]
     (jdbc/execute!
      connectable
      (if scope
        [(str select " WHERE " (scope-column spec) " = ? ORDER BY started_at DESC LIMIT ?")
         scope
         limit]
        [(str select " ORDER BY started_at DESC LIMIT ?")
         limit])
      db/jdbc-opts))))

(defn- status-timestamp-assignments
  [spec]
  (map (fn [[status column]]
         [(str (identifier column) " = CASE WHEN ? = ? THEN now() ELSE " (identifier column) " END")
          [status]])
       (sort-by key (:status-timestamps spec))))

(defn update-run-status!
  "Move a run to `status`, merging `metadata` into its metadata and keeping an
   existing verdict or error summary unless a new one is given. Records a
   run-status-updated event in the same transaction."
  ([connectable spec run-id status]
   (update-run-status! connectable spec run-id status nil))
  ([connectable spec run-id status {:keys [error_summary verification_verdict metadata]}]
   (require-spec! spec)
   (require-status! spec status)
   (when verification_verdict
     (require-verdict! spec verification_verdict))
   (let [finished (vec (sort (:finished-statuses spec)))
         timestamps (status-timestamp-assignments spec)
         sql (str "UPDATE alida_runs
                   SET lifecycle_status = ?,
                       verification_verdict = COALESCE(?, verification_verdict),
                       error_summary = COALESCE(?, error_summary),
                       metadata = metadata || COALESCE(?::jsonb, '{}'::jsonb),
                       finished_at = CASE
                         WHEN ? IN (" (str/join ", " (repeat (count finished) "?")) ")
                              AND finished_at IS NULL THEN now()
                         ELSE finished_at
                       END"
                  (str/join (map #(str ",\n " (first %)) timestamps))
                  " WHERE id = ? RETURNING *")
         params (concat [status
                         verification_verdict
                         error_summary
                         (when metadata (db/jsonb metadata))
                         status]
                        finished
                        (mapcat (fn [[_ [timestamp-status]]] [status timestamp-status])
                                timestamps)
                        [(db/uuid-value run-id)])]
     (jdbc/with-transaction [tx connectable]
       (let [run (jdbc/execute-one! tx (into [sql] params) db/jdbc-opts)]
         (when-not run
           (throw (ex-info (str "Unknown run: " run-id) {:run-id run-id})))
         (record-event! tx spec {:run_id (:id run)
                                 :scope (get run (keyword (:scope-column spec)))
                                 :event_type "run-status-updated"
                                 :details {:lifecycle_status status
                                           :verification_verdict verification_verdict
                                           :error_summary error_summary}})
         run)))))

(defn with-scope-lock!
  [connectable spec scope f]
  (require-spec! spec)
  (lock/with-lock! connectable (:lock-namespace spec) scope f))

(defn reconcile-orphaned-runs!
  "Mark unfinished runs as errors when no live process holds their scope's lock.
   A run still in the initial status is left alone until it is stale, because
   its process may not have taken the lock yet."
  ([connectable spec]
   (reconcile-orphaned-runs! connectable spec {}))
  ([connectable spec {:keys [stale-after-minutes]}]
   (require-spec! spec)
   (let [stale-after-minutes (or stale-after-minutes default-stale-run-timeout-minutes)
         active (vec (sort (:active-statuses spec)))
         candidates (jdbc/execute!
                     connectable
                     (into [(str "SELECT *,
                                         started_at < now() - (? * interval '1 minute') AS stale
                                  FROM alida_runs
                                  WHERE lifecycle_status IN ("
                                 (str/join ", " (repeat (count active) "?"))
                                 ")
                                  ORDER BY started_at")
                            stale-after-minutes]
                           active)
                     db/jdbc-opts)]
     (reduce
      (fn [reconciled run]
        (try
          (with-scope-lock!
            connectable
            spec
            (get run (keyword (:scope-column spec)))
            #(if (or (:stale run)
                     (not= (:initial-status spec) (:lifecycle_status run)))
               (conj reconciled
                     (update-run-status!
                      connectable
                      spec
                      (:id run)
                      (:error-status spec)
                      {:error_summary "Marked as orphaned after startup reconciliation"}))
               reconciled))
          (catch Exception e
            (if (lock/locked? e)
              reconciled
              (throw e)))))
      []
      candidates))))

(defn save-verification!
  "Upsert a run's verification record. A record carrying
   verification_input_hash and attestation_attestor is what keeps that
   attestation from being pruned."
  [connectable spec run-id {:keys [provider model deterministic_verdict deterministic_findings
                                   llm_verdict final_verdict reasoning llm_security_findings
                                   raw_response verification_input_hash llm_result_source
                                   attestation_attestor]}]
  (require-spec! spec)
  (require-verdict! spec deterministic_verdict)
  (when llm_verdict
    (require-verdict! spec llm_verdict))
  (when final_verdict
    (require-verdict! spec final_verdict))
  (jdbc/execute-one!
   connectable
   ["INSERT INTO alida_verifications
       (run_id, provider, model, deterministic_verdict, deterministic_findings, llm_verdict,
        final_verdict, reasoning, llm_security_findings, raw_response, verification_input_hash,
        llm_result_source, attestation_attestor)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
     ON CONFLICT (run_id) DO UPDATE
     SET provider = EXCLUDED.provider,
         model = EXCLUDED.model,
         deterministic_verdict = EXCLUDED.deterministic_verdict,
         deterministic_findings = EXCLUDED.deterministic_findings,
         llm_verdict = EXCLUDED.llm_verdict,
         final_verdict = EXCLUDED.final_verdict,
         reasoning = EXCLUDED.reasoning,
         llm_security_findings = EXCLUDED.llm_security_findings,
         raw_response = EXCLUDED.raw_response,
         verification_input_hash = EXCLUDED.verification_input_hash,
         llm_result_source = EXCLUDED.llm_result_source,
         attestation_attestor = EXCLUDED.attestation_attestor,
         created_at = now()
     RETURNING *"
    (db/uuid-value run-id)
    provider
    model
    deterministic_verdict
    (db/jsonb (or deterministic_findings []))
    llm_verdict
    final_verdict
    reasoning
    (db/jsonb (or llm_security_findings []))
    (db/jsonb (or raw_response {}))
    verification_input_hash
    llm_result_source
    attestation_attestor]
   db/jdbc-opts))

(defn get-verification
  [connectable run-id]
  (jdbc/execute-one!
   connectable
   ["SELECT * FROM alida_verifications WHERE run_id = ?" (db/uuid-value run-id)]
   db/jdbc-opts))
