# Alida Core

Alida Core is the shared library behind the Alida apps. It covers the parts that don't depend on what an app monitors:

- calling an LLM for a structured verdict, with retries;
- combining verdicts across many prompts;
- reusing earlier verdicts through attestations;
- recording runs in a PostgreSQL ledger;
- reporting to Slack.

An app supplies the domain: what it collects, how it builds prompts, which verdicts exist and what happens after a verdict.

The library is written in Clojure and stores its data in PostgreSQL.

## Installation

Use it as a git dependency pinned to a commit:

```clojure
{:deps {io.github.fmw/alida-core {:git/url "https://github.com/fmw/alida-core.git"
                                  :git/sha "COMMIT_SHA"}}}
```

## Namespaces

| Namespace | Purpose |
|---|---|
| `alida.core.verdict` | Verdict scales, structured verdict parsing, final-verdict policies |
| `alida.core.llm` | Provider-neutral completion: `complete`, `complete-with-retries`, request helpers |
| `alida.core.llm.openai`, `.azure-openai`, `.vertex-ai` | Provider adapters; require the ones you configure |
| `alida.core.batch` | Combining per-prompt verdicts and the optional prose summary |
| `alida.core.verify` | Running an LLM review over a list of prompts, with attestation reuse |
| `alida.core.attestation` | Verification input hash and the attestation store |
| `alida.core.ledger` | Run ledger: runs, events, verification records, orphan reconciliation |
| `alida.core.lock` | PostgreSQL advisory locks |
| `alida.core.db` | Connection pool, JSONB helpers, migratus plumbing |
| `alida.core.config`, `alida.core.config.schema` | YAML loading, `${VAR}` interpolation, malli schemas, verification config checks |
| `alida.core.env` | Environment interpolation and secret redaction |
| `alida.core.retry` | Retry with exponential backoff, jitter and `Retry-After` |
| `alida.core.log` | mulog events under names the application chooses |
| `alida.core.notify.slack` | Slack incoming-webhook posts |
| `alida.core.system` | Integrant keys `:alida/config` and `:alida/log` |

Functions that do I/O take a system map `sys` as their first argument. Tests can put stubs in it:

- `:alida/http-request` replaces the HTTP client;
- `:alida/sleep` replaces the sleep between retries;
- `:alida/random-int` replaces the jitter source.

## Log events and error types

Core logs with mulog. An app chooses the name of each component's events with `:alida/event-names` in its system map. `:mulog/namespace` follows the same choice:

```clojure
{:alida/event-names {:retry {:namespace "my.app.retry"}
                     :verify {:namespace "my.app.review" :prefix "llm-"}}}
;; :verify events are then :my.app.review/llm-prompt-start and so on.
```

The defaults are `alida.core.retry` and `alida.core.verify` with no prefix. Pick names once and keep them: log queries and alerts key on them.

Error `ex-info` `:type` keywords are a stable contract. They keep the `alida.verify` and `alida.config` names from the first Alida app, for example `:alida.verify/http-error` and `:alida.config/invalid`.

## Verdicts and policies

A verdict scale lists its verdicts from least to most strict. The first one is the clear verdict. The outcome labels phrase batch tallies:

```clojure
verdict/default-scale
;; {:verdicts ["pass" "caution" "fail"]
;;  :outcome-labels {"pass" "passed" "caution" "flagged for review" "fail" "failed"}}
```

A verification policy holds the inputs of an LLM review:

```clojure
{:system-prompt "..."                  ; required
 :scale {:verdicts [...] ...}          ; default verdict/default-scale
 :final-verdict (fn [scale deterministic-verdict llm-verdict] ...)
 :prose-summary {:system-prompt "..."  ; optional; omit to skip the summary call
                 :version "1"}}
```

The provider must return a JSON object with the keys `verdict`, `reasoning`, `findings` and `security_findings`. The verdict must be on the scale. Write the system prompt to ask for that.

`:final-verdict` combines an app's own deterministic verdict with the LLM verdict. The default is `verdict/default-final-verdict-policy`: it takes the stricter of the two. When the LLM review did not run, the result is at least one step above the clear verdict, so an incomplete review never earns a clear result. `verdict/strictest-with-floor` builds the same rule with another floor.

## Running a review

```clojure
(require '[alida.core.verify :as verify]
         '[alida.core.llm.openai])

(let [llm-details (when llm-enabled?
                    (verify/resolve-llm-verification!
                     sys ds provider-cfg policy {:run-id run-id} prompts))]
  ;; The map after `policy` holds fields added to every log event of this review.
  (verify/record-verification! ds ledger-spec provider-cfg policy run-id
                               {:deterministic_verdict "pass" :deterministic_findings []}
                               llm-details))
;; => the saved verification record, including :final_verdict
```

`provider-cfg` is the `verification` config section. `resolve-llm-verification!` hashes the prompts together with their semantic configuration. The hash also covers the verdict scale when it differs from the default. The function reuses an attestation for that hash when one exists: first from the trusted databases, in the order configured, then from the local one. Otherwise it sends each prompt and combines the verdicts. Keep run identifiers out of the prompts so that equivalent inputs hash the same across environments.

`record-verification!` applies the final-verdict rule and saves the run's record in `alida_verifications`. It then saves a provider or locally cached result as this database's attestation. That order matters: a concurrent prune then either sees the run's reference and keeps the attestation, or runs first and lets the save recreate it. Pass nil as the last argument when the LLM review did not run.

Both functions check the policy first (`verify/require-policy!`), so a malformed policy fails before any provider call.

## Run ledger

The ledger expects the tables in [`resources/alida/core/sql`](resources/alida/core/sql): `alida_runs`, `alida_events`, `alida_verifications` and `alida_verification_attestations`. The files are migratus migrations. Copy them into your app's migration directory and run `db/migrate!` with that directory. An app may add NOT NULL columns of its own to `alida_runs`.

A ledger spec describes the app's columns and lifecycle. `ledger/default-spec` matches the reference DDL:

```clojure
{:scope-column "scope"                 ; what a run covers; also in alida_events
 :statuses #{"created" "running" "complete" "error"}
 :initial-status "created"
 :error-status "error"
 :active-statuses #{"created" "running"}
 :finished-statuses #{"complete" "error"}  ; these stamp finished_at
 :status-timestamps {}                 ; optional {status column}
 :list-columns nil                     ; optional columns for list-runs
 :lock-namespace "alida:scope:"
 :actor "alida"
 :scale nil}                           ; verdict scale; default verdict/default-scale
```

The main functions:

- `create-run!` takes `{:scope :columns :metadata}`; `:columns` holds the app's extra run columns.
- `update-run-status!` merges metadata and records an event in the same transaction.
- `reconcile-orphaned-runs!` marks unfinished runs as errors unless a live process holds their scope's lock. A run still in its initial status is left alone until it is stale.
- `with-scope-lock!` holds the advisory lock for one scope while a run is in progress.

Every ledger function checks its spec first (`ledger/require-spec!`). An app can also call it at startup.

The ledger validates stored verdicts against the spec's `:scale`, so it must be the policy's scale. `record-verification!` checks this, but only after the provider calls, so call `verify/require-ledger-scale!` at startup as well.

## Configuration

`config/load-yaml` reads a YAML file and resolves `${VAR}` references from the environment. `config/validate-schema!` checks it against the app's malli schema, built from the sections in `alida.core.config.schema`. Error messages redact secret-looking keys. `config/validate-verification!` checks a verification section beyond its shape: provider-specific required keys, option ranges and attestation sources.

A verification section:

```yaml
verification:
  provider: openai            # openai | azure-openai | vertex-ai
  model: gpt-5.6-terra
  api_key: ${OPENAI_API_KEY}
  prompt_policy_version: "1"  # bump when the system prompt changes meaning
  attestations:
    attestor: staging
    trusted_sources:
      - name: pre-production
        type: postgres
        jdbc_url: jdbc:postgresql://db.example/app
        user: reader
        password: ${ATTESTATION_READER_PASSWORD}
        attestors: [pre-production]
```

A trusted source needs only read access. Core opens it read-only with a pool of one connection.

## Development

```bash
bb test          # unit tests
bb lint          # clj-kondo
bb integration   # needs ALIDA_TEST_DATABASE_URL (and _USER, _PASSWORD) for a PostgreSQL server
```

The integration tests create and drop a temporary database for each test. The URL must name a database on a server where the user may create databases.

## License

MIT. See [LICENSE](LICENSE).
