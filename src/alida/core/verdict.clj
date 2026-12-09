(ns alida.core.verdict
  (:require [clojure.data.json :as json]
            [clojure.string :as str]))

(def default-scale
  "A verdict scale lists its verdicts from least to most strict. The first is the
   clear verdict. Outcome labels phrase a batch tally (\"2 passed\")."
  {:verdicts ["pass" "caution" "fail"]
   :outcome-labels {"pass" "passed"
                    "caution" "flagged for review"
                    "fail" "failed"}})

(defn verdicts
  [scale]
  (:verdicts (or scale default-scale)))

(defn require-scale!
  "At least two verdicts, distinct, non-blank and lowercase. Provider answers
   are lowercased before matching, and the LLM-off floor needs a verdict above
   the clear one."
  [scale]
  (let [vs (verdicts scale)]
    (when-not (and (sequential? vs)
                   (<= 2 (count vs))
                   (apply distinct? vs)
                   (every? #(and (string? %)
                                 (not (str/blank? %))
                                 (= % (str/lower-case %)))
                           vs))
      (throw (ex-info (str "Invalid verdict scale: " (pr-str vs))
                      {:type :alida.verify/invalid-scale
                       :verdicts vs})))
    (or scale default-scale)))

(defn clear-verdict
  [scale]
  (first (verdicts scale)))

(defn valid-verdicts
  [scale]
  (set (verdicts scale)))

(defn- rank
  [scale]
  (zipmap (verdicts scale) (range)))

(defn outcome-label
  [scale verdict]
  (get (:outcome-labels (or scale default-scale)) verdict verdict))

(defn strictest
  [scale & verdicts]
  (or (last (sort-by (rank scale) (remove nil? verdicts)))
      (clear-verdict scale)))

(defn require-verdict!
  [scale verdict]
  (let [verdict (some-> verdict str/lower-case)
        valid (valid-verdicts scale)]
    (when-not (contains? valid verdict)
      (throw (ex-info (str "Invalid verification verdict: " verdict)
                      {:type :alida.verify/invalid-verdict
                       :verdict verdict
                       :valid valid})))
    verdict))

(defn parse-json
  [body]
  (json/read-str body :key-fn keyword))

(defn parse-structured
  "Parse a provider's JSON verdict object. Only the verdict is validated; missing
   reasoning and finding lists default to empty."
  [scale body]
  (let [parsed (if (string? body) (parse-json body) body)
        verdict (require-verdict! scale (:verdict parsed))]
    {:verdict verdict
     :reasoning (or (:reasoning parsed) "")
     :findings (vec (or (:findings parsed) []))
     :security_findings (vec (or (:security_findings parsed) []))
     :raw_response parsed}))

(defn strictest-with-floor
  "A final-verdict policy: the strictest of the deterministic and LLM verdicts.
   Without an LLM verdict the review is incomplete, so the result is at least
   `llm-off-floor` and can never auto-pass."
  [llm-off-floor]
  (fn [scale deterministic-verdict llm-verdict]
    (strictest scale
               deterministic-verdict
               (or llm-verdict llm-off-floor))))

(defn default-final-verdict-policy
  "`strictest-with-floor` at one step above the scale's clear verdict."
  [scale]
  (strictest-with-floor (second (verdicts scale))))
