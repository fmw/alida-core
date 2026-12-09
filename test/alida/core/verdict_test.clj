(ns alida.core.verdict-test
  (:require [alida.core.verdict :as verdict]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]))

(def urgency-scale
  {:verdicts ["none" "low" "high" "critical"]
   :outcome-labels {"none" "need no action"}})

(deftest strictest-follows-the-scale-order
  (is (= "fail" (verdict/strictest nil "pass" "fail" "caution")))
  (is (= "pass" (verdict/strictest nil)))
  (is (= "pass" (verdict/strictest nil nil)))
  (is (= "critical" (verdict/strictest urgency-scale "low" "critical" "high")))
  (is (= "none" (verdict/strictest urgency-scale))))

(deftest require-verdict-normalizes-case-and-rejects-unknown-verdicts
  (is (= "fail" (verdict/require-verdict! nil "FAIL")))
  (is (= "high" (verdict/require-verdict! urgency-scale "High")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Invalid verification verdict: caution"
                        (verdict/require-verdict! urgency-scale "caution"))))

(deftest parse-structured-validates-verdict
  (is (= {:verdict "caution"
          :reasoning "Suspicious content"
          :findings []
          :security_findings [{:type "prompt-injection"}]
          :raw_response {:verdict "caution"
                         :reasoning "Suspicious content"
                         :security_findings [{:type "prompt-injection"}]}}
         (verdict/parse-structured
          nil
          (json/write-str {:verdict "caution"
                           :reasoning "Suspicious content"
                           :security_findings [{:type "prompt-injection"}]}))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Invalid verification verdict"
                        (verdict/parse-structured nil (json/write-str {:verdict "maybe"}))))
  (is (= "critical"
         (:verdict (verdict/parse-structured urgency-scale {:verdict "critical"})))))

(deftest default-final-verdict-policy-is-the-strictest-with-an-llm-off-floor
  (let [rule (verdict/default-final-verdict-policy verdict/default-scale)]
    (testing "with an LLM verdict, the strictest of both"
      (is (= "pass" (rule verdict/default-scale "pass" "pass")))
      (is (= "caution" (rule verdict/default-scale "pass" "caution")))
      (is (= "fail" (rule verdict/default-scale "fail" "pass"))))
    (testing "without one, at least caution"
      (is (= "caution" (rule verdict/default-scale "pass" nil)))
      (is (= "fail" (rule verdict/default-scale "fail" nil)))))
  (let [rule (verdict/default-final-verdict-policy urgency-scale)]
    (is (= "low" (rule urgency-scale "none" nil)))
    (is (= "high" (rule urgency-scale "none" "high")))))

(deftest scales-need-two-distinct-lowercase-verdicts
  (is (= verdict/default-scale (verdict/require-scale! nil)))
  (is (= urgency-scale (verdict/require-scale! urgency-scale)))
  (doseq [verdicts [["pass"] [] ["Pass" "Fail"] ["pass" "pass"] ["pass" " "] ["pass" :fail]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Invalid verdict scale"
                          (verdict/require-scale! {:verdicts verdicts}))
        (pr-str verdicts))))
