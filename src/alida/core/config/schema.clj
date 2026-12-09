(ns alida.core.config.schema
  "Malli schemas for the shared config sections. Applications compose them into
   their own top-level schema, extending `Verification` with their own keys.")

(def TrustedAttestationSource
  [:map {:closed true}
   [:name :string]
   [:type [:enum "postgres"]]
   [:jdbc_url :string]
   [:user {:optional true} :string]
   [:username {:optional true} :string]
   [:password {:optional true} :string]
   [:max_pool_size {:optional true} :int]
   [:attestors [:sequential :string]]])

(def VerificationAttestations
  [:map {:closed true}
   [:enabled {:optional true} :boolean]
   [:attestor {:optional true} :string]
   [:trusted_sources {:optional true} [:sequential TrustedAttestationSource]]])

(def Verification
  [:map
   [:enabled {:optional true} :boolean]
   [:provider {:optional true} [:enum "openai" "azure-openai" "vertex-ai"]]
   [:model {:optional true} :string]
   [:deployment_name {:optional true} :string]
   [:endpoint {:optional true} :string]
   [:api_version {:optional true} :string]
   [:project {:optional true} :string]
   [:location {:optional true} :string]
   [:credentials_path {:optional true} :string]
   [:access_token {:optional true} :string]
   [:api_key {:optional true} :string]
   [:temperature {:optional true} [:maybe [:or :int :double]]]
   [:top_p {:optional true} [:or :int :double]]
   [:max_completion_tokens {:optional true} :int]
   [:reasoning_effort {:optional true}
    [:enum "none" "minimal" "low" "medium" "high" "xhigh"]]
   [:verbosity {:optional true} [:enum "low" "medium" "high"]]
   [:max_prompt_tokens {:optional true} :int]
   [:max_retries {:optional true} :int]
   [:retry_initial_ms {:optional true} :int]
   [:retry_jitter_ms {:optional true} :int]
   [:retry_max_delay_ms {:optional true} :int]
   [:inter_prompt_delay_ms {:optional true} :int]
   [:prompt_policy_version {:optional true} :string]
   [:deterministic_gate_version {:optional true} :string]
   [:attestations {:optional true} VerificationAttestations]])

(def Notifications
  [:map {:closed true}
   [:slack_webhook_url {:optional true} :string]
   [:label {:optional true} :string]])

(def Database
  [:map
   [:jdbc_url :string]
   [:user {:optional true} :string]
   [:username {:optional true} :string]
   [:password {:optional true} :string]
   [:max_pool_size {:optional true} :int]])
