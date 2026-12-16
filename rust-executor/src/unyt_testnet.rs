//! The progenitor's setup of a private Unyt network.
//!
//! A fresh alliance network has no rules. Its progenitor (the agent key named in the DNA
//! property `progenitor_pubkey`) must write, in this order, through the `transactor` zome:
//!
//! 1. `init`.
//! 2. A code template and a smart agreement that compute every agent's credit limit. Without
//!    them nobody has a credit limit, and an agent without one cannot spend.
//! 3. A code template and a smart agreement that collect the transaction fee.
//! 4. `initialize_global_definition`, naming both agreements and creating the base unit
//!    (index "0") with the symbol [`crate::unyt_service::HF_UNIT_SYMBOL`] to pay in.
//!
//! The input follows `InitializeGlobalDefinition` of the public alliance DNA
//! (`unyt-app/dnas/alliance/zomes/coordinator/transactor/src/externs/progenitor_calls/global_definition.rs`).
//! The call is not repeated when a definition exists.

use crate::unyt_service::{call_zome, encode_payload, get_or_create_agent_key};
use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use holochain::prelude::{ActionHash, Timestamp};
use serde::Serialize;
use serde_json::{json, Value as JsonValue};

/// The credit limit every agent gets, in the base unit "0".
const CREDIT_LIMIT: &str = "1000000";
/// How long the global definition is in force.
const DEFINITION_DAYS: i64 = 30;
/// How far before now the definition starts, so clock skew between agents never leaves a
/// cell without a definition in force.
const DEFINITION_BACKDATE_SECS: i64 = 300;
/// The script of the credit-limit agreement: every agent gets the fixed limit.
const CREDIT_LIMIT_SCRIPT: &str = r#"
    return  #{
        "output": #{
            "credit_limit":  inputs.credit_limit.data
        }
    };
"#;
/// The script of the fee agreement: it forwards each spender's allocation to the receiver.
const FEE_SCRIPT: &str = r#"
    let total_amount = 0;
    let merged_allocations = [];

    for a in consumed_inputs.spender_allocations {
        merged_allocations.push(#{
            "receiver": inputs.receiver.data,
            "amount": a.data.amount,
            "source": a.data.source
        });
        total_amount += parse_float(a.data.amount["0"]);
    }

    return #{
    "unyt_allocation": merged_allocations,
    "computed_values": #{
        "total_amount": total_amount,
    }
    };
"#;

#[derive(Serialize)]
struct CodeTemplate {
    version: String,
    title: String,
    execution_engine: &'static str,
    execution_code: Vec<u8>,
    agreement_definition_input: JsonValue,
    runtime_input_signature: JsonValue,
    output_signature: JsonValue,
    one_time_run: bool,
    aggregate_execution: bool,
    tags: Vec<JsonValue>,
}

#[derive(Serialize)]
struct DataFetchInstruction {
    name: String,
    instruction: JsonValue,
}

#[derive(Serialize)]
struct Role {
    ct_role_id: String,
    display_name: String,
    description: String,
    qualification: &'static str,
}

#[derive(Serialize)]
struct SmartAgreement {
    title: String,
    version: String,
    code_template_id: ActionHash,
    input_rules: Vec<DataFetchInstruction>,
    roles: Vec<Role>,
    executor_rules: JsonValue,
    tags: Vec<JsonValue>,
}

fn action_hash(b64: &str) -> Result<ActionHash, AnyError> {
    ActionHash::try_from(b64.to_string()).map_err(|e| anyhow!("not an action hash {b64}: {e}"))
}

/// The hash a creating zome function answers: a base64 string (`ActionHashB64`) or raw bytes
/// (`ActionHash`, which `initialize_global_definition` answers).
fn string_hash(result: JsonValue, what: &str) -> Result<String, AnyError> {
    if let Some(hash) = crate::unyt_service::binary_json_to_holohash(&result) {
        return Ok(hash);
    }
    match result {
        JsonValue::String(hash) => Ok(hash),
        other => Err(anyhow!("{what} answered no hash: {other}")),
    }
}

fn credit_limit_template() -> Result<CodeTemplate, AnyError> {
    Ok(CodeTemplate {
        version: "0.1.0".into(),
        title: "__system_credit_limit_computation".into(),
        execution_engine: "Rhai",
        execution_code: rmp_serde::to_vec(CREDIT_LIMIT_SCRIPT)?,
        agreement_definition_input: json!({
            "type": "object",
            "properties": {"expected_roles": {
                "type": "array", "items": [], "minItems": 0, "maxItems": 0, "uniqueItems": true
            }},
            "required": ["expected_roles"],
            "additionalProperties": false
        }),
        runtime_input_signature: json!({
            "type": "object",
            "properties": {"inputs": {"type": "object", "properties": {
                "credit_limit": {"type": "object", "additionalProperties": {"type": "string"}}
            }}},
            "required": ["inputs"]
        }),
        output_signature: json!({
            "type": "object",
            "properties": {"credit_limit": {
                "type": "object", "additionalProperties": {"type": "string"}
            }},
            "required": ["credit_limit"]
        }),
        one_time_run: false,
        aggregate_execution: false,
        tags: vec![],
    })
}

fn fee_template() -> Result<CodeTemplate, AnyError> {
    Ok(CodeTemplate {
        version: "0.1.0".into(),
        title: "__system_transaction_fee_collection".into(),
        execution_engine: "Rhai",
        execution_code: rmp_serde::to_vec(FEE_SCRIPT)?,
        agreement_definition_input: json!({
            "type": "object",
            "properties": {"expected_roles": {
                "type": "array",
                "items": [{"const": {"id": "spender", "consumed_link": true}}],
                "minItems": 1, "maxItems": 1, "uniqueItems": true
            }},
            "required": ["expected_roles"],
            "additionalProperties": false
        }),
        runtime_input_signature: json!({
            "type": "object",
            "properties": {
                "consumed_inputs": {"type": "object", "properties": {"spender_allocations": {
                    "type": "array",
                    "items": {
                        "type": "object",
                        "properties": {
                            "amount": {"type": "object", "additionalProperties": {"type": "string"}},
                            "source": {"type": "string"}
                        },
                        "required": ["amount", "source"]
                    }
                }}},
                "inputs": {"type": "object", "properties": {"receiver": {"type": "string"}}}
            },
            "required": ["consumed_inputs", "inputs"]
        }),
        output_signature: json!({
            "type": "object",
            "properties": {
                "unyt_allocation": {"type": "array", "items": {
                    "type": "object",
                    "properties": {
                        "receiver": {"type": "string"},
                        "amount": {"type": "object", "additionalProperties": {"type": "string"}},
                        "source": {"type": "string"}
                    },
                    "required": ["amount", "receiver", "source"]
                }},
                "computed_values": {
                    "type": "object",
                    "properties": {"total_amount": {"type": "string"}},
                    "required": ["total_amount"]
                }
            },
            "required": ["unyt_allocation", "computed_values"]
        }),
        one_time_run: false,
        aggregate_execution: true,
        tags: vec![],
    })
}

/// The credit-limit smart agreement: a fixed limit in units "0" and "1".
fn credit_limit_agreement(template: ActionHash) -> SmartAgreement {
    SmartAgreement {
        title: "credit check".into(),
        version: "0.1.0".into(),
        code_template_id: template,
        input_rules: vec![DataFetchInstruction {
            name: "credit_limit".into(),
            instruction: json!({"Fixed": {"0": CREDIT_LIMIT}}),
        }],
        roles: vec![],
        executor_rules: json!("Any"),
        tags: vec![],
    }
}

/// The fee smart agreement, executed by the progenitor (`executor` is its agent key).
fn fee_agreement(template: ActionHash, executor: &str) -> SmartAgreement {
    SmartAgreement {
        title: "collect fee v0.1".into(),
        version: "0.1.0".into(),
        code_template_id: template,
        input_rules: vec![
            DataFetchInstruction {
                name: "spender_allocations".into(),
                instruction: json!({"ProvidedBy": "spender"}),
            },
            DataFetchInstruction {
                name: "receiver".into(),
                instruction: json!("ExecutorProvided"),
            },
        ],
        roles: vec![Role {
            ct_role_id: "spender".into(),
            display_name: "Spender".into(),
            description: "Spender".into(),
            qualification: "Any",
        }],
        executor_rules: json!({"AuthorizedExecutor": executor}),
        tags: vec![],
    }
}

async fn create<T: Serialize + std::fmt::Debug>(
    function: &str,
    input: &T,
) -> Result<String, AnyError> {
    let result = call_zome(function, Some(encode_payload(input)?)).await?;
    string_hash(result, function)
}

impl std::fmt::Debug for CodeTemplate {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "CodeTemplate({})", self.title)
    }
}
impl std::fmt::Debug for SmartAgreement {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "SmartAgreement({})", self.title)
    }
}
/// The unit the executor pays hosting in. It is the network's base unit (index "0"), which
/// `initialize_global_definition` creates together with the definition.
pub fn hf_unit() -> JsonValue {
    json!({
        "unit_type": {"MonetaryUnit": {"precision": 6, "is_external": false}},
        "unit_symbol": crate::unyt_service::HF_UNIT_SYMBOL,
        "unit_name": "HoloFuel",
        "unit_description": "HoloFuel of the private test network",
        "unit_color": "#1a5fb4",
    })
}

/// When the definition starts: a little before now.
fn definition_start() -> Timestamp {
    Timestamp::from_micros(Timestamp::now().as_micros() - DEFINITION_BACKDATE_SECS * 1_000_000)
}

/// The input of `initialize_global_definition`: the definition in force from `start` for
/// [`DEFINITION_DAYS`] days, with HF as the base unit. `proof_of_service` is the credit
/// agreement: the DNA stores a lane's proof-of-service agreement but the network has no
/// service lanes, so nothing runs it.
fn global_definition_input(
    progenitor: &str,
    credit_agreement: &str,
    fee_agreement: &str,
    start: Timestamp,
) -> JsonValue {
    let end = start.as_micros() + DEFINITION_DAYS * 24 * 60 * 60 * 1_000_000;
    json!({
        "global_definition": {
            "lane_def": {
                "effective_start_date": start.as_micros(),
                "expiration_date": end,
                "special_agents": {
                    "bridging_agent": {"pub_key": progenitor, "address_book_data": null},
                },
                "rave_agreements": {
                    "credit_limit_adjustment": null,
                    "bridging_agreement": null,
                    "proof_of_service": credit_agreement,
                },
            },
            "oracles": {"pricing_oracle": null},
            "system_rave_agreements": {
                "compute_credit_limit": credit_agreement,
                "compute_transaction_fee": {"agreement": fee_agreement, "unit_fees": []},
            },
        },
        "new_unit_definitions": [{"definition": hf_unit(), "fee": null}],
        "migration": null,
    })
}

/// Whether the global definition exists: the same test the Unyt wind-tunnel scenario uses to
/// know that the progenitor has finished.
async fn global_definition_exists() -> bool {
    match encode_payload(&()) {
        Ok(unit) => call_zome("get_latest_global_definition", Some(unit))
            .await
            .is_ok(),
        Err(_) => false,
    }
}

/// Writes the two agreements and the global definition with the HF unit. The caller is the
/// progenitor.
async fn write_global_definition() -> Result<String, AnyError> {
    let executor = get_or_create_agent_key().await?;
    let credit_template = create("create_code_template", &credit_limit_template()?).await?;
    let credit_agreement = create(
        "create_smart_agreement",
        &credit_limit_agreement(action_hash(&credit_template)?),
    )
    .await?;
    let fee_template = create("create_code_template", &fee_template()?).await?;
    let fee_agreement = create(
        "create_smart_agreement",
        &fee_agreement(action_hash(&fee_template)?, &executor),
    )
    .await?;
    let input = global_definition_input(
        &executor,
        &credit_agreement,
        &fee_agreement,
        definition_start(),
    );
    create("initialize_global_definition", &input).await
}

/// The units the network lists now (`get_global_units_details`).
pub async fn global_units() -> Result<JsonValue, AnyError> {
    call_zome("get_global_units_details", None).await
}

/// Sets up the network as its progenitor. Returns what was done:
/// `{"globalDefinition": <hash or null when it already existed>, "units": <the units now>}`.
pub async fn initialize_network() -> Result<JsonValue, AnyError> {
    crate::unyt_service::ensure_installed().await?;
    call_zome("init", Some(encode_payload(&())?)).await?;
    let definition = if global_definition_exists().await {
        JsonValue::Null
    } else {
        JsonValue::String(write_global_definition().await?)
    };
    Ok(json!({"globalDefinition": definition, "units": global_units().await?}))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_definition_makes_hf_the_base_unit_and_names_both_agreements() {
        let start = Timestamp::from_micros(1_000_000);
        let input = global_definition_input("uhCAkp", "uhCkkc", "uhCkkf", start);
        let gd = &input["global_definition"];
        assert_eq!(gd["lane_def"]["effective_start_date"], 1_000_000);
        assert_eq!(
            gd["lane_def"]["expiration_date"],
            1_000_000 + DEFINITION_DAYS * 24 * 3600 * 1_000_000
        );
        assert_eq!(
            gd["lane_def"]["special_agents"]["bridging_agent"]["pub_key"],
            "uhCAkp"
        );
        assert_eq!(
            gd["system_rave_agreements"]["compute_credit_limit"],
            "uhCkkc"
        );
        assert_eq!(
            gd["system_rave_agreements"]["compute_transaction_fee"]["agreement"],
            "uhCkkf"
        );
        let units = input["new_unit_definitions"].as_array().unwrap();
        assert_eq!(units.len(), 1);
        assert_eq!(
            units[0]["definition"]["unit_symbol"],
            crate::unyt_service::HF_UNIT_SYMBOL
        );
        assert!(units[0]["definition"]["unit_type"]["MonetaryUnit"].is_object());
    }

    #[test]
    fn a_hash_is_read_from_a_string_or_from_bytes() {
        assert_eq!(string_hash(json!("uhCkkabc"), "x").unwrap(), "uhCkkabc");
        let bytes: Vec<u8> = (0..39).collect();
        let hash = string_hash(json!({"__binary": bytes}), "x").unwrap();
        assert!(hash.starts_with('u'));
        assert!(string_hash(json!(7), "x").is_err());
    }

    #[test]
    fn the_credit_limit_covers_the_base_unit() {
        let template = ActionHash::from_raw_36(vec![0xdb; 36]);
        let agreement = credit_limit_agreement(template);
        assert_eq!(
            agreement.input_rules[0].instruction,
            json!({"Fixed": {"0": CREDIT_LIMIT}})
        );
    }
}
