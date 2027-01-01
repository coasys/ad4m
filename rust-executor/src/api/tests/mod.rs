//! API test utilities and shared test infrastructure.

#[cfg(test)]
pub mod agent_did_document_tests;
#[cfg(test)]
pub mod ai_task_access_tests;
#[cfg(test)]
pub mod anonymous_access_tests;
#[cfg(test)]
pub mod closed_signup_tests;
#[cfg(test)]
pub mod connection_tests;
#[cfg(test)]
pub mod data_export_scope_tests;
#[cfg(test)]
pub mod error_tests;
#[cfg(test)]
pub mod executor_operation_tests;
#[cfg(test)]
pub mod flow_ws_tests;
#[cfg(test)]
pub mod handler_table_tests;
#[cfg(test)]
pub mod held_tenant_tests;
#[cfg(test)]
pub mod interaction_command_ws_tests;
#[cfg(test)]
pub mod link_status_ws_tests;
#[cfg(test)]
pub mod live_query_tests;
#[cfg(test)]
pub mod local_links_isolation_tests;
#[cfg(test)]
pub mod method_matrix_mcp_tests;
#[cfg(test)]
pub mod method_matrix_tests;
#[cfg(test)]
pub(crate) mod multi_user;
#[cfg(test)]
pub mod neighbourhood_access_tests;
#[cfg(test)]
pub mod notification_ws_tests;
#[cfg(test)]
pub mod perspective_instances_ws_tests;
#[cfg(test)]
pub mod protocol_tests;
#[cfg(test)]
pub mod query_stop_tests;
#[cfg(test)]
pub mod run_interpretation_local_class_tests;
pub mod run_interpretation_mint_scopes_tests;
#[cfg(test)]
pub mod runtime_access_tests;
#[cfg(test)]
pub mod runtime_ws_tests;
#[cfg(test)]
pub mod secret_leak_tests;
#[cfg(test)]
pub mod shared_perspective_owner_tests;
#[cfg(test)]
pub mod start_server_tests;
#[cfg(test)]
pub mod support;
#[cfg(test)]
pub mod transcription_feed_tests;
#[cfg(test)]
pub mod types_tests;
