//! Fixtures shared by the API tests.

use std::sync::Arc;

use crate::types::RequestContext;

pub(crate) fn admin_ctx() -> Arc<RequestContext> {
    Arc::new(RequestContext::operator_for_test())
}

/// `admin_ctx()` on the WS RPC connection `connection_id`.
pub(crate) fn admin_conn_ctx(connection_id: &str) -> Arc<RequestContext> {
    Arc::new(RequestContext::operator_for_test().on_connection(connection_id))
}

/// Unregisters the fixture perspective when the test ends (also on panic).
pub(crate) struct Registered(pub String);
impl Drop for Registered {
    fn drop(&mut self) {
        crate::perspectives::unregister_perspective(&self.0);
    }
}

/// A perspective with `classes` registered in the global registry, so the
/// handlers find it by uuid. Registered as the executor holds a perspective,
/// reading the shared links alone: a handler takes the caller's view itself.
pub(crate) async fn registered_perspective(classes: &[(&str, &str)]) -> Registered {
    let (perspective, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(classes).await;
    let uuid = perspective.persisted.load().uuid.clone();
    crate::perspectives::register_perspective(uuid.clone(), perspective.viewed_as(None));
    Registered(uuid)
}
