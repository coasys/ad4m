use std::sync::Arc;

use anyhow::Result;

use crate::ws_rpc::WsRpcClient;

pub struct ExpressionsClient {
    ws: Arc<WsRpcClient>,
}

impl ExpressionsClient {
    pub fn new(ws: Arc<WsRpcClient>) -> Self {
        Self { ws }
    }

    pub async fn expression_create(
        &self,
        content: String,
        language_address: String,
    ) -> Result<String> {
        self.ws
            .call(
                "expression.create",
                serde_json::json!({
                    "content": content,
                    "languageAddress": language_address,
                }),
            )
            .await
    }

    pub async fn expression(&self, url: String) -> Result<serde_json::Value> {
        self.ws
            .call("expression.get", serde_json::json!({ "url": url }))
            .await
    }

    /// The expression's raw data as its language stores it; `None` when the
    /// language has none at `url`.
    pub async fn expression_raw(&self, url: String) -> Result<Option<String>> {
        self.ws
            .call("expression.getRaw", serde_json::json!({ "url": url }))
            .await
    }

    pub async fn interactions(&self, url: String) -> Result<Vec<serde_json::Value>> {
        self.ws
            .call("expression.interactions", serde_json::json!({ "url": url }))
            .await
    }

    pub async fn interact(
        &self,
        url: String,
        interaction_call: serde_json::Value,
    ) -> Result<serde_json::Value> {
        self.ws
            .call(
                "expression.interact",
                serde_json::json!({
                    "url": url,
                    "interactionCall": interaction_call,
                }),
            )
            .await
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testkit::FakeExecutor;
    use serde_json::json;

    /// The raw read is its own method: `expression.get` takes only `url`,
    /// and the executor refuses any other field.
    #[tokio::test]
    async fn expression_raw_calls_get_raw_with_the_url_only() {
        let fake = FakeExecutor::start().await;
        let ws = Arc::new(WsRpcClient::connect(fake.url(), "").await.unwrap());
        let client = ExpressionsClient::new(ws);
        let call = tokio::spawn(async move { client.expression_raw("lang://abc".into()).await });

        let req = fake.next_request().await;
        assert_eq!(req["type"], "expression.getRaw");
        assert_eq!(req["params"], json!({ "url": "lang://abc" }));
        fake.reply(&req, json!("{\"a\":1}")).await;
        assert_eq!(call.await.unwrap().unwrap(), Some("{\"a\":1}".to_string()));
    }
}
