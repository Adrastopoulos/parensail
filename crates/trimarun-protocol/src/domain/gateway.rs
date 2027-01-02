use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct GatewayStatus {
    pub name: String,
    pub local_base_url: String,
    pub llm_upstream: String,
    pub has_dynamic_auth: bool,
}
