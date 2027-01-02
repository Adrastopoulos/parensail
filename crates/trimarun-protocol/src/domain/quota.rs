use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum QuotaState {
    Healthy,
    Throttled,
    Exhausted,
}

impl QuotaState {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Healthy => "healthy",
            Self::Throttled => "throttled",
            Self::Exhausted => "exhausted",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct QuotaHealth {
    pub provider: String,
    pub state: QuotaState,
    pub remaining_requests: Option<u64>,
    pub remaining_tokens: Option<u64>,
    pub retry_after_secs: Option<u64>,
    pub reset_at: Option<String>,
    pub last_status: Option<u16>,
    pub detail: Option<String>,
    pub updated_at: i64,
}
