use serde::{Deserialize, Serialize};

use super::thread::{EffortLevel, HarnessId};

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct NativeSession {
    pub thread_id: String,
    pub harness: HarnessId,
    pub scope_key: String,
    pub native_session_id: String,
    pub through_seq: i64,
    pub model: String,
    pub effort: Option<EffortLevel>,
    pub updated_at: i64,
}
