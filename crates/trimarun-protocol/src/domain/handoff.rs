use serde::{Deserialize, Serialize};

use super::thread::HarnessId;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct HandoffPacket {
    pub id: String,
    pub thread_id: String,
    pub from_harness: Option<HarnessId>,
    pub to_harness: HarnessId,
    pub summary_markdown: String,
    pub objective: String,
    pub git_branch: Option<String>,
    pub git_status_summary: Option<String>,
    pub uncertain_actions: Vec<String>,
    pub message_count: usize,
    pub created_at: i64,
}
