use serde::{Deserialize, Serialize};

use super::thread::HarnessId;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ApprovalKind {
    Command,
    File,
    Tool,
    Network,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ApprovalStatus {
    Pending,
    Approved,
    Declined,
    Cancelled,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ApprovalRequest {
    pub id: String,
    pub thread_id: String,
    pub turn_id: String,
    pub harness: HarnessId,
    pub kind: ApprovalKind,
    pub title: String,
    pub detail: String,
    pub cwd: Option<String>,
    pub status: ApprovalStatus,
    pub created_at: i64,
}
