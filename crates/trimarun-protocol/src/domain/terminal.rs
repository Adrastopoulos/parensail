use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TerminalInfo {
    pub id: String,
    pub thread_id: Option<String>,
    pub cwd: String,
    pub shell: String,
    pub alive: bool,
    pub created_at: i64,
}
