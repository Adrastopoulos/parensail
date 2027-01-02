use serde::{Deserialize, Serialize};

use crate::domain::{
    ApprovalRequest, AsideEntry, FileOverlapAlert, HandoffPacket, Message, PendingInput,
    PluginInfo, QuotaHealth, SymbolicSnapshot, Thread, ToolCall,
};

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum DaemonEvent {
    ThreadUpdated {
        thread: Thread,
    },
    ThreadDeleted {
        thread_id: String,
    },
    MessageCreated {
        message: Message,
    },
    MessageDelta {
        thread_id: String,
        message_id: String,
        delta: String,
    },
    MessageUpdated {
        message: Message,
    },
    ToolUpdated {
        tool_call: ToolCall,
    },
    ApprovalCreated {
        approval: ApprovalRequest,
    },
    ApprovalResolved {
        approval: ApprovalRequest,
    },
    PendingUpdated {
        thread_id: String,
        pending_inputs: Vec<PendingInput>,
    },
    AsideUpdated {
        aside: AsideEntry,
    },
    HandoffCreated {
        handoff: HandoffPacket,
    },
    StatusText {
        thread_id: String,
        text: String,
    },
    TerminalData {
        terminal_id: String,
        data: String,
    },
    TerminalExit {
        terminal_id: String,
        exit_code: Option<i32>,
    },
    QuotaUpdated {
        quota: QuotaHealth,
    },
    SymbolicUpdated {
        snapshot: SymbolicSnapshot,
    },
    FileOverlapDetected {
        overlaps: Vec<FileOverlapAlert>,
    },
    PluginUpdated {
        plugins: Vec<PluginInfo>,
    },
}
