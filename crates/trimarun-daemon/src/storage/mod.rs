pub mod events_repo;
pub mod facts_repo;
pub mod migrations;
pub mod plugins_repo;
pub mod sessions_repo;
pub mod threads_repo;

use std::path::Path;
use std::sync::{Arc, Mutex};

use anyhow::{Context, Result};
use chrono::Utc;
use rusqlite::Connection;
use trimarun_protocol::ThreadSnapshot;

#[derive(Clone)]
pub struct Store {
    pub(crate) conn: Arc<Mutex<Connection>>,
}

pub fn now_ms() -> i64 {
    Utc::now().timestamp_millis()
}

impl Store {
    pub fn open(path: &Path) -> Result<Self> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        let conn = Connection::open(path)
            .with_context(|| format!("failed to open SQLite DB at {}", path.display()))?;
        migrations::apply(&conn)?;
        Ok(Self {
            conn: Arc::new(Mutex::new(conn)),
        })
    }

    pub fn open_in_memory() -> Result<Self> {
        let conn = Connection::open_in_memory()?;
        migrations::apply(&conn)?;
        Ok(Self {
            conn: Arc::new(Mutex::new(conn)),
        })
    }

    pub fn thread_snapshot(&self, thread_id: &str) -> Result<Option<ThreadSnapshot>> {
        let Some(thread) = self.get_thread(thread_id)? else {
            return Ok(None);
        };
        Ok(Some(ThreadSnapshot {
            thread,
            messages: self.list_messages(thread_id)?,
            tool_calls: self.list_tool_calls(thread_id)?,
            approvals: self.list_approvals(thread_id)?,
            pending_inputs: self.list_pending_inputs(thread_id)?,
            asides: self.list_asides(thread_id)?,
            native_sessions: self.list_native_sessions(thread_id)?,
            latest_handoff: self.latest_handoff(thread_id)?,
        }))
    }
}

pub(crate) fn enum_to_snake<T: serde::Serialize>(val: &T) -> Result<String> {
    let s = serde_json::to_string(val)?;
    Ok(s.trim_matches('"').to_string())
}

pub(crate) fn parse_json_enum<T: serde::de::DeserializeOwned>(s: &str) -> rusqlite::Result<T> {
    serde_json::from_str(&format!("\"{s}\"")).map_err(|e| {
        rusqlite::Error::FromSqlConversionFailure(0, rusqlite::types::Type::Text, Box::new(e))
    })
}
