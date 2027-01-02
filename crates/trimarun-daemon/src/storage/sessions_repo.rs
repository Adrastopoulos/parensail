use anyhow::Result;
use rusqlite::{OptionalExtension, params};
use trimarun_protocol::{HandoffPacket, HarnessId, NativeSession};

use super::{Store, now_ms, parse_json_enum};

impl Store {
    pub fn upsert_native_session(&self, session: &NativeSession) -> Result<NativeSession> {
        let conn = self.conn.lock().unwrap();
        let mut saved = session.clone();
        saved.updated_at = now_ms();
        conn.execute(
            "INSERT INTO native_sessions (thread_id, harness, scope_key, native_session_id, through_seq, model, effort, updated_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)
             ON CONFLICT(thread_id, harness) DO UPDATE SET
               scope_key = excluded.scope_key,
               native_session_id = excluded.native_session_id,
               through_seq = excluded.through_seq,
               model = excluded.model,
               effort = excluded.effort,
               updated_at = excluded.updated_at",
            params![
                saved.thread_id,
                saved.harness.as_str(),
                saved.scope_key,
                saved.native_session_id,
                saved.through_seq,
                saved.model,
                saved.effort.map(|e| e.as_str()),
                saved.updated_at,
            ],
        )?;
        Ok(saved)
    }

    pub fn get_native_session(
        &self,
        thread_id: &str,
        harness: HarnessId,
    ) -> Result<Option<NativeSession>> {
        let conn = self.conn.lock().unwrap();
        conn.query_row(
            "SELECT thread_id, harness, scope_key, native_session_id, through_seq, model, effort, updated_at
             FROM native_sessions WHERE thread_id = ?1 AND harness = ?2",
            params![thread_id, harness.as_str()],
            map_native_session,
        )
        .optional()
        .map_err(Into::into)
    }

    pub fn list_native_sessions(&self, thread_id: &str) -> Result<Vec<NativeSession>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT thread_id, harness, scope_key, native_session_id, through_seq, model, effort, updated_at
             FROM native_sessions WHERE thread_id = ?1 ORDER BY updated_at DESC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_native_session)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn save_handoff(&self, packet: &HandoffPacket) -> Result<HandoffPacket> {
        let conn = self.conn.lock().unwrap();
        let uncertain = serde_json::to_string(&packet.uncertain_actions)?;
        conn.execute(
            "INSERT INTO handoffs (id, thread_id, from_harness, to_harness, summary_markdown, objective, git_branch, git_status_summary, uncertain_actions_json, message_count, created_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11)",
            params![
                packet.id,
                packet.thread_id,
                packet.from_harness.map(|h| h.as_str()),
                packet.to_harness.as_str(),
                packet.summary_markdown,
                packet.objective,
                packet.git_branch,
                packet.git_status_summary,
                uncertain,
                packet.message_count as i64,
                packet.created_at,
            ],
        )?;
        Ok(packet.clone())
    }

    pub fn latest_handoff(&self, thread_id: &str) -> Result<Option<HandoffPacket>> {
        let conn = self.conn.lock().unwrap();
        conn.query_row(
            "SELECT id, thread_id, from_harness, to_harness, summary_markdown, objective, git_branch, git_status_summary, uncertain_actions_json, message_count, created_at
             FROM handoffs WHERE thread_id = ?1 ORDER BY created_at DESC LIMIT 1",
            params![thread_id],
            map_handoff,
        )
        .optional()
        .map_err(Into::into)
    }
}

fn map_native_session(r: &rusqlite::Row<'_>) -> rusqlite::Result<NativeSession> {
    let harness_str: String = r.get(1)?;
    let effort_str: Option<String> = r.get(6)?;
    Ok(NativeSession {
        thread_id: r.get(0)?,
        harness: parse_json_enum(&harness_str)?,
        scope_key: r.get(2)?,
        native_session_id: r.get(3)?,
        through_seq: r.get(4)?,
        model: r.get(5)?,
        effort: effort_str.as_deref().map(parse_json_enum).transpose()?,
        updated_at: r.get(7)?,
    })
}

fn map_handoff(r: &rusqlite::Row<'_>) -> rusqlite::Result<HandoffPacket> {
    let from_str: Option<String> = r.get(2)?;
    let to_str: String = r.get(3)?;
    let uncertain_json: String = r.get(8)?;
    Ok(HandoffPacket {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        from_harness: from_str.as_deref().map(parse_json_enum).transpose()?,
        to_harness: parse_json_enum(&to_str)?,
        summary_markdown: r.get(4)?,
        objective: r.get(5)?,
        git_branch: r.get(6)?,
        git_status_summary: r.get(7)?,
        uncertain_actions: serde_json::from_str(&uncertain_json).unwrap_or_default(),
        message_count: r.get::<_, i64>(9)?.max(0) as usize,
        created_at: r.get(10)?,
    })
}
