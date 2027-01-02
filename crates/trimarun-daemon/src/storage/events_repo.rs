use anyhow::Result;
use rusqlite::{OptionalExtension, params};
use trimarun_protocol::{
    ApprovalKind, ApprovalRequest, ApprovalStatus, AsideEntry, AsideStatus, HarnessId, Message,
    MessageRole, MessageStatus, PendingInput, PendingKind, PendingStatus, ToolCall,
};
use uuid::Uuid;

use super::{Store, enum_to_snake, now_ms, parse_json_enum};

impl Store {
    pub fn append_message(
        &self,
        thread_id: &str,
        role: MessageRole,
        harness: Option<HarnessId>,
        content: &str,
        turn_id: Option<&str>,
        status: MessageStatus,
    ) -> Result<Message> {
        let conn = self.conn.lock().unwrap();
        let id = Uuid::new_v4().to_string();
        let ts = now_ms();
        let max_seq: i64 = conn.query_row(
            "SELECT COALESCE(MAX(seq), 0) FROM messages WHERE thread_id = ?1",
            params![thread_id],
            |r| r.get(0),
        )?;
        let seq = max_seq + 1;
        conn.execute(
            "INSERT INTO messages (id, seq, thread_id, role, harness, content, turn_id, status, created_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
            params![
                id,
                seq,
                thread_id,
                enum_to_snake(&role)?,
                harness.map(|h| h.as_str()),
                content,
                turn_id,
                enum_to_snake(&status)?,
                ts,
            ],
        )?;
        Ok(Message {
            id,
            seq,
            thread_id: thread_id.to_string(),
            role,
            harness,
            content: content.to_string(),
            turn_id: turn_id.map(str::to_string),
            status,
            created_at: ts,
        })
    }

    pub fn update_message(
        &self,
        id: &str,
        content: &str,
        status: MessageStatus,
    ) -> Result<Message> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "UPDATE messages SET content = ?1, status = ?2 WHERE id = ?3",
            params![content, enum_to_snake(&status)?, id],
        )?;
        conn.query_row(
            "SELECT id, seq, thread_id, role, harness, content, turn_id, status, created_at
             FROM messages WHERE id = ?1",
            params![id],
            map_message,
        )
        .map_err(Into::into)
    }

    pub fn list_messages(&self, thread_id: &str) -> Result<Vec<Message>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, seq, thread_id, role, harness, content, turn_id, status, created_at
             FROM messages WHERE thread_id = ?1 ORDER BY seq ASC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_message)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn latest_message_seq(&self, thread_id: &str) -> Result<i64> {
        let conn = self.conn.lock().unwrap();
        conn.query_row(
            "SELECT COALESCE(MAX(seq), 0) FROM messages WHERE thread_id = ?1",
            params![thread_id],
            |r| r.get(0),
        )
        .map_err(Into::into)
    }

    pub fn upsert_tool_call(&self, tc: &ToolCall) -> Result<ToolCall> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "INSERT INTO tool_calls (id, thread_id, turn_id, harness, name, title, status, input_summary, output_summary, started_at, finished_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11)
             ON CONFLICT(id) DO UPDATE SET
               title = excluded.title,
               status = excluded.status,
               input_summary = excluded.input_summary,
               output_summary = excluded.output_summary,
               finished_at = excluded.finished_at",
            params![
                tc.id,
                tc.thread_id,
                tc.turn_id,
                tc.harness.as_str(),
                tc.name,
                tc.title,
                enum_to_snake(&tc.status)?,
                tc.input_summary,
                tc.output_summary,
                tc.started_at,
                tc.finished_at,
            ],
        )?;
        Ok(tc.clone())
    }

    pub fn list_tool_calls(&self, thread_id: &str) -> Result<Vec<ToolCall>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, thread_id, turn_id, harness, name, title, status, input_summary, output_summary, started_at, finished_at
             FROM tool_calls WHERE thread_id = ?1 ORDER BY started_at ASC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_tool_call)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn create_approval(&self, req: &ApprovalRequest) -> Result<ApprovalRequest> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "INSERT INTO approvals (id, thread_id, turn_id, harness, kind, title, detail, cwd, status, created_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)",
            params![
                req.id,
                req.thread_id,
                req.turn_id,
                req.harness.as_str(),
                enum_to_snake(&req.kind)?,
                req.title,
                req.detail,
                req.cwd,
                enum_to_snake(&req.status)?,
                req.created_at,
            ],
        )?;
        Ok(req.clone())
    }

    pub fn update_approval_status(
        &self,
        id: &str,
        status: ApprovalStatus,
    ) -> Result<Option<ApprovalRequest>> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "UPDATE approvals SET status = ?1 WHERE id = ?2",
            params![enum_to_snake(&status)?, id],
        )?;
        conn.query_row(
            "SELECT id, thread_id, turn_id, harness, kind, title, detail, cwd, status, created_at
             FROM approvals WHERE id = ?1",
            params![id],
            map_approval,
        )
        .optional()
        .map_err(Into::into)
    }

    pub fn list_approvals(&self, thread_id: &str) -> Result<Vec<ApprovalRequest>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, thread_id, turn_id, harness, kind, title, detail, cwd, status, created_at
             FROM approvals WHERE thread_id = ?1 ORDER BY created_at ASC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_approval)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn create_pending_input(
        &self,
        id: &str,
        thread_id: &str,
        kind: PendingKind,
        text: &str,
        status: PendingStatus,
    ) -> Result<PendingInput> {
        let conn = self.conn.lock().unwrap();
        let ts = now_ms();
        conn.execute(
            "INSERT INTO pending_inputs (id, thread_id, kind, text, status, created_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
            params![
                id,
                thread_id,
                enum_to_snake(&kind)?,
                text,
                enum_to_snake(&status)?,
                ts,
            ],
        )?;
        Ok(PendingInput {
            id: id.to_string(),
            thread_id: thread_id.to_string(),
            kind,
            text: text.to_string(),
            status,
            created_at: ts,
        })
    }

    pub fn update_pending_status(&self, id: &str, status: PendingStatus) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "UPDATE pending_inputs SET status = ?1 WHERE id = ?2",
            params![enum_to_snake(&status)?, id],
        )?;
        Ok(())
    }

    pub fn delete_pending_input(&self, id: &str) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        conn.execute("DELETE FROM pending_inputs WHERE id = ?1", params![id])?;
        Ok(())
    }

    pub fn list_pending_inputs(&self, thread_id: &str) -> Result<Vec<PendingInput>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, thread_id, kind, text, status, created_at
             FROM pending_inputs
             WHERE thread_id = ?1 AND status IN ('queued', 'sent', 'undelivered')
             ORDER BY created_at ASC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_pending)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn upsert_aside(&self, aside: &AsideEntry) -> Result<AsideEntry> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "INSERT INTO asides (id, thread_id, harness, model, question, answer, status, error, created_at, finished_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)
             ON CONFLICT(id) DO UPDATE SET
               answer = excluded.answer,
               status = excluded.status,
               error = excluded.error,
               finished_at = excluded.finished_at",
            params![
                aside.id,
                aside.thread_id,
                aside.harness.as_str(),
                aside.model,
                aside.question,
                aside.answer,
                enum_to_snake(&aside.status)?,
                aside.error,
                aside.created_at,
                aside.finished_at,
            ],
        )?;
        Ok(aside.clone())
    }

    pub fn list_asides(&self, thread_id: &str) -> Result<Vec<AsideEntry>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, thread_id, harness, model, question, answer, status, error, created_at, finished_at
             FROM asides WHERE thread_id = ?1 ORDER BY created_at ASC",
        )?;
        let rows = stmt.query_map(params![thread_id], map_aside)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn save_turn_diff(
        &self,
        thread_id: &str,
        turn_id: &str,
        patch: &str,
        files: &[String],
    ) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        let files_json = serde_json::to_string(files)?;
        conn.execute(
            "INSERT INTO turn_diffs (thread_id, turn_id, patch, files_json, updated_at)
             VALUES (?1, ?2, ?3, ?4, ?5)
             ON CONFLICT(thread_id) DO UPDATE SET
               turn_id = excluded.turn_id,
               patch = excluded.patch,
               files_json = excluded.files_json,
               updated_at = excluded.updated_at",
            params![thread_id, turn_id, patch, files_json, now_ms()],
        )?;
        Ok(())
    }

    pub fn get_turn_diff(&self, thread_id: &str) -> Result<Option<(String, Vec<String>)>> {
        let conn = self.conn.lock().unwrap();
        conn.query_row(
            "SELECT patch, files_json FROM turn_diffs WHERE thread_id = ?1",
            params![thread_id],
            |r| {
                let patch: String = r.get(0)?;
                let files_json: String = r.get(1)?;
                let files: Vec<String> = serde_json::from_str(&files_json).unwrap_or_default();
                Ok((patch, files))
            },
        )
        .optional()
        .map_err(Into::into)
    }
}

fn map_message(r: &rusqlite::Row<'_>) -> rusqlite::Result<Message> {
    let role_str: String = r.get(3)?;
    let harness_str: Option<String> = r.get(4)?;
    let status_str: String = r.get(7)?;
    Ok(Message {
        id: r.get(0)?,
        seq: r.get(1)?,
        thread_id: r.get(2)?,
        role: parse_json_enum(&role_str)?,
        harness: harness_str.as_deref().map(parse_json_enum).transpose()?,
        content: r.get(5)?,
        turn_id: r.get(6)?,
        status: parse_json_enum(&status_str)?,
        created_at: r.get(8)?,
    })
}

fn map_tool_call(r: &rusqlite::Row<'_>) -> rusqlite::Result<ToolCall> {
    let harness_str: String = r.get(3)?;
    let status_str: String = r.get(6)?;
    Ok(ToolCall {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        turn_id: r.get(2)?,
        harness: parse_json_enum(&harness_str)?,
        name: r.get(4)?,
        title: r.get(5)?,
        status: parse_json_enum(&status_str)?,
        input_summary: r.get(7)?,
        output_summary: r.get(8)?,
        started_at: r.get(9)?,
        finished_at: r.get(10)?,
    })
}

fn map_approval(r: &rusqlite::Row<'_>) -> rusqlite::Result<ApprovalRequest> {
    let harness_str: String = r.get(3)?;
    let kind_str: String = r.get(4)?;
    let status_str: String = r.get(8)?;
    Ok(ApprovalRequest {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        turn_id: r.get(2)?,
        harness: parse_json_enum(&harness_str)?,
        kind: parse_json_enum::<ApprovalKind>(&kind_str)?,
        title: r.get(5)?,
        detail: r.get(6)?,
        cwd: r.get(7)?,
        status: parse_json_enum(&status_str)?,
        created_at: r.get(9)?,
    })
}

fn map_pending(r: &rusqlite::Row<'_>) -> rusqlite::Result<PendingInput> {
    let kind_str: String = r.get(2)?;
    let status_str: String = r.get(4)?;
    Ok(PendingInput {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        kind: parse_json_enum(&kind_str)?,
        text: r.get(3)?,
        status: parse_json_enum(&status_str)?,
        created_at: r.get(5)?,
    })
}

fn map_aside(r: &rusqlite::Row<'_>) -> rusqlite::Result<AsideEntry> {
    let harness_str: String = r.get(2)?;
    let status_str: String = r.get(6)?;
    Ok(AsideEntry {
        id: r.get(0)?,
        thread_id: r.get(1)?,
        harness: parse_json_enum(&harness_str)?,
        model: r.get(3)?,
        question: r.get(4)?,
        answer: r.get(5)?,
        status: parse_json_enum::<AsideStatus>(&status_str)?,
        error: r.get(7)?,
        created_at: r.get(8)?,
        finished_at: r.get(9)?,
    })
}
