use anyhow::{Result, anyhow};
use rusqlite::{Connection, OptionalExtension, params};
use trimarun_protocol::{
    ContextUsage, EffortLevel, HarnessId, PermissionMode, Project, Thread, TokenUsage,
};
use uuid::Uuid;

use super::{Store, enum_to_snake, now_ms, parse_json_enum};

impl Store {
    pub fn recover_on_startup(&self) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        let ts = now_ms();
        conn.execute(
            "UPDATE threads SET status = 'idle', active_turn_id = NULL, interrupted = 1, updated_at = ?1
             WHERE status IN ('running', 'waiting_approval')",
            params![ts],
        )?;
        conn.execute(
            "UPDATE messages SET status = 'interrupted' WHERE status = 'streaming'",
            [],
        )?;
        conn.execute(
            "UPDATE approvals SET status = 'cancelled' WHERE status = 'pending'",
            [],
        )?;
        conn.execute(
            "UPDATE pending_inputs SET status = 'undelivered' WHERE status = 'sent'",
            [],
        )?;
        Ok(())
    }

    pub fn upsert_project(
        &self,
        name: &str,
        root_path: &str,
        is_git: bool,
        default_branch: Option<&str>,
    ) -> Result<Project> {
        let conn = self.conn.lock().unwrap();
        let ts = now_ms();
        let existing_id: Option<String> = conn
            .query_row(
                "SELECT id FROM projects WHERE root_path = ?1",
                params![root_path],
                |r| r.get(0),
            )
            .optional()?;
        let id = if let Some(id) = existing_id {
            conn.execute(
                "UPDATE projects SET name = ?1, is_git = ?2, default_branch = ?3, updated_at = ?4 WHERE id = ?5",
                params![name, is_git as i64, default_branch, ts, id],
            )?;
            id
        } else {
            let id = Uuid::new_v4().to_string();
            conn.execute(
                "INSERT INTO projects (id, name, root_path, is_git, default_branch, created_at, updated_at)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)",
                params![id, name, root_path, is_git as i64, default_branch, ts, ts],
            )?;
            id
        };
        get_project_locked(&conn, &id)?.ok_or_else(|| anyhow!("project disappeared after upsert"))
    }

    pub fn list_projects(&self) -> Result<Vec<Project>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, name, root_path, is_git, default_branch, created_at, updated_at
             FROM projects ORDER BY updated_at DESC",
        )?;
        let rows = stmt.query_map([], map_project)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn get_project(&self, id: &str) -> Result<Option<Project>> {
        let conn = self.conn.lock().unwrap();
        get_project_locked(&conn, id)
    }

    #[allow(clippy::too_many_arguments)]
    pub fn create_thread(
        &self,
        project_id: &str,
        title: &str,
        cwd: &str,
        worktree_path: Option<&str>,
        branch: Option<&str>,
        harness: HarnessId,
        model: &str,
        effort: Option<EffortLevel>,
        mode: PermissionMode,
    ) -> Result<Thread> {
        let conn = self.conn.lock().unwrap();
        let id = Uuid::new_v4().to_string();
        let ts = now_ms();
        let usage = serde_json::to_string(&TokenUsage::default())?;
        conn.execute(
            "INSERT INTO threads (id, project_id, title, cwd, worktree_path, branch, harness, model, effort, mode, status, active_turn_id, interrupted, usage_json, context_json, created_at, updated_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, 'idle', NULL, 0, ?11, NULL, ?12, ?13)",
            params![
                id,
                project_id,
                title,
                cwd,
                worktree_path,
                branch,
                harness.as_str(),
                model,
                effort.map(|e| e.as_str()),
                mode.as_str(),
                usage,
                ts,
                ts
            ],
        )?;
        get_thread_locked(&conn, &id)?.ok_or_else(|| anyhow!("thread disappeared after insert"))
    }

    pub fn get_thread(&self, id: &str) -> Result<Option<Thread>> {
        let conn = self.conn.lock().unwrap();
        get_thread_locked(&conn, id)
    }

    pub fn list_threads(&self) -> Result<Vec<Thread>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare(
            "SELECT id, project_id, title, cwd, worktree_path, branch, harness, model, effort, mode,
                    status, active_turn_id, interrupted, usage_json, context_json, created_at, updated_at
             FROM threads ORDER BY updated_at DESC",
        )?;
        let rows = stmt.query_map([], map_thread)?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }

    pub fn save_thread(&self, thread: &Thread) -> Result<Thread> {
        let conn = self.conn.lock().unwrap();
        let mut updated = thread.clone();
        updated.updated_at = now_ms();
        let usage_json = serde_json::to_string(&updated.usage)?;
        let context_json = updated
            .context
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        conn.execute(
            "UPDATE threads
             SET title = ?1, cwd = ?2, worktree_path = ?3, branch = ?4, harness = ?5, model = ?6,
                 effort = ?7, mode = ?8, status = ?9, active_turn_id = ?10, interrupted = ?11,
                 usage_json = ?12, context_json = ?13, updated_at = ?14
             WHERE id = ?15",
            params![
                updated.title,
                updated.cwd,
                updated.worktree_path,
                updated.branch,
                updated.harness.as_str(),
                updated.model,
                updated.effort.map(|e| e.as_str()),
                updated.mode.as_str(),
                enum_to_snake(&updated.status)?,
                updated.active_turn_id,
                updated.interrupted as i64,
                usage_json,
                context_json,
                updated.updated_at,
                updated.id
            ],
        )?;
        Ok(updated)
    }

    pub fn delete_thread(&self, id: &str) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        conn.execute("DELETE FROM threads WHERE id = ?1", params![id])?;
        Ok(())
    }
}

fn get_project_locked(conn: &Connection, id: &str) -> Result<Option<Project>> {
    conn.query_row(
        "SELECT id, name, root_path, is_git, default_branch, created_at, updated_at
         FROM projects WHERE id = ?1",
        params![id],
        map_project,
    )
    .optional()
    .map_err(Into::into)
}

fn get_thread_locked(conn: &Connection, id: &str) -> Result<Option<Thread>> {
    conn.query_row(
        "SELECT id, project_id, title, cwd, worktree_path, branch, harness, model, effort, mode,
                status, active_turn_id, interrupted, usage_json, context_json, created_at, updated_at
         FROM threads WHERE id = ?1",
        params![id],
        map_thread,
    )
    .optional()
    .map_err(Into::into)
}

fn map_project(r: &rusqlite::Row<'_>) -> rusqlite::Result<Project> {
    Ok(Project {
        id: r.get(0)?,
        name: r.get(1)?,
        root_path: r.get(2)?,
        is_git: r.get::<_, i64>(3)? != 0,
        default_branch: r.get(4)?,
        created_at: r.get(5)?,
        updated_at: r.get(6)?,
    })
}

fn map_thread(r: &rusqlite::Row<'_>) -> rusqlite::Result<Thread> {
    let harness_str: String = r.get(6)?;
    let effort_str: Option<String> = r.get(8)?;
    let mode_str: String = r.get(9)?;
    let status_str: String = r.get(10)?;
    let usage_json: String = r.get(13)?;
    let context_json: Option<String> = r.get(14)?;

    Ok(Thread {
        id: r.get(0)?,
        project_id: r.get(1)?,
        title: r.get(2)?,
        cwd: r.get(3)?,
        worktree_path: r.get(4)?,
        branch: r.get(5)?,
        harness: parse_json_enum(&harness_str)?,
        model: r.get(7)?,
        effort: effort_str.as_deref().map(parse_json_enum).transpose()?,
        mode: parse_json_enum(&mode_str)?,
        status: parse_json_enum(&status_str)?,
        active_turn_id: r.get(11)?,
        interrupted: r.get::<_, i64>(12)? != 0,
        usage: serde_json::from_str(&usage_json).unwrap_or_default(),
        context: context_json
            .as_deref()
            .and_then(|s| serde_json::from_str::<ContextUsage>(s).ok()),
        created_at: r.get(15)?,
        updated_at: r.get(16)?,
    })
}
