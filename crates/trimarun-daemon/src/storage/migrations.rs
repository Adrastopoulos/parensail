use anyhow::Result;
use rusqlite::Connection;

pub fn apply(conn: &Connection) -> Result<()> {
    conn.execute_batch(
        "
        PRAGMA journal_mode = WAL;
        PRAGMA foreign_keys = ON;
        PRAGMA busy_timeout = 5000;

        CREATE TABLE IF NOT EXISTS projects (
            id TEXT PRIMARY KEY,
            name TEXT NOT NULL,
            root_path TEXT NOT NULL UNIQUE,
            is_git INTEGER NOT NULL DEFAULT 0,
            default_branch TEXT,
            created_at INTEGER NOT NULL,
            updated_at INTEGER NOT NULL
        );

        CREATE TABLE IF NOT EXISTS threads (
            id TEXT PRIMARY KEY,
            project_id TEXT NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
            title TEXT NOT NULL,
            cwd TEXT NOT NULL,
            worktree_path TEXT,
            branch TEXT,
            harness TEXT NOT NULL,
            model TEXT NOT NULL,
            effort TEXT,
            mode TEXT NOT NULL,
            status TEXT NOT NULL DEFAULT 'idle',
            active_turn_id TEXT,
            interrupted INTEGER NOT NULL DEFAULT 0,
            usage_json TEXT NOT NULL DEFAULT '{\"input\":0,\"output\":0,\"cache_read\":0,\"cache_write\":0}',
            context_json TEXT,
            created_at INTEGER NOT NULL,
            updated_at INTEGER NOT NULL
        );

        CREATE TABLE IF NOT EXISTS native_sessions (
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            harness TEXT NOT NULL,
            scope_key TEXT NOT NULL,
            native_session_id TEXT NOT NULL,
            through_seq INTEGER NOT NULL DEFAULT 0,
            model TEXT NOT NULL,
            effort TEXT,
            updated_at INTEGER NOT NULL,
            PRIMARY KEY (thread_id, harness)
        );

        CREATE TABLE IF NOT EXISTS messages (
            id TEXT PRIMARY KEY,
            seq INTEGER NOT NULL,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            role TEXT NOT NULL,
            harness TEXT,
            content TEXT NOT NULL,
            turn_id TEXT,
            status TEXT NOT NULL DEFAULT 'complete',
            created_at INTEGER NOT NULL
        );
        CREATE UNIQUE INDEX IF NOT EXISTS idx_messages_thread_seq ON messages(thread_id, seq);

        CREATE TABLE IF NOT EXISTS tool_calls (
            id TEXT PRIMARY KEY,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            turn_id TEXT NOT NULL,
            harness TEXT NOT NULL,
            name TEXT NOT NULL,
            title TEXT NOT NULL,
            status TEXT NOT NULL,
            input_summary TEXT NOT NULL DEFAULT '',
            output_summary TEXT NOT NULL DEFAULT '',
            started_at INTEGER NOT NULL,
            finished_at INTEGER
        );
        CREATE INDEX IF NOT EXISTS idx_tool_calls_thread ON tool_calls(thread_id, started_at);

        CREATE TABLE IF NOT EXISTS approvals (
            id TEXT PRIMARY KEY,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            turn_id TEXT NOT NULL,
            harness TEXT NOT NULL,
            kind TEXT NOT NULL,
            title TEXT NOT NULL,
            detail TEXT NOT NULL,
            cwd TEXT,
            status TEXT NOT NULL,
            created_at INTEGER NOT NULL
        );
        CREATE INDEX IF NOT EXISTS idx_approvals_thread ON approvals(thread_id, created_at);

        CREATE TABLE IF NOT EXISTS pending_inputs (
            id TEXT PRIMARY KEY,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            kind TEXT NOT NULL,
            text TEXT NOT NULL,
            status TEXT NOT NULL,
            created_at INTEGER NOT NULL
        );
        CREATE INDEX IF NOT EXISTS idx_pending_thread ON pending_inputs(thread_id, created_at);

        CREATE TABLE IF NOT EXISTS asides (
            id TEXT PRIMARY KEY,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            harness TEXT NOT NULL,
            model TEXT NOT NULL,
            question TEXT NOT NULL,
            answer TEXT NOT NULL DEFAULT '',
            status TEXT NOT NULL,
            error TEXT,
            created_at INTEGER NOT NULL,
            finished_at INTEGER
        );
        CREATE INDEX IF NOT EXISTS idx_asides_thread ON asides(thread_id, created_at);

        CREATE TABLE IF NOT EXISTS handoffs (
            id TEXT PRIMARY KEY,
            thread_id TEXT NOT NULL REFERENCES threads(id) ON DELETE CASCADE,
            from_harness TEXT,
            to_harness TEXT NOT NULL,
            summary_markdown TEXT NOT NULL,
            objective TEXT NOT NULL,
            git_branch TEXT,
            git_status_summary TEXT,
            uncertain_actions_json TEXT NOT NULL DEFAULT '[]',
            message_count INTEGER NOT NULL DEFAULT 0,
            created_at INTEGER NOT NULL
        );
        CREATE INDEX IF NOT EXISTS idx_handoffs_thread ON handoffs(thread_id, created_at);

        CREATE TABLE IF NOT EXISTS turn_diffs (
            thread_id TEXT PRIMARY KEY REFERENCES threads(id) ON DELETE CASCADE,
            turn_id TEXT NOT NULL,
            patch TEXT NOT NULL,
            files_json TEXT NOT NULL DEFAULT '[]',
            updated_at INTEGER NOT NULL
        );

        CREATE TABLE IF NOT EXISTS symbolic_facts (
            relation TEXT NOT NULL,
            args_json TEXT NOT NULL,
            created_at INTEGER NOT NULL,
            PRIMARY KEY (relation, args_json)
        );

        CREATE TABLE IF NOT EXISTS plugin_states (
            name TEXT PRIMARY KEY,
            enabled INTEGER NOT NULL DEFAULT 1,
            updated_at INTEGER NOT NULL
        );
        ",
    )?;
    Ok(())
}
