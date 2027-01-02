use std::collections::HashMap;

use anyhow::Result;
use rusqlite::params;

use super::{Store, now_ms};

impl Store {
    pub fn set_plugin_enabled(&self, name: &str, enabled: bool) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        conn.execute(
            "INSERT INTO plugin_states (name, enabled, updated_at)
             VALUES (?1, ?2, ?3)
             ON CONFLICT(name) DO UPDATE SET enabled = excluded.enabled, updated_at = excluded.updated_at",
            params![name, enabled as i64, now_ms()],
        )?;
        Ok(())
    }

    pub fn load_plugin_states(&self) -> Result<HashMap<String, bool>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt = conn.prepare("SELECT name, enabled FROM plugin_states")?;
        let rows = stmt.query_map([], |r| {
            let name: String = r.get(0)?;
            let enabled: i64 = r.get(1)?;
            Ok((name, enabled != 0))
        })?;
        let mut out = HashMap::new();
        for row in rows {
            let (k, v) = row?;
            out.insert(k, v);
        }
        Ok(out)
    }
}
