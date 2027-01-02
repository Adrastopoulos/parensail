use anyhow::Result;
use rusqlite::params;
use trimarun_protocol::FactTuple;

use super::{Store, now_ms};

impl Store {
    pub fn persist_fact(&self, relation: &str, args: &[String]) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        let args_json = serde_json::to_string(args)?;
        conn.execute(
            "INSERT OR IGNORE INTO symbolic_facts (relation, args_json, created_at)
             VALUES (?1, ?2, ?3)",
            params![relation, args_json, now_ms()],
        )?;
        Ok(())
    }

    pub fn delete_fact(&self, relation: &str, args: &[String]) -> Result<()> {
        let conn = self.conn.lock().unwrap();
        let args_json = serde_json::to_string(args)?;
        conn.execute(
            "DELETE FROM symbolic_facts WHERE relation = ?1 AND args_json = ?2",
            params![relation, args_json],
        )?;
        Ok(())
    }

    pub fn load_facts(&self) -> Result<Vec<FactTuple>> {
        let conn = self.conn.lock().unwrap();
        let mut stmt =
            conn.prepare("SELECT relation, args_json FROM symbolic_facts ORDER BY created_at ASC")?;
        let rows = stmt.query_map([], |r| {
            let relation: String = r.get(0)?;
            let args_json: String = r.get(1)?;
            let args: Vec<String> = serde_json::from_str(&args_json).unwrap_or_default();
            Ok(FactTuple { relation, args })
        })?;
        rows.collect::<rusqlite::Result<Vec<_>>>()
            .map_err(Into::into)
    }
}
