use std::collections::HashMap;
use std::io::{Read, Write};
use std::sync::{Arc, Mutex};

use anyhow::{Result, anyhow};
use portable_pty::{CommandBuilder, MasterPty, PtySize, native_pty_system};
use tokio::sync::broadcast;
use trimarun_protocol::{DaemonEvent, TerminalInfo};
use uuid::Uuid;

use crate::storage::now_ms;

const RING_LIMIT: usize = 128 * 1024;

struct ManagedTerminal {
    info: TerminalInfo,
    master: Box<dyn MasterPty + Send>,
    writer: Box<dyn Write + Send>,
    killer: Box<dyn portable_pty::ChildKiller + Send + Sync>,
    ring: String,
}

#[derive(Clone)]
pub struct TerminalManager {
    inner: Arc<Mutex<HashMap<String, ManagedTerminal>>>,
    events: broadcast::Sender<DaemonEvent>,
}

impl TerminalManager {
    pub fn new(events: broadcast::Sender<DaemonEvent>) -> Self {
        Self {
            inner: Arc::new(Mutex::new(HashMap::new())),
            events,
        }
    }

    pub fn create(
        &self,
        thread_id: Option<String>,
        cwd: &str,
        cols: u16,
        rows: u16,
    ) -> Result<TerminalInfo> {
        let pty_system = native_pty_system();
        let pair = pty_system.openpty(PtySize {
            rows: rows.max(5),
            cols: cols.max(20),
            pixel_width: 0,
            pixel_height: 0,
        })?;

        let shell = std::env::var("SHELL").unwrap_or_else(|_| "/bin/zsh".to_string());
        let mut cmd = CommandBuilder::new(&shell);
        cmd.arg("-l");
        cmd.cwd(cwd);
        cmd.env("TERM", "xterm-256color");
        cmd.env("COLORTERM", "truecolor");

        let mut child = pair.slave.spawn_command(cmd)?;
        let killer = child.clone_killer();
        let mut reader = pair.master.try_clone_reader()?;
        let writer = pair.master.take_writer()?;
        drop(pair.slave);

        let id = Uuid::new_v4().to_string();
        let info = TerminalInfo {
            id: id.clone(),
            thread_id,
            cwd: cwd.to_string(),
            shell,
            alive: true,
            created_at: now_ms(),
        };

        {
            let mut map = self.inner.lock().unwrap();
            map.insert(
                id.clone(),
                ManagedTerminal {
                    info: info.clone(),
                    master: pair.master,
                    writer,
                    killer,
                    ring: String::new(),
                },
            );
        }

        let inner_read = self.inner.clone();
        let events_read = self.events.clone();
        let id_read = id.clone();
        std::thread::spawn(move || {
            let mut buf = [0u8; 4096];
            loop {
                match reader.read(&mut buf) {
                    Ok(0) | Err(_) => break,
                    Ok(n) => {
                        let chunk = String::from_utf8_lossy(&buf[..n]).into_owned();
                        {
                            let mut map = inner_read.lock().unwrap();
                            if let Some(term) = map.get_mut(&id_read) {
                                term.ring.push_str(&chunk);
                                if term.ring.len() > RING_LIMIT {
                                    let drop_len = term.ring.len() - RING_LIMIT;
                                    let mut idx = drop_len;
                                    while !term.ring.is_char_boundary(idx) && idx < term.ring.len()
                                    {
                                        idx += 1;
                                    }
                                    term.ring.drain(..idx);
                                }
                            }
                        }
                        let _ = events_read.send(DaemonEvent::TerminalData {
                            terminal_id: id_read.clone(),
                            data: chunk,
                        });
                    }
                }
            }
            let exit_code = child.wait().ok().map(|s| s.exit_code() as i32);
            {
                let mut map = inner_read.lock().unwrap();
                if let Some(term) = map.get_mut(&id_read) {
                    term.info.alive = false;
                }
            }
            let _ = events_read.send(DaemonEvent::TerminalExit {
                terminal_id: id_read,
                exit_code,
            });
        });

        Ok(info)
    }

    pub fn list(&self, thread_id: Option<&str>) -> Vec<TerminalInfo> {
        let map = self.inner.lock().unwrap();
        map.values()
            .map(|t| t.info.clone())
            .filter(|info| match thread_id {
                Some(tid) => info.thread_id.as_deref() == Some(tid),
                None => true,
            })
            .collect()
    }

    pub fn scrollback(&self, terminal_id: &str) -> Result<String> {
        let map = self.inner.lock().unwrap();
        map.get(terminal_id)
            .map(|t| t.ring.clone())
            .ok_or_else(|| anyhow!("terminal not found: {terminal_id}"))
    }

    pub fn write(&self, terminal_id: &str, data: &str) -> Result<()> {
        let mut map = self.inner.lock().unwrap();
        let term = map
            .get_mut(terminal_id)
            .ok_or_else(|| anyhow!("terminal not found: {terminal_id}"))?;
        if !term.info.alive {
            return Err(anyhow!("terminal has exited"));
        }
        term.writer.write_all(data.as_bytes())?;
        term.writer.flush()?;
        Ok(())
    }

    pub fn resize(&self, terminal_id: &str, cols: u16, rows: u16) -> Result<()> {
        let map = self.inner.lock().unwrap();
        let term = map
            .get(terminal_id)
            .ok_or_else(|| anyhow!("terminal not found: {terminal_id}"))?;
        term.master.resize(PtySize {
            rows: rows.max(5),
            cols: cols.max(20),
            pixel_width: 0,
            pixel_height: 0,
        })?;
        Ok(())
    }

    pub fn kill(&self, terminal_id: &str) -> Result<()> {
        let mut map = self.inner.lock().unwrap();
        if let Some(mut term) = map.remove(terminal_id) {
            term.info.alive = false;
            let _ = term.killer.kill();
        }
        Ok(())
    }

    pub fn kill_all(&self) {
        let mut map = self.inner.lock().unwrap();
        for (_, mut term) in map.drain() {
            let _ = term.killer.kill();
        }
    }
}
