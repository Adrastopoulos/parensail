use std::path::Path;
use std::sync::mpsc;

use anyhow::{Result, anyhow};
use trimarun_protocol::{
    FactTuple, FileOverlapAlert, PolicyDecision, SymbolicEvalResult, SymbolicSnapshot,
    SymbolicToolSpec,
};

use crate::actor::{SymbolicActor, WorkerMsg};

/// Thread-safe handle to the embedded Steel Scheme VM, Datalog fact engine, and transactional journal.
#[derive(Clone)]
pub struct SymbolicRuntime {
    tx: mpsc::Sender<WorkerMsg>,
}

impl Default for SymbolicRuntime {
    fn default() -> Self {
        Self::new().expect("initialize symbolic runtime")
    }
}

impl SymbolicRuntime {
    pub fn new() -> Result<Self> {
        let (tx, rx) = mpsc::channel::<WorkerMsg>();
        let (ready_tx, ready_rx) = mpsc::channel::<Result<()>>();

        std::thread::Builder::new()
            .name("trimarun-symbolic".to_string())
            .spawn(move || {
                let mut actor = match SymbolicActor::new() {
                    Ok(a) => {
                        let _ = ready_tx.send(Ok(()));
                        a
                    }
                    Err(e) => {
                        let _ = ready_tx.send(Err(e));
                        return;
                    }
                };
                while let Ok(msg) = rx.recv() {
                    actor.handle(msg);
                }
            })?;

        ready_rx
            .recv()
            .map_err(|_| anyhow!("symbolic runtime thread failed to start"))??;
        Ok(Self { tx })
    }

    pub fn load_file(&self, path: &Path) -> Result<SymbolicEvalResult> {
        let source = std::fs::read_to_string(path)?;
        self.eval(source, false, None)
    }

    pub fn load_startup_scripts(&self, workspace_root: Option<&Path>) {
        if let Some(cfg_dir) = dirs::config_dir() {
            let init = cfg_dir.join("trimarun").join("init.scm");
            if init.is_file()
                && let Err(err) = self.load_file(&init)
            {
                tracing::warn!(path = %init.display(), "failed to load init.scm: {err}");
            }
        }
        if let Some(ws) = workspace_root {
            let dir = ws.join(".trimarun");
            if let Ok(entries) = std::fs::read_dir(&dir) {
                let mut scripts: Vec<_> = entries
                    .flatten()
                    .map(|e| e.path())
                    .filter(|p| p.extension().and_then(|e| e.to_str()) == Some("scm"))
                    .collect();
                scripts.sort();
                for script in scripts {
                    if let Err(err) = self.load_file(&script) {
                        tracing::warn!(path = %script.display(), "failed to load workspace script: {err}");
                    }
                }
            }
        }
    }

    pub fn eval(
        &self,
        code: String,
        stage_only: bool,
        exercise: Option<String>,
    ) -> Result<SymbolicEvalResult> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::Eval {
                code,
                stage_only,
                exercise,
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))?
    }

    pub fn commit(&self) -> Result<u64> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::Commit { reply })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))?
    }

    pub fn rollback(&self, reason: impl Into<String>) -> Result<u64> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::Rollback {
                reason: reason.into(),
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn snapshot(&self) -> Result<SymbolicSnapshot> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::Snapshot { reply })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn run_command(&self, name: &str, arg: &str) -> Result<String> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::RunCommand {
                name: name.to_string(),
                arg: arg.to_string(),
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))?
    }

    pub fn run_hook(&self, event: &str, context_json: &str) -> Result<Vec<String>> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::RunHook {
                event: event.to_string(),
                context_json: context_json.to_string(),
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))?
    }

    pub fn invoke_tool(&self, name: &str, args_json: &str) -> Result<String> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::InvokeTool {
                name: name.to_string(),
                args_json: args_json.to_string(),
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))?
    }

    pub fn assert_fact(&self, relation: impl Into<String>, args: Vec<String>) -> Result<bool> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::AssertFact {
                relation: relation.into(),
                args,
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn retract_fact(&self, relation: impl Into<String>, args: Vec<String>) -> Result<bool> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::RetractFact {
                relation: relation.into(),
                args,
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn replace_thread_files(
        &self,
        thread_id: &str,
        paths: Vec<String>,
    ) -> Result<Vec<FileOverlapAlert>> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::ReplaceThreadFiles {
                thread_id: thread_id.to_string(),
                paths,
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn query_facts(
        &self,
        relation: Option<String>,
        pattern: Vec<String>,
    ) -> Result<Vec<FactTuple>> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::QueryFacts {
                relation,
                pattern,
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn file_overlaps(&self) -> Result<Vec<FileOverlapAlert>> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::FileOverlaps { reply })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn evaluate_permission(
        &self,
        harness: &str,
        tool: &str,
        arg: &str,
    ) -> Result<PolicyDecision> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::EvaluatePermission {
                harness: harness.to_string(),
                tool: tool.to_string(),
                arg: arg.to_string(),
                reply,
            })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }

    pub fn list_tools(&self) -> Result<Vec<SymbolicToolSpec>> {
        let (reply, rx) = mpsc::channel();
        self.tx
            .send(WorkerMsg::ListTools { reply })
            .map_err(|_| anyhow!("symbolic runtime unavailable"))?;
        rx.recv().map_err(|_| anyhow!("symbolic runtime closed"))
    }
}
