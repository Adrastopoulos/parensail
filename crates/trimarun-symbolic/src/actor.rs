use std::sync::{Arc, Mutex, mpsc};

use anyhow::{Result, anyhow};
use steel::rvals::SteelVal;
use steel::steel_vm::engine::Engine;
use trimarun_protocol::{
    FactTuple, FileOverlapAlert, PolicyDecision, SymbolicEvalResult, SymbolicSnapshot,
    SymbolicToolSpec,
};

use crate::journal::{StagedTransaction, TransactionJournal};
use crate::primitives::{BridgeState, build_steel_engine, format_steel_results};

pub(crate) enum WorkerMsg {
    Eval {
        code: String,
        stage_only: bool,
        exercise: Option<String>,
        reply: mpsc::Sender<Result<SymbolicEvalResult>>,
    },
    Commit {
        reply: mpsc::Sender<Result<u64>>,
    },
    Rollback {
        reason: String,
        reply: mpsc::Sender<u64>,
    },
    Snapshot {
        reply: mpsc::Sender<SymbolicSnapshot>,
    },
    RunCommand {
        name: String,
        arg: String,
        reply: mpsc::Sender<Result<String>>,
    },
    RunHook {
        event: String,
        context_json: String,
        reply: mpsc::Sender<Result<Vec<String>>>,
    },
    InvokeTool {
        name: String,
        args_json: String,
        reply: mpsc::Sender<Result<String>>,
    },
    AssertFact {
        relation: String,
        args: Vec<String>,
        reply: mpsc::Sender<bool>,
    },
    RetractFact {
        relation: String,
        args: Vec<String>,
        reply: mpsc::Sender<bool>,
    },
    ReplaceThreadFiles {
        thread_id: String,
        paths: Vec<String>,
        reply: mpsc::Sender<Vec<FileOverlapAlert>>,
    },
    QueryFacts {
        relation: Option<String>,
        pattern: Vec<String>,
        reply: mpsc::Sender<Vec<FactTuple>>,
    },
    FileOverlaps {
        reply: mpsc::Sender<Vec<FileOverlapAlert>>,
    },
    EvaluatePermission {
        harness: String,
        tool: String,
        arg: String,
        reply: mpsc::Sender<PolicyDecision>,
    },
    ListTools {
        reply: mpsc::Sender<Vec<SymbolicToolSpec>>,
    },
}

pub(crate) struct SymbolicActor {
    journal: TransactionJournal,
    state: Arc<Mutex<BridgeState>>,
    vm: Engine,
    staged_vm: Option<(Engine, Arc<Mutex<BridgeState>>)>,
}

impl SymbolicActor {
    pub(crate) fn new() -> Result<Self> {
        let journal = TransactionJournal::new();
        let (vm, state) = rebuild_vm(&journal)?;
        Ok(Self {
            journal,
            state,
            vm,
            staged_vm: None,
        })
    }

    pub(crate) fn handle(&mut self, msg: WorkerMsg) {
        match msg {
            WorkerMsg::Eval {
                code,
                stage_only,
                exercise,
                reply,
            } => {
                let _ = reply.send(self.eval_tx(code, stage_only, exercise));
            }
            WorkerMsg::Commit { reply } => {
                let _ = reply.send(self.commit_tx());
            }
            WorkerMsg::Rollback { reason, reply } => {
                let _ = reply.send(self.rollback_tx(reason));
            }
            WorkerMsg::Snapshot { reply } => {
                let _ = reply.send(self.build_snapshot());
            }
            WorkerMsg::RunCommand { name, arg, reply } => {
                let _ = reply.send(self.invoke_cmd(&name, &arg));
            }
            WorkerMsg::RunHook {
                event,
                context_json,
                reply,
            } => {
                let _ = reply.send(self.invoke_hooks(&event, &context_json));
            }
            WorkerMsg::InvokeTool {
                name,
                args_json,
                reply,
            } => {
                let _ = reply.send(self.invoke_tool(&name, &args_json));
            }
            WorkerMsg::AssertFact {
                relation,
                args,
                reply,
            } => {
                let inserted = self
                    .state
                    .lock()
                    .unwrap()
                    .datalog
                    .assert_fact(relation.clone(), args.clone());
                self.journal
                    .current_mut()
                    .datalog
                    .assert_fact(relation, args);
                let _ = reply.send(inserted);
            }
            WorkerMsg::RetractFact {
                relation,
                args,
                reply,
            } => {
                let removed = self
                    .state
                    .lock()
                    .unwrap()
                    .datalog
                    .retract_fact(&relation, &args);
                self.journal
                    .current_mut()
                    .datalog
                    .retract_fact(&relation, &args);
                let _ = reply.send(removed);
            }
            WorkerMsg::ReplaceThreadFiles {
                thread_id,
                paths,
                reply,
            } => {
                let rows: Vec<Vec<String>> = paths
                    .into_iter()
                    .map(|p| vec![thread_id.clone(), p])
                    .collect();
                let overlaps = {
                    let mut guard = self.state.lock().unwrap();
                    guard
                        .datalog
                        .replace_relation_prefix("thread-file", &thread_id, rows.clone());
                    guard.datalog.file_overlaps()
                };
                self.journal.current_mut().datalog.replace_relation_prefix(
                    "thread-file",
                    &thread_id,
                    rows,
                );
                let _ = reply.send(overlaps);
            }
            WorkerMsg::QueryFacts {
                relation,
                pattern,
                reply,
            } => {
                let facts = self
                    .state
                    .lock()
                    .unwrap()
                    .datalog
                    .query(relation.as_deref(), &pattern);
                let _ = reply.send(facts);
            }
            WorkerMsg::FileOverlaps { reply } => {
                let _ = reply.send(self.state.lock().unwrap().datalog.file_overlaps());
            }
            WorkerMsg::EvaluatePermission {
                harness,
                tool,
                arg,
                reply,
            } => {
                let decision = self
                    .state
                    .lock()
                    .unwrap()
                    .datalog
                    .evaluate_permission(&harness, &tool, &arg);
                let _ = reply.send(decision);
            }
            WorkerMsg::ListTools { reply } => {
                let _ = reply.send(self.state.lock().unwrap().registry.tools_list());
            }
        }
    }

    fn eval_tx(
        &mut self,
        code: String,
        stage_only: bool,
        exercise: Option<String>,
    ) -> Result<SymbolicEvalResult> {
        let (mut cand_vm, cand_state) = rebuild_vm(&self.journal)?;
        let vals = match cand_vm.run(code.clone()) {
            Ok(v) => v,
            Err(err) => {
                self.journal
                    .discard_staged(Some(format!("stage fault: {err}")));
                return Err(anyhow!("Scheme evaluation fault (rolled back): {err}"));
            }
        };

        if let Some(ex) = exercise
            && !ex.trim().is_empty()
            && let Err(err) = cand_vm.run(ex)
        {
            self.journal
                .discard_staged(Some(format!("exercise assertion failed: {err}")));
            return Err(anyhow!("Symbolic exercise failed (rolled back): {err}"));
        }

        let value = format_steel_results(&vals);
        let (stdout, reg_snap, dl_snap) = {
            let mut g = cand_state.lock().unwrap();
            let out = g.stdout.join("\n");
            g.stdout.clear();
            (out, g.registry.clone(), g.datalog.clone())
        };

        self.journal.set_staged(StagedTransaction {
            source: code,
            registry: reg_snap,
            datalog: dl_snap,
            last_value: value.clone(),
        });
        self.staged_vm = Some((cand_vm, cand_state));

        if stage_only {
            return Ok(SymbolicEvalResult {
                generation: self.journal.generation(),
                staged: true,
                value,
                stdout,
                rolled_back: false,
            });
        }

        let generation = self.commit_tx()?;
        Ok(SymbolicEvalResult {
            generation,
            staged: false,
            value,
            stdout,
            rolled_back: false,
        })
    }

    fn commit_tx(&mut self) -> Result<u64> {
        let Some((cand_vm, cand_state)) = self.staged_vm.take() else {
            return Err(anyhow!("no staged symbolic transaction to commit"));
        };
        let next_gen = self
            .journal
            .commit_staged()
            .ok_or_else(|| anyhow!("no staged transaction"))?;
        self.vm = cand_vm;
        self.state = cand_state;
        Ok(next_gen)
    }

    fn rollback_tx(&mut self, reason: String) -> u64 {
        self.staged_vm = None;
        let generation = self.journal.rollback(reason);
        if let Ok((vm, state)) = rebuild_vm(&self.journal) {
            self.vm = vm;
            self.state = state;
        }
        generation
    }

    fn invoke_cmd(&mut self, name: &str, arg: &str) -> Result<String> {
        let res = self.vm.call_function_by_name_with_args(
            "__trimarun_invoke_command",
            vec![
                SteelVal::StringV(name.to_string().into()),
                SteelVal::StringV(arg.to_string().into()),
            ],
        );
        match res {
            Ok(v) => Ok(format_steel_results(&[v])),
            Err(err) => Err(anyhow!("command `{name}` failed: {err}")),
        }
    }

    fn invoke_hooks(&mut self, event: &str, context_json: &str) -> Result<Vec<String>> {
        let hooks = self.state.lock().unwrap().registry.hooks_for_event(event);
        let mut results = Vec::new();
        for hook in hooks {
            let key = format!("{}::{}", hook.event, hook.name);
            let call = self.vm.call_function_by_name_with_args(
                "__trimarun_invoke_hook",
                vec![
                    SteelVal::StringV(key.into()),
                    SteelVal::StringV(context_json.to_string().into()),
                ],
            );
            match call {
                Ok(v) => results.push(format_steel_results(&[v])),
                Err(err) => {
                    let reason = format!("hook `{}` on `{event}` faulted: {err}", hook.name);
                    let prev_gen = self.rollback_tx(reason.clone());
                    tracing::warn!(generation = prev_gen, "{reason}; rolled back automatically");
                    return Err(anyhow!(
                        "{reason} (automatically rolled back to generation {prev_gen})"
                    ));
                }
            }
        }
        Ok(results)
    }

    fn invoke_tool(&mut self, name: &str, args_json: &str) -> Result<String> {
        let res = self.vm.call_function_by_name_with_args(
            "__trimarun_invoke_tool",
            vec![
                SteelVal::StringV(name.to_string().into()),
                SteelVal::StringV(args_json.to_string().into()),
            ],
        );
        match res {
            Ok(v) => Ok(format_steel_results(&[v])),
            Err(err) => Err(anyhow!("symbolic tool `{name}` failed: {err}")),
        }
    }

    fn build_snapshot(&self) -> SymbolicSnapshot {
        let guard = self.state.lock().unwrap();
        SymbolicSnapshot {
            generation: self.journal.generation(),
            has_staged: self.journal.has_staged(),
            commands: guard.registry.commands_list(),
            hooks: guard.registry.hooks_list(),
            tools: guard.registry.tools_list(),
            base_facts: guard.datalog.base_facts(),
            derived_facts: guard.datalog.derive_all(),
            rules: guard.datalog.rules(),
            overlaps: guard.datalog.file_overlaps(),
            last_fault: self.journal.last_fault.clone(),
        }
    }
}

fn rebuild_vm(journal: &TransactionJournal) -> Result<(Engine, Arc<Mutex<BridgeState>>)> {
    let cur = journal.current();
    let state = Arc::new(Mutex::new(BridgeState {
        registry: cur.registry.clone(),
        datalog: cur.datalog.clone(),
        stdout: Vec::new(),
    }));
    let mut vm = build_steel_engine(state.clone())?;
    for src in &cur.registry.sources {
        vm.run(src.clone())
            .map_err(|e| anyhow!("failed to replay verified symbolic source: {e}"))?;
    }
    Ok((vm, state))
}
