pub mod approval_broker;
pub mod aside_runner;
pub mod handoff_builder;
pub mod mid_turn;
pub mod policy_engine;
pub mod turn_coordinator;
pub mod turn_sink;

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use anyhow::{Result, anyhow};
use tokio::sync::{broadcast, mpsc, oneshot, watch};
use trimarun_plugins::PluginManager;
use trimarun_protocol::{
    DaemonEvent, EffortLevel, HandoffPacket, HarnessId, PermissionMode, Thread,
};
use trimarun_symbolic::SymbolicRuntime;
use uuid::Uuid;

use crate::config::TrimarunConfig;
use crate::gateway::{LocalGatewayMux, QuotaTracker};
use crate::harnesses::{HarnessDriver, LiveHarnessDriver, SteerCommand};
use crate::storage::Store;
use crate::vcs;

pub(crate) struct ActiveTurn {
    pub steer_tx: mpsc::UnboundedSender<SteerCommand>,
    pub cancel_tx: watch::Sender<bool>,
    pub pending_steers: Arc<Mutex<HashMap<String, String>>>,
    pub approvals: Arc<Mutex<HashMap<String, oneshot::Sender<bool>>>>,
}

#[derive(Clone)]
pub struct Orchestrator {
    pub config: Arc<TrimarunConfig>,
    pub store: Store,
    pub events: broadcast::Sender<DaemonEvent>,
    pub symbolic: SymbolicRuntime,
    pub plugins: PluginManager,
    pub quotas: QuotaTracker,
    pub(crate) driver: Arc<dyn HarnessDriver>,
    pub(crate) active_turns: Arc<Mutex<HashMap<String, Arc<ActiveTurn>>>>,
    pub(crate) gateways: Arc<tokio::sync::Mutex<HashMap<String, Arc<LocalGatewayMux>>>>,
    pub(crate) mcp_url: Arc<Mutex<Option<String>>>,
}

impl Orchestrator {
    pub fn new(
        config: TrimarunConfig,
        store: Store,
        events: broadcast::Sender<DaemonEvent>,
    ) -> Self {
        Self::with_driver(config, store, events, Arc::new(LiveHarnessDriver))
    }

    pub fn with_driver(
        config: TrimarunConfig,
        store: Store,
        events: broadcast::Sender<DaemonEvent>,
        driver: Arc<dyn HarnessDriver>,
    ) -> Self {
        let symbolic = SymbolicRuntime::new().expect("initialize symbolic runtime");
        if let Ok(persisted_facts) = store.load_facts() {
            for fact in persisted_facts {
                let _ = symbolic.assert_fact(fact.relation, fact.args);
            }
        }
        symbolic.load_startup_scripts(None);

        let plugins = PluginManager::new(config.plugins_dir());
        let _ = plugins.discover_and_load();
        if let Ok(states) = store.load_plugin_states() {
            for (name, enabled) in states {
                let _ = plugins.set_enabled(&name, enabled);
            }
        }

        let quotas = QuotaTracker::new(events.clone(), Some(symbolic.clone()));

        Self {
            config: Arc::new(config),
            store,
            events,
            symbolic,
            plugins,
            quotas,
            driver,
            active_turns: Arc::new(Mutex::new(HashMap::new())),
            gateways: Arc::new(tokio::sync::Mutex::new(HashMap::new())),
            mcp_url: Arc::new(Mutex::new(None)),
        }
    }

    pub fn set_mcp_url(&self, url: String) {
        *self.mcp_url.lock().unwrap() = Some(url);
    }

    pub fn mcp_url(&self) -> Option<String> {
        self.mcp_url.lock().unwrap().clone()
    }

    pub fn active_turn_count(&self) -> usize {
        self.active_turns.lock().unwrap().len()
    }

    pub(crate) fn emit(&self, event: DaemonEvent) {
        let _ = self.events.send(event);
    }

    pub(crate) async fn resolve_effective_base_url(
        &self,
        harness: HarnessId,
        profile: &crate::config::HarnessProfileConfig,
    ) -> Result<(Option<String>, Option<String>)> {
        if let Some(ref gw_name) = profile.gateway {
            let gw_cfg = self.config.gateways.get(gw_name).ok_or_else(|| {
                anyhow!(
                    "unknown gateway profile `{gw_name}` referenced by `{}`",
                    harness.as_str()
                )
            })?;
            let local_base = if gw_cfg.has_dynamic_auth() {
                let mut map = self.gateways.lock().await;
                if let Some(existing) = map.get(gw_name) {
                    existing.local_base_url.clone()
                } else {
                    let mux = Arc::new(
                        LocalGatewayMux::start_with_quota(
                            harness.as_str().to_string(),
                            gw_cfg.clone(),
                            Some(self.quotas.clone()),
                        )
                        .await?,
                    );
                    let url = mux.local_base_url.clone();
                    map.insert(gw_name.clone(), mux);
                    url
                }
            } else {
                gw_cfg.llm_upstream.trim_end_matches('/').to_string()
            };
            let url = match harness {
                HarnessId::Codex => format!("{}/v1", local_base.trim_end_matches('/')),
                _ => local_base,
            };
            let token =
                crate::config::resolve_api_key(profile).or_else(|| Some("gateway".to_string()));
            return Ok((Some(url), token));
        }
        let api_key = crate::config::resolve_api_key(profile);
        Ok((profile.base_url.clone(), api_key))
    }

    #[allow(clippy::too_many_arguments)]
    pub async fn create_thread(
        &self,
        root_path: &str,
        title: Option<String>,
        harness: Option<HarnessId>,
        model: Option<String>,
        effort: Option<EffortLevel>,
        mode: Option<PermissionMode>,
        create_worktree: bool,
        branch_name: Option<String>,
    ) -> Result<Thread> {
        let canonical = std::fs::canonicalize(root_path)?;
        if !canonical.is_dir() {
            return Err(anyhow!("workspace path is not a directory: {root_path}"));
        }
        self.symbolic.load_startup_scripts(Some(&canonical));

        let is_git = vcs::is_git_repo(&canonical).await;
        let default_branch = if is_git {
            vcs::current_branch(&canonical).await
        } else {
            None
        };
        let proj_name = canonical
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or("workspace")
            .to_string();
        let project = self.store.upsert_project(
            &proj_name,
            &canonical.to_string_lossy(),
            is_git,
            default_branch.as_deref(),
        )?;

        let (cwd, worktree_path, branch) = if create_worktree && is_git {
            let bname = branch_name
                .unwrap_or_else(|| format!("trimarun/{}", &Uuid::new_v4().to_string()[..8]));
            let wt = vcs::create_worktree(&canonical, &self.config.worktrees_dir(), &bname, None)
                .await?;
            (wt.path.clone(), Some(wt.path), wt.branch)
        } else {
            (
                canonical.to_string_lossy().into_owned(),
                None,
                default_branch,
            )
        };

        let chosen_harness = harness.unwrap_or(self.config.default_harness);
        let profile = self.config.profile(chosen_harness);
        let chosen_model = model
            .or(profile.model)
            .unwrap_or_else(|| "default".to_string());
        let chosen_effort = effort.or(profile.effort);
        let chosen_mode = mode.unwrap_or(self.config.default_mode);
        let chosen_title = title
            .filter(|t| !t.trim().is_empty())
            .unwrap_or_else(|| format!("{} · {}", proj_name, chosen_harness.title()));

        let thread = self.store.create_thread(
            &project.id,
            &chosen_title,
            &cwd,
            worktree_path.as_deref(),
            branch.as_deref(),
            chosen_harness,
            &chosen_model,
            chosen_effort,
            chosen_mode,
        )?;
        self.emit(DaemonEvent::ThreadUpdated {
            thread: thread.clone(),
        });
        Ok(thread)
    }

    pub fn update_thread(
        &self,
        thread_id: &str,
        title: Option<String>,
        model: Option<String>,
        effort: Option<Option<EffortLevel>>,
        mode: Option<PermissionMode>,
    ) -> Result<Thread> {
        let mut thread = self
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
        if let Some(t) = title
            && !t.trim().is_empty()
        {
            thread.title = t.trim().to_string();
        }
        if let Some(m) = model {
            thread.model = m;
        }
        if let Some(e) = effort {
            thread.effort = e;
        }
        if let Some(m) = mode {
            thread.mode = m;
        }
        let saved = self.store.save_thread(&thread)?;
        self.emit(DaemonEvent::ThreadUpdated {
            thread: saved.clone(),
        });
        Ok(saved)
    }

    pub async fn switch_harness(
        &self,
        thread_id: &str,
        target: HarnessId,
        model: Option<String>,
        effort: Option<EffortLevel>,
    ) -> Result<(Thread, Option<HandoffPacket>)> {
        if self.active_turns.lock().unwrap().contains_key(thread_id) {
            return Err(anyhow!(
                "cannot switch harness while a turn is running; stop the turn or wait for completion"
            ));
        }
        let mut thread = self
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
        let from_harness = thread.harness;
        let profile = self.config.profile(target);
        thread.harness = target;
        thread.model = model
            .or(profile.model)
            .unwrap_or_else(|| "default".to_string());
        thread.effort = effort.or(profile.effort);
        let saved = self.store.save_thread(&thread)?;
        self.emit(DaemonEvent::ThreadUpdated {
            thread: saved.clone(),
        });

        let preview = if from_harness != target {
            let ctx = serde_json::json!({
                "thread_id": thread_id,
                "from": from_harness.as_str(),
                "to": target.as_str()
            })
            .to_string();
            let _ = self.symbolic.run_hook("on-handoff", &ctx);
            let _ = self.plugins.fire_hook("on-handoff", &ctx);
            self.handoff_preview(thread_id, target).await?
        } else {
            None
        };
        Ok((saved, preview))
    }
}
