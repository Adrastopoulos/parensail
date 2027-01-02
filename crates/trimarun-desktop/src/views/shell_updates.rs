use gpui::{Context, Window};
use trimarun_protocol::MidTurnAction;

use crate::state::{BridgeUpdate, RightTab, UiCommand};
use crate::views::Workbench;

impl Workbench {
    pub fn apply_update(&mut self, upd: BridgeUpdate, window: &mut Window, cx: &mut Context<Self>) {
        match upd {
            BridgeUpdate::Connected(st) => {
                let st = *st;
                self.state.quotas = st.quotas.clone();
                self.state.daemon_status = Some(st);
                self.state.status_banner = Some("Connected to trimarund".to_string());
                self.state.error_banner = None;
            }
            BridgeUpdate::Error(e) => self.state.error_banner = Some(e),
            BridgeUpdate::Lists { projects, threads } => {
                self.state.projects = projects;
                self.state.threads = threads;
            }
            BridgeUpdate::Snapshot(snap) => {
                self.state.snapshot = Some(*snap);
                self.state.review_comments.clear();
                self.state.review_target = None;
            }
            BridgeUpdate::SecondarySnapshot(snap) => self.state.secondary_snapshot = Some(*snap),
            BridgeUpdate::Workspace(ws) => {
                let ws = *ws;
                if self.state.selected_thread_id().as_deref() == Some(ws.thread_id.as_str()) {
                    self.state.files = ws.files;
                    self.state.git_status = Some(ws.git_status);
                    self.state.set_diff(ws.diff);
                    self.state.commits = ws.commits;
                    self.state.branch_guard = Some(ws.branch_guard);
                    self.state.worktrees = ws.worktrees;
                    self.state.pr_info = ws.pr;
                }
            }
            BridgeUpdate::PrLoaded { thread_id, pr } => {
                if self.state.selected_thread_id().as_deref() == Some(thread_id.as_str()) {
                    self.state.pr_info = pr;
                }
            }
            BridgeUpdate::MobilePairing(info) => {
                self.state.mobile_pairing = Some(*info);
                self.state.show_pair_modal = true;
            }
            BridgeUpdate::FileLoaded(f) => {
                self.state.open_file_path = Some(f.path);
                self.state.open_file_content = f.content.clone();
                self.state.editor_edit_mode = false;
                self.editor_state
                    .update(cx, |ed, cx| ed.set_value(f.content, window, cx));
                self.state.right_tab = RightTab::Editor;
            }
            BridgeUpdate::FileSaved(p) => {
                self.state.status_banner = Some(format!("Saved {p}"));
                self.state.editor_edit_mode = false;
            }
            BridgeUpdate::Committed(res) => {
                self.state.status_banner = Some(format!("Committed {}", res.sha));
                self.commit_msg_state
                    .update(cx, |s, cx| s.set_value(String::new(), window, cx));
            }
            BridgeUpdate::TerminalReady { info, scrollback } => {
                self.state.terminal_info = Some(info);
                self.state.terminal_output = scrollback;
            }
            BridgeUpdate::SymbolicLoaded(sym) => self.state.symbolic = Some(*sym),
            BridgeUpdate::SymbolicEvalDone(res) => {
                let tag = if res.staged { "staged" } else { "committed" };
                self.state.symbolic_eval_preview =
                    Some(format!("[gen {} · {tag}] {}", res.generation, res.value));
                self.state.status_banner = self.state.symbolic_eval_preview.clone();
            }
            BridgeUpdate::CommandOutput(out) => {
                self.state.symbolic_eval_preview = Some(out.clone());
                self.state.status_banner = Some(out);
            }
            BridgeUpdate::PluginsLoaded(list) => self.state.plugins = list,
            BridgeUpdate::QuotasLoaded(qs) => self.state.quotas = qs,
            BridgeUpdate::Event(ev) => {
                if let Some(finished_tid) = self.state.apply_event(*ev) {
                    self.bridge.send(UiCommand::RefreshWorkspace {
                        thread_id: finished_tid,
                        scope: self.state.diff_scope.clone(),
                    });
                    self.bridge.send(UiCommand::SymbolicRefresh);
                }
            }
        }
    }

    pub fn dispatch_composer(
        &mut self,
        action: MidTurnAction,
        force_aside: bool,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) {
        let raw = self.composer_state.read(cx).value().to_string();
        let text = raw.trim().to_string();
        if text.is_empty() {
            return;
        }
        self.composer_state
            .update(cx, |s, cx| s.set_value(String::new(), window, cx));

        if text.starts_with('(') {
            self.bridge.send(UiCommand::SymbolicEval {
                code: text,
                stage_only: false,
                exercise: None,
            });
            self.state.right_tab = RightTab::Symbolic;
            return;
        }
        let Some(tid) = self.state.selected_thread_id() else {
            return;
        };
        if force_aside || text.starts_with("btw ") || text.starts_with("btw, ") {
            let q = if force_aside {
                text
            } else {
                text.strip_prefix("btw, ")
                    .or_else(|| text.strip_prefix("btw "))
                    .unwrap_or(&text)
                    .trim()
                    .to_string()
            };
            self.bridge.send(UiCommand::AskAside {
                thread_id: tid,
                question: q,
            });
            self.state.right_tab = RightTab::Asides;
            return;
        }
        self.bridge.send(UiCommand::SendMessage {
            thread_id: tid,
            text,
            action,
        });
    }

    pub(crate) fn cycle_diff_scope(&mut self) {
        let next = self.state.next_diff_scope();
        self.state.diff_scope = next.clone();
        self.state.right_tab = RightTab::Diff;
        if let Some(tid) = self.state.selected_thread_id() {
            self.bridge.send(UiCommand::RefreshWorkspace {
                thread_id: tid,
                scope: next,
            });
        }
    }
}
