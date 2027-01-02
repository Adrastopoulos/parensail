use std::sync::Arc;
use std::time::Duration;

use gpui::{
    AppContext as _, Context, Entity, InteractiveElement as _, IntoElement, ParentElement as _,
    Render, Styled, Window, div, px,
};
use gpui_component::input::{EditorState, InputState, TextareaState};
use gpui_component::{h_flex, v_flex};
use trimarun_protocol::MidTurnAction;

use crate::keymap::{
    CycleDiffScope, DismissOrStop, QueueComposer, SendComposer, SteerComposer, ToggleAsideDrawer,
    ToggleCommandPalette, ToggleFilePicker, ToggleSplitPanes, ToggleSymbolicInspector,
    ToggleTerminalDrawer,
};
use crate::state::{AppState, DaemonBridge, PaletteMode, RightTab, UiCommand};
use crate::theme::Palette;

pub struct Workbench {
    pub bridge: Arc<DaemonBridge>,
    pub state: AppState,

    pub composer_state: Entity<TextareaState>,
    pub secondary_composer_state: Entity<InputState>,
    pub aside_input_state: Entity<InputState>,
    pub file_filter_state: Entity<InputState>,
    pub commit_msg_state: Entity<InputState>,
    pub inline_comment_state: Entity<InputState>,
    pub new_path_state: Entity<InputState>,
    pub new_branch_state: Entity<InputState>,
    pub term_cmd_state: Entity<InputState>,
    pub palette_input_state: Entity<InputState>,
    pub symbolic_code_state: Entity<TextareaState>,
    pub symbolic_exercise_state: Entity<InputState>,
    pub editor_state: Entity<EditorState>,
}

impl Workbench {
    pub fn new(bridge: Arc<DaemonBridge>, window: &mut Window, cx: &mut Context<Self>) -> Self {
        let composer_state = cx.new(|cx| {
            TextareaState::new(window, cx)
                .auto_grow(2, 6)
                .placeholder("Prompt active harness · @file to mention · `btw ` for aside · `(...)` for Scheme...")
        });
        let secondary_composer_state = cx.new(|cx| {
            InputState::new(window, cx).placeholder("Send prompt to secondary thread...")
        });
        let aside_input_state = cx
            .new(|cx| InputState::new(window, cx).placeholder("Ask a read-only side question..."));
        let file_filter_state =
            cx.new(|cx| InputState::new(window, cx).placeholder("Filter files (fuzzy)..."));
        let commit_msg_state =
            cx.new(|cx| InputState::new(window, cx).placeholder("Commit message..."));
        let inline_comment_state = cx.new(|cx| {
            InputState::new(window, cx).placeholder("Write inline diff review comment...")
        });
        let cwd = std::env::current_dir()
            .map(|p| p.to_string_lossy().into_owned())
            .unwrap_or_else(|_| ".".to_string());
        let new_path_state = cx.new(|cx| {
            let mut s = InputState::new(window, cx).placeholder("/path/to/repo");
            s.set_value(cwd, window, cx);
            s
        });
        let new_branch_state = cx.new(|cx| {
            InputState::new(window, cx).placeholder("optional worktree branch (e.g. feat/fix)")
        });
        let term_cmd_state =
            cx.new(|cx| InputState::new(window, cx).placeholder("Run command in worktree PTY..."));
        let palette_input_state = cx.new(|cx| {
            InputState::new(window, cx)
                .placeholder("Search commands, threads, files, or type `(expr)` to eval Scheme...")
        });
        let symbolic_code_state = cx.new(|cx| {
            TextareaState::new(window, cx).auto_grow(3, 8).placeholder(
                "(define-command \"hello\" \"Greet\" (lambda (a) (string-append \"hi \" a)))",
            )
        });
        let symbolic_exercise_state = cx.new(|cx| {
            InputState::new(window, cx)
                .placeholder("Optional self-check: (trimarun-assert #t \"ok\")")
        });
        let editor_state = cx.new(|cx| EditorState::new(window, cx));

        cx.spawn_in(window, async move |this, cx| {
            loop {
                cx.background_executor()
                    .timer(Duration::from_millis(40))
                    .await;
                let keep_going = this.update_in(cx, |wb, window, cx| {
                    wb.poll_bridge(window, cx);
                });
                if keep_going.is_err() {
                    break;
                }
            }
        })
        .detach();

        Self {
            bridge,
            state: AppState::default(),
            composer_state,
            secondary_composer_state,
            aside_input_state,
            file_filter_state,
            commit_msg_state,
            inline_comment_state,
            new_path_state,
            new_branch_state,
            term_cmd_state,
            palette_input_state,
            symbolic_code_state,
            symbolic_exercise_state,
            editor_state,
        }
    }

    pub fn poll_bridge(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let mut updates = Vec::new();
        if let Ok(mut rx) = self.bridge.update_rx.lock() {
            while let Ok(u) = rx.try_recv() {
                updates.push(u);
            }
        }
        if updates.is_empty() {
            return;
        }
        for upd in updates {
            self.apply_update(upd, window, cx);
        }
        cx.notify();
    }
}

impl Render for Workbench {
    fn render(&mut self, window: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let bg = Palette::bg();
        let text = Palette::text();

        div()
            .relative()
            .flex()
            .flex_col()
            .size_full()
            .bg(bg)
            .text_color(text)
            .on_action(cx.listener(|this, _: &ToggleCommandPalette, _w, cx| {
                this.state.palette_mode = if this.state.palette_mode == PaletteMode::CommandAndEval
                {
                    PaletteMode::Closed
                } else {
                    PaletteMode::CommandAndEval
                };
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &ToggleFilePicker, _w, cx| {
                this.state.palette_mode = if this.state.palette_mode == PaletteMode::FilePicker {
                    PaletteMode::Closed
                } else {
                    PaletteMode::FilePicker
                };
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &ToggleSplitPanes, _w, cx| {
                this.state.split_threads = !this.state.split_threads;
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &CycleDiffScope, _w, cx| {
                this.cycle_diff_scope();
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &ToggleTerminalDrawer, _w, cx| {
                this.state.terminal_open = !this.state.terminal_open;
                if this.state.terminal_open
                    && let Some(tid) = this.state.selected_thread_id()
                {
                    this.bridge.send(UiCommand::TerminalEnsure(tid));
                }
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &ToggleSymbolicInspector, _w, cx| {
                this.state.right_tab = if this.state.right_tab == RightTab::Symbolic {
                    RightTab::Diff
                } else {
                    this.bridge.send(UiCommand::SymbolicRefresh);
                    RightTab::Symbolic
                };
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &ToggleAsideDrawer, _w, cx| {
                this.state.right_tab = RightTab::Asides;
                cx.notify();
            }))
            .on_action(cx.listener(|this, _: &SendComposer, window, cx| {
                this.dispatch_composer(MidTurnAction::Send, false, window, cx);
            }))
            .on_action(cx.listener(|this, _: &QueueComposer, window, cx| {
                this.dispatch_composer(MidTurnAction::Queue, false, window, cx);
            }))
            .on_action(cx.listener(|this, _: &SteerComposer, window, cx| {
                this.dispatch_composer(MidTurnAction::Steer, false, window, cx);
            }))
            .on_action(cx.listener(|this, _: &DismissOrStop, _w, cx| {
                if this.state.palette_mode != PaletteMode::Closed {
                    this.state.palette_mode = PaletteMode::Closed;
                } else if this.state.show_pair_modal {
                    this.state.show_pair_modal = false;
                } else if let Some(tid) = this.state.selected_thread_id() {
                    this.bridge.send(UiCommand::StopTurn(tid));
                }
                cx.notify();
            }))
            .child(super::titlebar::render_titlebar(self, window, cx))
            .child(
                h_flex()
                    .flex_1()
                    .min_h(px(0.0))
                    .w_full()
                    .child(super::sidebar::render_sidebar(self, window, cx))
                    .child(
                        v_flex()
                            .flex_1()
                            .min_w(px(360.0))
                            .h_full()
                            .child(
                                h_flex()
                                    .flex_1()
                                    .min_h(px(0.0))
                                    .child(super::thread_column::render_primary_column(self, cx))
                                    .when(self.state.split_threads, |el| {
                                        el.child(super::thread_column::render_secondary_column(
                                            self, cx,
                                        ))
                                    }),
                            )
                            .when(self.state.terminal_open, |el| {
                                el.child(super::terminal_panel::render_terminal_drawer(self, cx))
                            }),
                    )
                    .child(self.render_right_inspector(window, cx)),
            )
            .child(super::status_bar::render_status_bar(self, cx))
            .when(self.state.palette_mode != PaletteMode::Closed, |el| {
                el.child(super::command_palette::render_palette_overlay(self, cx))
            })
            .when(self.state.show_pair_modal, |el| {
                el.child(super::mobile_modal::render_mobile_modal(self, cx))
            })
    }
}

impl Workbench {
    fn render_right_inspector(
        &mut self,
        _window: &mut Window,
        cx: &mut Context<Self>,
    ) -> gpui::Div {
        let active_tab = self.state.right_tab;
        let tab_btn =
            |id: &'static str, label: &'static str, tab: RightTab, cx: &mut Context<Self>| {
                let is_active = active_tab == tab;
                gpui_component::button::Button::new(id)
                    .label(label)
                    .xsmall()
                    .when(is_active, |b| b.primary())
                    .when(!is_active, |b| b.ghost())
                    .on_click(cx.listener(move |this, _, _, cx| {
                        this.state.right_tab = tab;
                        if tab == RightTab::Symbolic {
                            this.bridge.send(UiCommand::SymbolicRefresh);
                        } else if tab == RightTab::Plugins {
                            this.bridge.send(UiCommand::PluginRefresh);
                        }
                        cx.notify();
                    }))
            };

        let body = match active_tab {
            RightTab::Diff => super::diff_panel::render_diff_panel(self, cx),
            RightTab::Editor => super::code_panel::render_code_panel(self, cx),
            RightTab::Asides => super::aside_panel::render_aside_panel(self, cx),
            RightTab::Symbolic => super::symbolic_panel::render_symbolic_panel(self, cx),
            RightTab::Plugins => super::plugin_panel::render_plugin_panel(self, cx),
        };

        v_flex()
            .w(px(470.0))
            .h_full()
            .bg(Palette::surface())
            .border_l_1()
            .border_color(Palette::border())
            .child(
                h_flex()
                    .px_2()
                    .py_1p5()
                    .gap_1()
                    .border_b_1()
                    .border_color(Palette::border())
                    .child(tab_btn("rt-diff", "Diff", RightTab::Diff, cx))
                    .child(tab_btn("rt-code", "Code", RightTab::Editor, cx))
                    .child(tab_btn("rt-btw", "Aside", RightTab::Asides, cx))
                    .child(tab_btn("rt-sym", "Symbolic", RightTab::Symbolic, cx))
                    .child(tab_btn("rt-plg", "Plugins", RightTab::Plugins, cx)),
            )
            .child(body)
    }
}

use gpui::prelude::FluentBuilder as _;
use gpui_component::Sizable as _;
use gpui_component::button::ButtonVariants as _;
