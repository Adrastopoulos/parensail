use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    Window, div, prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::HarnessId;

use crate::state::{LeftTab, UiCommand};
use crate::theme::{Palette, harness_badge, status_dot};
use crate::views::Workbench;

pub fn render_sidebar(
    wb: &mut Workbench,
    _window: &mut Window,
    cx: &mut Context<Workbench>,
) -> gpui::Div {
    let left_tab = wb.state.left_tab;
    let selected_id = wb.state.selected_thread_id();
    let threads = wb.state.threads.clone();
    let filter_q = wb.file_filter_state.read(cx).value().to_ascii_lowercase();
    let files: Vec<String> = wb
        .state
        .files
        .iter()
        .filter(|f| filter_q.is_empty() || f.to_ascii_lowercase().contains(&filter_q))
        .take(120)
        .cloned()
        .collect();

    v_flex()
        .w(px(268.0))
        .h_full()
        .bg(Palette::surface())
        .border_r_1()
        .border_color(Palette::border())
        .child(
            h_flex()
                .px_2()
                .py_1p5()
                .justify_between()
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    h_flex()
                        .gap_1()
                        .child(
                            Button::new("sb-threads")
                                .label(format!("Threads ({})", threads.len()))
                                .xsmall()
                                .when(left_tab == LeftTab::Threads, |b| b.primary())
                                .when(left_tab != LeftTab::Threads, |b| b.ghost())
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.left_tab = LeftTab::Threads;
                                    cx.notify();
                                })),
                        )
                        .child(
                            Button::new("sb-files")
                                .label("Files")
                                .xsmall()
                                .when(left_tab == LeftTab::Files, |b| b.primary())
                                .when(left_tab != LeftTab::Files, |b| b.ghost())
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.left_tab = LeftTab::Files;
                                    cx.notify();
                                })),
                        ),
                )
                .child(
                    Button::new("sb-new")
                        .label("+ New")
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.show_new_thread_bar = !this.state.show_new_thread_bar;
                            cx.notify();
                        })),
                ),
        )
        .when(wb.state.show_new_thread_bar, |el| {
            el.child(render_new_thread_form(wb, cx))
        })
        .child(
            v_flex()
                .id("sidebar-scroll")
                .flex_1()
                .overflow_y_scroll()
                .p_2()
                .gap_1()
                .when(left_tab == LeftTab::Threads, |el| {
                    el.children(threads.into_iter().map(|t| {
                        let is_sel = selected_id.as_deref() == Some(t.id.as_str());
                        let tid = t.id.clone();
                        let tid_sec = t.id.clone();
                        let branch = t.branch.clone().unwrap_or_else(|| "dir".to_string());
                        v_flex()
                            .id(format!("thr-{}", t.id))
                            .px_2p5()
                            .py_2()
                            .rounded_md()
                            .cursor_pointer()
                            .border_1()
                            .bg(if is_sel {
                                Palette::accent_bg()
                            } else {
                                Palette::surface_elevated()
                            })
                            .border_color(if is_sel {
                                Palette::accent()
                            } else {
                                Palette::border()
                            })
                            .on_click(cx.listener(move |this, _, _, _| {
                                this.bridge.send(UiCommand::SelectThread(tid.clone()));
                            }))
                            .child(
                                h_flex()
                                    .justify_between()
                                    .items_center()
                                    .child(
                                        h_flex()
                                            .gap_1p5()
                                            .items_center()
                                            .child(
                                                div()
                                                    .text_xs()
                                                    .text_color(Palette::status_color(t.status))
                                                    .child(status_dot(t.status)),
                                            )
                                            .child(
                                                div()
                                                    .text_xs()
                                                    .font_semibold()
                                                    .text_color(Palette::text())
                                                    .child(t.title.clone()),
                                            ),
                                    )
                                    .child(
                                        div()
                                            .px_1p5()
                                            .rounded_sm()
                                            .text_xs()
                                            .text_color(Palette::harness_color(t.harness))
                                            .child(harness_badge(t.harness)),
                                    ),
                            )
                            .child(
                                h_flex()
                                    .mt_1()
                                    .justify_between()
                                    .items_center()
                                    .child(
                                        div()
                                            .text_xs()
                                            .text_color(Palette::text_muted())
                                            .child(format!("{branch} · {}", t.mode.label())),
                                    )
                                    .when(wb.state.split_threads, |r| {
                                        r.child(
                                            Button::new(format!("split-pin-{}", t.id))
                                                .label("Right")
                                                .xsmall()
                                                .ghost()
                                                .on_click(cx.listener(move |this, _, _, _| {
                                                    this.bridge.send(
                                                        UiCommand::SelectSecondaryThread(
                                                            tid_sec.clone(),
                                                        ),
                                                    );
                                                })),
                                        )
                                    }),
                            )
                    }))
                })
                .when(left_tab == LeftTab::Files, |el| {
                    let tid_opt = selected_id.clone();
                    el.child(Input::new(&wb.file_filter_state).xsmall())
                        .children(files.into_iter().map(move |path| {
                            let p = path.clone();
                            let tid_c = tid_opt.clone();
                            div()
                                .id(format!("file-{path}"))
                                .px_2()
                                .py_1()
                                .rounded_sm()
                                .cursor_pointer()
                                .text_xs()
                                .text_color(Palette::text())
                                .hover(|s| s.bg(Palette::surface_hover()))
                                .on_click(cx.listener(move |this, _, _, _| {
                                    if let Some(ref tid) = tid_c {
                                        this.bridge.send(UiCommand::ReadFile {
                                            thread_id: tid.clone(),
                                            path: p.clone(),
                                        });
                                    }
                                }))
                                .child(path)
                        }))
                }),
        )
}

fn render_new_thread_form(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    v_flex()
        .p_2()
        .gap_1p5()
        .bg(Palette::surface_elevated())
        .border_b_1()
        .border_color(Palette::border())
        .child(Input::new(&wb.new_path_state).xsmall())
        .child(Input::new(&wb.new_branch_state).xsmall())
        .child(
            h_flex()
                .gap_1()
                .children(HarnessId::all().into_iter().map(|h| {
                    Button::new(format!("new-thr-{}", h.as_str()))
                        .label(h.title())
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(move |this, _, _, cx| {
                            let root = this.new_path_state.read(cx).value().trim().to_string();
                            let branch = this.new_branch_state.read(cx).value().trim().to_string();
                            this.state.show_new_thread_bar = false;
                            this.bridge.send(UiCommand::CreateThread {
                                root_path: if root.is_empty() {
                                    ".".to_string()
                                } else {
                                    root
                                },
                                harness: h,
                                create_worktree: !branch.is_empty(),
                                branch_name: if branch.is_empty() {
                                    None
                                } else {
                                    Some(branch)
                                },
                            });
                            cx.notify();
                        }))
                })),
        )
}
