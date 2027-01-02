use gpui::{Context, ParentElement as _, Styled, div, prelude::FluentBuilder as _};
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::DiffScope;

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_commit_bar(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let tid = wb.state.selected_thread_id();
    let commits = wb.state.commits.clone();
    let pr = wb.state.pr_info.clone();
    let attr = wb.state.attribution_enabled;

    v_flex()
        .p_2()
        .gap_1p5()
        .border_b_1()
        .border_color(Palette::border())
        .bg(Palette::surface())
        .child(
            h_flex()
                .justify_between()
                .items_center()
                .child(
                    h_flex()
                        .gap_1()
                        .child(
                            Button::new("git-stage-all")
                                .label("Stage All")
                                .xsmall()
                                .outline()
                                .on_click(cx.listener({
                                    let tid = tid.clone();
                                    move |this, _, _, _| {
                                        if let Some(ref t) = tid {
                                            this.bridge.send(UiCommand::StageAll(t.clone()));
                                        }
                                    }
                                })),
                        )
                        .child(
                            Button::new("git-unstage-all")
                                .label("Unstage")
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener({
                                    let tid = tid.clone();
                                    move |this, _, _, _| {
                                        if let Some(ref t) = tid {
                                            this.bridge.send(UiCommand::UnstageAll(t.clone()));
                                        }
                                    }
                                })),
                        )
                        .child(
                            Button::new("git-attr")
                                .label(if attr {
                                    "AI Trailers ✓"
                                } else {
                                    "AI Trailers"
                                })
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.attribution_enabled =
                                        !this.state.attribution_enabled;
                                    cx.notify();
                                })),
                        ),
                )
                .child(match pr {
                    Some(p) => div()
                        .px_2()
                        .py_0p5()
                        .rounded_md()
                        .bg(Palette::success_bg())
                        .text_xs()
                        .text_color(Palette::success())
                        .child(format!(
                            "PR #{} · ✓{}/{}",
                            p.number, p.checks.passed, p.checks.total
                        )),
                    None => div().child(
                        Button::new("git-create-pr")
                            .label("Create PR")
                            .xsmall()
                            .outline()
                            .on_click(cx.listener({
                                let tid = tid.clone();
                                move |this, _, _, _| {
                                    if let Some(ref t) = tid {
                                        this.bridge.send(UiCommand::CreatePr {
                                            thread_id: t.clone(),
                                            title: None,
                                            draft: false,
                                        });
                                    }
                                }
                            })),
                    ),
                }),
        )
        .child(
            h_flex()
                .gap_1p5()
                .child(Input::new(&wb.commit_msg_state).xsmall())
                .child(
                    Button::new("git-commit-go")
                        .label("Commit")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener({
                            let tid = tid.clone();
                            move |this, _, _, cx| {
                                let msg = this.commit_msg_state.read(cx).value().trim().to_string();
                                if msg.is_empty() {
                                    return;
                                }
                                if let Some(ref t) = tid {
                                    this.bridge.send(UiCommand::Commit {
                                        thread_id: t.clone(),
                                        message: msg,
                                        attribution: this.state.attribution_enabled,
                                        allow_protected: false,
                                    });
                                }
                            }
                        })),
                ),
        )
        .when(!commits.is_empty(), |el| {
            let tid_c = tid.clone();
            el.child(
                h_flex()
                    .gap_1()
                    .items_center()
                    .child(
                        div()
                            .text_xs()
                            .text_color(Palette::text_muted())
                            .child("Commits:"),
                    )
                    .children(commits.into_iter().take(4).map(|c| {
                        let sha = c.sha.clone();
                        let tid_l = tid_c.clone();
                        let label = format!(
                            "{} {}",
                            c.short_sha,
                            c.subject.chars().take(14).collect::<String>()
                        );
                        Button::new(format!("c-{}", c.short_sha))
                            .label(label)
                            .xsmall()
                            .ghost()
                            .on_click(cx.listener(move |this, _, _, cx| {
                                let scope = DiffScope::Commit(sha.clone());
                                this.state.diff_scope = scope.clone();
                                if let Some(ref t) = tid_l {
                                    this.bridge.send(UiCommand::RefreshWorkspace {
                                        thread_id: t.clone(),
                                        scope,
                                    });
                                }
                                cx.notify();
                            }))
                    })),
            )
        })
}
