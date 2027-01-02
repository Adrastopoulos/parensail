use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::{DiffCommentSide, DiffReviewComment, DiffScope, MidTurnAction};

use crate::state::{DiffViewMode, ReviewDraftTarget, UiCommand};
use crate::syntax::{ParsedDiffKind, highlight_line};
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_diff_panel(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let tid = wb.state.selected_thread_id();
    let scope = wb.state.diff_scope.clone();
    let mode = wb.state.diff_mode;
    let parsed = wb.state.parsed_diff.clone();
    let review_batch = wb.state.review_comments.clone();
    let draft_target = wb.state.review_target.clone();
    let guard = wb.state.branch_guard.clone();

    let scope_btn = |id: &'static str,
                     label: &'static str,
                     target: DiffScope,
                     active: bool,
                     cx: &mut Context<Workbench>| {
        let tid_c = tid.clone();
        Button::new(id)
            .label(label)
            .xsmall()
            .when(active, |b| b.primary())
            .when(!active, |b| b.ghost())
            .on_click(cx.listener(move |this, _, _, cx| {
                this.state.diff_scope = target.clone();
                if let Some(ref t) = tid_c {
                    this.bridge.send(UiCommand::RefreshWorkspace {
                        thread_id: t.clone(),
                        scope: target.clone(),
                    });
                }
                cx.notify();
            }))
    };

    v_flex()
        .flex_1()
        .min_h(px(0.0))
        .child(
            h_flex()
                .px_2()
                .py_1p5()
                .gap_1()
                .justify_between()
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    h_flex()
                        .gap_1()
                        .child(scope_btn(
                            "sc-latest",
                            "Latest Turn",
                            DiffScope::LatestTurn,
                            matches!(scope, DiffScope::LatestTurn),
                            cx,
                        ))
                        .child(scope_btn(
                            "sc-uncomm",
                            "Uncommitted",
                            DiffScope::Uncommitted,
                            matches!(scope, DiffScope::Uncommitted),
                            cx,
                        ))
                        .child(scope_btn(
                            "sc-base",
                            "vs Base",
                            DiffScope::AgainstBase,
                            matches!(scope, DiffScope::AgainstBase),
                            cx,
                        )),
                )
                .child(
                    Button::new("diff-view-toggle")
                        .label(if mode == DiffViewMode::Unified {
                            "Split"
                        } else {
                            "Unified"
                        })
                        .xsmall()
                        .ghost()
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.diff_mode = if this.state.diff_mode == DiffViewMode::Unified {
                                DiffViewMode::Split
                            } else {
                                DiffViewMode::Unified
                            };
                            cx.notify();
                        })),
                ),
        )
        .when_some(guard.filter(|g| g.is_protected), |el, g| {
            let tid_wt = tid.clone();
            let sug = g
                .suggested_worktree_branch
                .clone()
                .unwrap_or_else(|| "feat/worktree".to_string());
            el.child(
                h_flex()
                    .px_2p5()
                    .py_1p5()
                    .justify_between()
                    .items_center()
                    .bg(Palette::warning_bg())
                    .border_b_1()
                    .border_color(Palette::warning())
                    .child(
                        div()
                            .text_xs()
                            .text_color(Palette::warning())
                            .child(format!(
                                "Protected branch `{}` locked",
                                g.branch.as_deref().unwrap_or("main")
                            )),
                    )
                    .child(
                        Button::new("spin-wt-btn")
                            .label(format!("Spin up `{sug}`"))
                            .xsmall()
                            .primary()
                            .on_click(cx.listener(move |this, _, _, _| {
                                if let Some(ref t) = tid_wt {
                                    this.bridge.send(UiCommand::CreateWorktree {
                                        thread_id: t.clone(),
                                        branch_name: sug.clone(),
                                    });
                                }
                            })),
                    ),
            )
        })
        .child(super::commit_history::render_commit_bar(wb, cx))
        .when(!review_batch.is_empty(), |el| {
            let tid_rev = tid.clone();
            el.child(
                h_flex()
                    .px_2p5()
                    .py_1p5()
                    .justify_between()
                    .bg(Palette::accent_bg())
                    .border_b_1()
                    .border_color(Palette::accent())
                    .child(
                        div()
                            .text_xs()
                            .text_color(Palette::text())
                            .child(format!("{} inline review comments queued", review_batch.len())),
                    )
                    .child(
                        Button::new("send-rev-batch")
                            .label("Send to Agent")
                            .xsmall()
                            .primary()
                            .on_click(cx.listener(move |this, _, _, cx| {
                                if let Some(ref t) = tid_rev {
                                    let batch = std::mem::take(&mut this.state.review_comments);
                                    this.bridge.send(UiCommand::DispatchReviewComments {
                                        thread_id: t.clone(),
                                        comments: batch,
                                        note: None,
                                        action: MidTurnAction::Send,
                                    });
                                    cx.notify();
                                }
                            })),
                    ),
            )
        })
        .child(
            v_flex()
                .id("diff-lines-scroll")
                .flex_1()
                .overflow_y_scroll()
                .p_2()
                .gap_2()
                .when(parsed.is_empty(), |el| {
                    el.child(
                        div()
                            .p_4()
                            .text_xs()
                            .text_color(Palette::text_muted())
                            .child("No diff changes in this scope. Click any diff line when modified to add inline review comments."),
                    )
                })
                .children(parsed.into_iter().enumerate().map(|(fi, f)| {
                    let fpath = f.path.clone();
                    v_flex()
                        .rounded_md()
                        .border_1()
                        .border_color(Palette::border())
                        .bg(Palette::bg())
                        .child(
                            h_flex()
                                .px_2p5()
                                .py_1()
                                .justify_between()
                                .bg(Palette::surface_elevated())
                                .border_b_1()
                                .border_color(Palette::border())
                                .child(
                                    div()
                                        .text_xs()
                                        .font_semibold()
                                        .text_color(Palette::text())
                                        .child(f.path.clone()),
                                )
                                .child(
                                    div()
                                        .text_xs()
                                        .text_color(Palette::text_muted())
                                        .child(format!("+{} -{}", f.additions, f.deletions)),
                                ),
                        )
                        .children(f.lines.into_iter().take(180).enumerate().map(|(li, line)| {
                            let bg = match line.kind {
                                ParsedDiffKind::Add => Palette::diff_add_bg(),
                                ParsedDiffKind::Del => Palette::diff_del_bg(),
                                ParsedDiffKind::Hunk => Palette::diff_hunk_bg(),
                                ParsedDiffKind::Context => Palette::bg(),
                            };
                            let prefix = match line.kind {
                                ParsedDiffKind::Add => "+",
                                ParsedDiffKind::Del => "-",
                                ParsedDiffKind::Hunk => "@",
                                ParsedDiffKind::Context => " ",
                            };
                            let ln = line.new_line.or(line.old_line).unwrap_or(0);
                            let is_target = draft_target
                                .as_ref()
                                .is_some_and(|t| t.file_idx == fi && t.line_idx == li);
                            let target_obj = ReviewDraftTarget {
                                file_idx: fi,
                                line_idx: li,
                                path: fpath.clone(),
                                line_number: ln.max(1),
                                side: match line.kind {
                                    ParsedDiffKind::Del => DiffCommentSide::Old,
                                    ParsedDiffKind::Add => DiffCommentSide::New,
                                    _ => DiffCommentSide::Context,
                                },
                                hunk_header: line.hunk_header.clone(),
                                line_text: line.raw_text.clone(),
                            };
                            let styled = highlight_line(&fpath, &line.raw_text);

                            v_flex()
                                .child(
                                    h_flex()
                                        .id(format!("dl-{fi}-{li}"))
                                        .px_2()
                                        .py_0p5()
                                        .gap_1p5()
                                        .bg(bg)
                                        .cursor_pointer()
                                        .on_click(cx.listener(move |this, _, _, cx| {
                                            if line.kind != ParsedDiffKind::Hunk {
                                                this.state.review_target = Some(target_obj.clone());
                                                cx.notify();
                                            }
                                        }))
                                        .child(
                                            div()
                                                .w(px(30.0))
                                                .text_xs()
                                                .text_color(Palette::text_muted())
                                                .child(if ln > 0 { ln.to_string() } else { String::new() }),
                                        )
                                        .child(div().text_xs().text_color(Palette::text_muted()).child(prefix))
                                        .child(div().text_xs().child(styled)),
                                )
                                .when(is_target, |el| {
                                    el.child(
                                        h_flex()
                                            .p_1p5()
                                            .gap_1()
                                            .bg(Palette::surface_elevated())
                                            .border_y_1()
                                            .border_color(Palette::accent())
                                            .child(Input::new(&wb.inline_comment_state).xsmall())
                                            .child(
                                                Button::new(format!("il-add-{fi}-{li}"))
                                                    .label("Add")
                                                    .xsmall()
                                                    .primary()
                                                    .on_click(cx.listener(|this, _, window, cx| {
                                                        let text = this
                                                            .inline_comment_state
                                                            .read(cx)
                                                            .value()
                                                            .trim()
                                                            .to_string();
                                                        if let (false, Some(t)) =
                                                            (text.is_empty(), this.state.review_target.take())
                                                        {
                                                            this.state.review_comments.push(DiffReviewComment {
                                                                id: uuid::Uuid::new_v4().to_string(),
                                                                path: t.path,
                                                                line_number: t.line_number,
                                                                side: t.side,
                                                                hunk_header: t.hunk_header,
                                                                line_text: t.line_text,
                                                                comment: text,
                                                            });
                                                            this.inline_comment_state.update(cx, |s, cx| {
                                                                s.set_value(String::new(), window, cx)
                                                            });
                                                            cx.notify();
                                                        }
                                                    })),
                                            ),
                                    )
                                })
                        }))
                })),
        )
}
