use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::{Input, Textarea};
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_symbolic_panel(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let snap = wb.state.symbolic.clone();
    let preview = wb.state.symbolic_eval_preview.clone();

    v_flex()
        .flex_1()
        .min_h(px(0.0))
        .p_2p5()
        .gap_2()
        .child(
            h_flex()
                .justify_between()
                .items_center()
                .child(
                    div()
                        .text_xs()
                        .font_semibold()
                        .text_color(Palette::symbolic())
                        .child(match &snap {
                            Some(s) => format!(
                                "Symbolic Runtime · gen {}{}",
                                s.generation,
                                if s.has_staged { " (staged)" } else { "" }
                            ),
                            None => "Symbolic Runtime".to_string(),
                        }),
                )
                .child(
                    Button::new("sym-refresh")
                        .label("Refresh")
                        .xsmall()
                        .ghost()
                        .on_click(cx.listener(|this, _, _, _| {
                            this.bridge.send(UiCommand::SymbolicRefresh);
                        })),
                ),
        )
        .child(Textarea::new(&wb.symbolic_code_state))
        .child(Input::new(&wb.symbolic_exercise_state).xsmall())
        .child(
            h_flex()
                .gap_1()
                .child(
                    Button::new("sym-stage")
                        .label("Stage & Exercise")
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(|this, _, _, cx| {
                            let code = this.symbolic_code_state.read(cx).value().to_string();
                            let ex = this
                                .symbolic_exercise_state
                                .read(cx)
                                .value()
                                .trim()
                                .to_string();
                            if !code.trim().is_empty() {
                                this.bridge.send(UiCommand::SymbolicEval {
                                    code,
                                    stage_only: true,
                                    exercise: if ex.is_empty() { None } else { Some(ex) },
                                });
                            }
                        })),
                )
                .child(
                    Button::new("sym-commit")
                        .label("Commit")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener(|this, _, _, _| {
                            this.bridge.send(UiCommand::SymbolicCommit);
                        })),
                )
                .child(
                    Button::new("sym-eval-now")
                        .label("Eval Now")
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(|this, _, _, cx| {
                            let code = this.symbolic_code_state.read(cx).value().to_string();
                            if !code.trim().is_empty() {
                                this.bridge.send(UiCommand::SymbolicEval {
                                    code,
                                    stage_only: false,
                                    exercise: None,
                                });
                            }
                        })),
                )
                .child(
                    Button::new("sym-rollback")
                        .label("Rollback")
                        .xsmall()
                        .danger()
                        .on_click(cx.listener(|this, _, _, _| {
                            this.bridge.send(UiCommand::SymbolicRollback);
                        })),
                ),
        )
        .when_some(preview, |el, p| {
            el.child(
                div()
                    .p_2()
                    .rounded_md()
                    .bg(Palette::symbolic_bg())
                    .text_xs()
                    .text_color(Palette::text())
                    .child(p),
            )
        })
        .when_some(snap, |el, s| {
            el.child(
                v_flex()
                    .id("sym-scroll")
                    .flex_1()
                    .overflow_y_scroll()
                    .gap_2()
                    .when_some(s.last_fault.clone(), |d, fault| {
                        d.child(
                            div()
                                .p_2()
                                .rounded_md()
                                .bg(Palette::danger_bg())
                                .border_1()
                                .border_color(Palette::danger())
                                .text_xs()
                                .text_color(Palette::danger())
                                .child(format!("Last fault (auto-rolled back): {fault}")),
                        )
                    })
                    .when(!s.overlaps.is_empty(), |d| {
                        d.child(
                            v_flex()
                                .p_2()
                                .rounded_md()
                                .bg(Palette::warning_bg())
                                .border_1()
                                .border_color(Palette::warning())
                                .gap_1()
                                .child(
                                    div()
                                        .text_xs()
                                        .font_semibold()
                                        .text_color(Palette::warning())
                                        .child(format!(
                                            "Cross-Worktree File Overlaps ({})",
                                            s.overlaps.len()
                                        )),
                                )
                                .children(s.overlaps.iter().map(|ov| {
                                    div().text_xs().text_color(Palette::text()).child(format!(
                                        "{} <-> {} : {}",
                                        ov.thread_a, ov.thread_b, ov.path
                                    ))
                                })),
                        )
                    })
                    .child(
                        v_flex()
                            .p_2()
                            .rounded_md()
                            .bg(Palette::surface_elevated())
                            .border_1()
                            .border_color(Palette::border())
                            .gap_1()
                            .child(
                                div()
                                    .text_xs()
                                    .font_semibold()
                                    .text_color(Palette::accent())
                                    .child(format!(
                                        "Live Definitions ({} cmds · {} hooks · {} MCP tools)",
                                        s.commands.len(),
                                        s.hooks.len(),
                                        s.tools.len()
                                    )),
                            )
                            .children(s.commands.iter().map(|c| {
                                div()
                                    .text_xs()
                                    .text_color(Palette::text())
                                    .child(format!("cmd  {} — {}", c.name, c.doc))
                            }))
                            .children(s.hooks.iter().map(|h| {
                                div()
                                    .text_xs()
                                    .text_color(Palette::text_muted())
                                    .child(format!("hook [{}] {}", h.event, h.name))
                            }))
                            .children(s.tools.iter().map(|t| {
                                div()
                                    .text_xs()
                                    .text_color(Palette::success())
                                    .child(format!("tool {} — {}", t.name, t.description))
                            })),
                    )
                    .child(
                        v_flex()
                            .p_2()
                            .rounded_md()
                            .bg(Palette::surface_elevated())
                            .border_1()
                            .border_color(Palette::border())
                            .gap_0p5()
                            .child(
                                div()
                                    .text_xs()
                                    .font_semibold()
                                    .text_color(Palette::success())
                                    .child(format!(
                                        "Derived Datalog Facts ({})",
                                        s.derived_facts.len()
                                    )),
                            )
                            .children(s.derived_facts.iter().take(30).map(|f| {
                                div()
                                    .text_xs()
                                    .text_color(Palette::text_muted())
                                    .child(format!("({} {})", f.relation, f.args.join(" ")))
                            })),
                    ),
            )
        })
}
