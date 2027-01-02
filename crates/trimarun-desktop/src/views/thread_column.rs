use gpui::{Context, ParentElement as _, Styled, div, px};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::{ApprovalStatus, MidTurnAction};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_primary_column(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let Some(snap) = wb.state.snapshot.clone() else {
        return v_flex()
            .flex_1()
            .h_full()
            .items_center()
            .justify_center()
            .child(
                div()
                    .text_sm()
                    .text_color(Palette::text_muted())
                    .child("Select or create a thread to begin."),
            );
    };

    let pending_approvals: Vec<_> = snap
        .approvals
        .iter()
        .filter(|a| a.status == ApprovalStatus::Pending)
        .cloned()
        .collect();

    v_flex()
        .flex_1()
        .min_w(px(300.0))
        .h_full()
        .bg(Palette::bg())
        .child(
            h_flex()
                .px_3()
                .py_1p5()
                .justify_between()
                .bg(Palette::surface())
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    div()
                        .text_xs()
                        .font_semibold()
                        .text_color(Palette::text())
                        .child(format!(
                            "{}  ·  {} ({})",
                            snap.thread.title,
                            snap.thread.harness.title(),
                            snap.thread.model
                        )),
                )
                .child(
                    div().text_xs().text_color(Palette::text_muted()).child(
                        snap.thread
                            .branch
                            .clone()
                            .unwrap_or(snap.thread.cwd.clone()),
                    ),
                ),
        )
        .children(
            pending_approvals
                .into_iter()
                .map(|ap| super::approval_card::render_approval_card(ap, cx)),
        )
        .child(super::turn_timeline::render_timeline(
            &snap,
            "primary-timeline",
            cx,
        ))
        .child(super::composer_box::render_composer(wb, &snap.thread, cx))
}

pub fn render_secondary_column(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let Some(snap) = wb.state.secondary_snapshot.clone() else {
        return v_flex()
            .w(px(360.0))
            .h_full()
            .bg(Palette::bg())
            .border_l_1()
            .border_color(Palette::border())
            .items_center()
            .justify_center()
            .p_4()
            .child(
                div()
                    .text_xs()
                    .text_color(Palette::text_muted())
                    .child("Click `Right` on any thread in the sidebar to pin it here for side-by-side comparison."),
            );
    };

    let tid = snap.thread.id.clone();
    v_flex()
        .w(px(380.0))
        .h_full()
        .bg(Palette::bg())
        .border_l_1()
        .border_color(Palette::border())
        .child(
            h_flex()
                .px_3()
                .py_1p5()
                .justify_between()
                .bg(Palette::surface())
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    div()
                        .text_xs()
                        .font_semibold()
                        .text_color(Palette::text())
                        .child(format!(
                            "{} · {}",
                            snap.thread.title,
                            snap.thread.harness.title()
                        )),
                ),
        )
        .child(super::turn_timeline::render_timeline(
            &snap,
            "secondary-timeline",
            cx,
        ))
        .child(
            h_flex()
                .p_2()
                .gap_1p5()
                .bg(Palette::surface())
                .border_t_1()
                .border_color(Palette::border())
                .child(Input::new(&wb.secondary_composer_state).xsmall())
                .child(
                    Button::new("sec-send")
                        .label("Send")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener(move |this, _, window, cx| {
                            let txt = this
                                .secondary_composer_state
                                .read(cx)
                                .value()
                                .trim()
                                .to_string();
                            if txt.is_empty() {
                                return;
                            }
                            this.secondary_composer_state
                                .update(cx, |s, cx| s.set_value(String::new(), window, cx));
                            this.bridge.send(UiCommand::SendMessage {
                                thread_id: tid.clone(),
                                text: txt,
                                action: MidTurnAction::Send,
                            });
                        })),
                ),
        )
}
