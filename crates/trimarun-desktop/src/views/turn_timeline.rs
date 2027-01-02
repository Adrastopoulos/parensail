use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::{MessageRole, ThreadSnapshot};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_timeline(
    snap: &ThreadSnapshot,
    scroll_id: &'static str,
    cx: &mut Context<Workbench>,
) -> gpui::Stateful<gpui::Div> {
    let tid = snap.thread.id.clone();
    v_flex()
        .id(scroll_id)
        .flex_1()
        .overflow_y_scroll()
        .p_3()
        .gap_2()
        .children(snap.messages.iter().map(|m| {
            let (who, border_color, bg) = match m.role {
                MessageRole::User => (
                    "You".to_string(),
                    Palette::accent(),
                    Palette::surface_elevated(),
                ),
                MessageRole::Handoff => (
                    "Context Handoff".to_string(),
                    Palette::symbolic(),
                    Palette::symbolic_bg(),
                ),
                _ => {
                    let h = m.harness.unwrap_or(snap.thread.harness);
                    (
                        h.title().to_string(),
                        Palette::harness_color(h),
                        Palette::surface(),
                    )
                }
            };
            v_flex()
                .p_2p5()
                .rounded_md()
                .bg(bg)
                .border_l_2()
                .border_color(border_color)
                .gap_1()
                .child(
                    h_flex()
                        .justify_between()
                        .child(
                            div()
                                .text_xs()
                                .font_semibold()
                                .text_color(border_color)
                                .child(who),
                        )
                        .child(
                            div()
                                .text_xs()
                                .text_color(Palette::text_muted())
                                .child(format!("{:?}", m.status)),
                        ),
                )
                .child(
                    div()
                        .text_sm()
                        .text_color(Palette::text())
                        .child(m.content.clone()),
                )
        }))
        .children(
            snap.tool_calls
                .iter()
                .rev()
                .take(8)
                .rev()
                .map(super::tool_card::render_tool_card),
        )
        .children(snap.pending_inputs.iter().map(|p| {
            let pid = p.id.clone();
            let tid_c = tid.clone();
            h_flex()
                .px_2p5()
                .py_1p5()
                .rounded_md()
                .justify_between()
                .bg(Palette::warning_bg())
                .border_1()
                .border_color(Palette::warning())
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::text())
                        .child(format!("[{:?} · {:?}] {}", p.kind, p.status, p.text)),
                )
                .child(
                    Button::new(format!("cancel-p-{}", p.id))
                        .label("Cancel")
                        .xsmall()
                        .ghost()
                        .on_click(cx.listener(move |this, _, _, _| {
                            this.bridge.send(UiCommand::CancelPending {
                                thread_id: tid_c.clone(),
                                pending_id: pid.clone(),
                            });
                        })),
                )
        }))
}
