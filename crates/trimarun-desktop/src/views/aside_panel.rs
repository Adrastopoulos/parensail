use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::AsideStatus;

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_aside_panel(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let asides = wb
        .state
        .snapshot
        .as_ref()
        .map(|s| s.asides.clone())
        .unwrap_or_default();

    v_flex()
        .flex_1()
        .p_2p5()
        .gap_2()
        .child(
            div()
                .text_xs()
                .text_color(Palette::text_muted())
                .child("Read-only side questions run concurrently without cancelling or polluting the active turn."),
        )
        .child(
            h_flex()
                .gap_1p5()
                .child(Input::new(&wb.aside_input_state).xsmall())
                .child(
                    Button::new("aside-ask")
                        .label("Ask")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener(|this, _, window, cx| {
                            let q = this.aside_input_state.read(cx).value().trim().to_string();
                            if q.is_empty() {
                                return;
                            }
                            if let Some(tid) = this.state.selected_thread_id() {
                                this.aside_input_state
                                    .update(cx, |s, cx| s.set_value(String::new(), window, cx));
                                this.bridge.send(UiCommand::AskAside {
                                    thread_id: tid,
                                    question: q,
                                });
                            }
                        })),
                ),
        )
        .child(
            v_flex()
                .id("aside-list")
                .flex_1()
                .overflow_y_scroll()
                .gap_2()
                .children(asides.into_iter().rev().map(|a| {
                    let body = match a.status {
                        AsideStatus::Running => "Thinking...".to_string(),
                        AsideStatus::Error => format!("Error: {}", a.error.unwrap_or_default()),
                        AsideStatus::Complete => a.answer,
                    };
                    v_flex()
                        .p_2p5()
                        .rounded_md()
                        .bg(Palette::surface_elevated())
                        .border_1()
                        .border_color(Palette::border())
                        .gap_1()
                        .child(
                            div()
                                .text_xs()
                                .font_semibold()
                                .text_color(Palette::warning())
                                .child(format!("Q ({}) · {}", a.harness.title(), a.question)),
                        )
                        .child(div().text_xs().text_color(Palette::text()).child(body))
                })),
        )
}
