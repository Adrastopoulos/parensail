use gpui::{Context, ParentElement as _, Styled, div, prelude::FluentBuilder as _};
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Textarea;
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::{MidTurnAction, Thread, ThreadStatus};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_composer(
    wb: &mut Workbench,
    thread: &Thread,
    cx: &mut Context<Workbench>,
) -> gpui::Div {
    let running = matches!(
        thread.status,
        ThreadStatus::Running | ThreadStatus::WaitingApproval
    );
    let tid = thread.id.clone();

    v_flex()
        .p_2p5()
        .gap_2()
        .bg(Palette::surface())
        .border_t_1()
        .border_color(Palette::border())
        .child(Textarea::new(&wb.composer_state))
        .child(
            h_flex()
                .justify_between()
                .items_center()
                .child(
                    h_flex()
                        .gap_1p5()
                        .when(running, |el| {
                            let tid_stop = tid.clone();
                            el.child(
                                Button::new("cmp-stop")
                                    .label("Stop (Esc)")
                                    .xsmall()
                                    .danger()
                                    .on_click(cx.listener(move |this, _, _, _| {
                                        this.bridge.send(UiCommand::StopTurn(tid_stop.clone()));
                                    })),
                            )
                            .child(
                                Button::new("cmp-steer")
                                    .label("Steer (⌘⇧↵)")
                                    .xsmall()
                                    .outline()
                                    .on_click(cx.listener(|this, _, window, cx| {
                                        this.dispatch_composer(
                                            MidTurnAction::Steer,
                                            false,
                                            window,
                                            cx,
                                        );
                                    })),
                            )
                        })
                        .child(
                            Button::new("cmp-btw")
                                .label("Aside (⌘B)")
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener(|this, _, window, cx| {
                                    this.dispatch_composer(MidTurnAction::Send, true, window, cx);
                                })),
                        ),
                )
                .child(
                    h_flex()
                        .gap_1p5()
                        .items_center()
                        .child(
                            div()
                                .text_xs()
                                .text_color(Palette::text_muted())
                                .child("⌘↵ Send · ⌥↵ Queue"),
                        )
                        .child(
                            Button::new("cmp-send")
                                .label(if running { "Queue" } else { "Send" })
                                .xsmall()
                                .primary()
                                .on_click(cx.listener(move |this, _, window, cx| {
                                    let action = if running {
                                        MidTurnAction::Queue
                                    } else {
                                        MidTurnAction::Send
                                    };
                                    this.dispatch_composer(action, false, window, cx);
                                })),
                        ),
                ),
        )
}
