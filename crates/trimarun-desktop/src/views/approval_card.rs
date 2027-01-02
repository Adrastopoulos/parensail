use gpui::{Context, ParentElement as _, Styled, div};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::{Sizable as _, h_flex, v_flex};
use trimarun_protocol::ApprovalRequest;

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_approval_card(ap: ApprovalRequest, cx: &mut Context<Workbench>) -> gpui::Div {
    let tid_ok = ap.thread_id.clone();
    let aid_ok = ap.id.clone();
    let tid_no = ap.thread_id.clone();
    let aid_no = ap.id.clone();

    v_flex()
        .mx_3()
        .mt_2()
        .p_3()
        .rounded_md()
        .bg(Palette::warning_bg())
        .border_1()
        .border_color(Palette::warning())
        .gap_1p5()
        .child(
            div()
                .text_xs()
                .font_semibold()
                .text_color(Palette::warning())
                .child(format!("Approval Required · {}", ap.title)),
        )
        .child(
            div()
                .text_xs()
                .text_color(Palette::text())
                .child(ap.detail.chars().take(320).collect::<String>()),
        )
        .child(
            h_flex()
                .gap_2()
                .child(
                    Button::new(format!("ap-ok-{}", ap.id))
                        .label("Allow Once")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener(move |this, _, _, _| {
                            this.bridge.send(UiCommand::ResolveApproval {
                                thread_id: tid_ok.clone(),
                                approval_id: aid_ok.clone(),
                                allow: true,
                            });
                        })),
                )
                .child(
                    Button::new(format!("ap-no-{}", ap.id))
                        .label("Decline")
                        .xsmall()
                        .danger()
                        .on_click(cx.listener(move |this, _, _, _| {
                            this.bridge.send(UiCommand::ResolveApproval {
                                thread_id: tid_no.clone(),
                                approval_id: aid_no.clone(),
                                allow: false,
                            });
                        })),
                ),
        )
}
