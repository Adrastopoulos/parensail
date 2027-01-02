use gpui::{Context, ParentElement as _, Styled, div, px, rgb, rgba};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_mobile_modal(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let Some(info) = wb.state.mobile_pairing.clone() else {
        return div();
    };

    let size = info.qr_size.max(1);
    let cell = px((188.0 / size as f32).clamp(3.0, 7.0));

    let mut qr_grid = v_flex().p_2().rounded_md().bg(rgb(0xffffff));
    for y in 0..size {
        let mut row = h_flex();
        for x in 0..size {
            let dark = info.qr_modules.get(y * size + x).copied().unwrap_or(false);
            row = row.child(div().w(cell).h(cell).bg(if dark {
                rgb(0x0b0f17)
            } else {
                rgb(0xffffff)
            }));
        }
        qr_grid = qr_grid.child(row);
    }

    div()
        .absolute()
        .inset_0()
        .bg(rgba(0x000000aa))
        .flex()
        .items_center()
        .justify_center()
        .child(
            v_flex()
                .w(px(420.0))
                .p_4()
                .gap_3()
                .rounded_lg()
                .bg(Palette::surface())
                .border_1()
                .border_color(Palette::border_strong())
                .child(
                    h_flex()
                        .justify_between()
                        .items_center()
                        .child(
                            div()
                                .text_sm()
                                .font_semibold()
                                .text_color(Palette::text())
                                .child("Pair Trimarun Mobile"),
                        )
                        .child(
                            Button::new("mob-close")
                                .label("Close")
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.show_pair_modal = false;
                                    cx.notify();
                                })),
                        ),
                )
                .child(div().flex().justify_center().child(qr_grid))
                .child(
                    div()
                        .p_2()
                        .rounded_md()
                        .bg(Palette::bg())
                        .text_xs()
                        .text_color(Palette::accent())
                        .child(info.url),
                )
                .child(
                    h_flex()
                        .justify_between()
                        .child(
                            div()
                                .text_xs()
                                .text_color(Palette::text_muted())
                                .child("256-bit capability token · LAN / Tailscale"),
                        )
                        .child(
                            Button::new("mob-rotate")
                                .label("Rotate Token")
                                .xsmall()
                                .outline()
                                .on_click(cx.listener(|this, _, _, _| {
                                    this.bridge.send(UiCommand::RequestMobilePairing {
                                        enable: true,
                                        rotate: true,
                                    });
                                })),
                        ),
                ),
        )
}
