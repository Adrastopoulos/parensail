use gpui::{ParentElement as _, Styled, div};
use gpui_component::StyledExt as _;
use gpui_component::{h_flex, v_flex};
use trimarun_protocol::{ToolCall, ToolStatus};

use crate::theme::{Palette, tool_glyph};

pub fn render_tool_card(tc: &ToolCall) -> gpui::Div {
    let status_color = match tc.status {
        ToolStatus::Running => Palette::accent(),
        ToolStatus::Completed => Palette::success(),
        ToolStatus::Failed => Palette::danger(),
        ToolStatus::Declined => Palette::warning(),
    };

    v_flex()
        .px_2p5()
        .py_1p5()
        .rounded_md()
        .bg(Palette::surface())
        .border_1()
        .border_color(Palette::border())
        .gap_0p5()
        .child(
            h_flex()
                .justify_between()
                .items_center()
                .child(
                    h_flex()
                        .gap_1p5()
                        .child(
                            div()
                                .text_xs()
                                .text_color(status_color)
                                .child(tool_glyph(tc.status)),
                        )
                        .child(
                            div()
                                .text_xs()
                                .font_semibold()
                                .text_color(Palette::text())
                                .child(tc.title.clone()),
                        ),
                )
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::text_muted())
                        .child(tc.name.clone()),
                ),
        )
        .children((!tc.output_summary.is_empty()).then(|| {
            div()
                .text_xs()
                .text_color(Palette::text_muted())
                .child(tc.output_summary.chars().take(180).collect::<String>())
        }))
}
