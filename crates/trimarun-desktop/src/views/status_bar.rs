use gpui::{Context, ParentElement as _, Styled, div, px};
use gpui_component::h_flex;

use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_status_bar(wb: &Workbench, _cx: &mut Context<Workbench>) -> gpui::Div {
    let sym_gen = wb
        .state
        .symbolic
        .as_ref()
        .map(|s| s.generation)
        .unwrap_or(0);
    let plugin_count = wb.state.plugins.iter().filter(|p| p.enabled).count();
    let scope_label = wb.state.diff_scope.label();

    let (msg_text, msg_color) = if let Some(ref err) = wb.state.error_banner {
        (format!("Error: {err}"), Palette::danger())
    } else if let Some(ref st) = wb.state.status_banner {
        (st.clone(), Palette::text_muted())
    } else {
        ("Ready".to_string(), Palette::text_muted())
    };

    h_flex()
        .w_full()
        .h(px(26.0))
        .px_3()
        .items_center()
        .justify_between()
        .bg(Palette::surface())
        .border_t_1()
        .border_color(Palette::border())
        .child(
            h_flex()
                .gap_3()
                .child(div().text_xs().text_color(msg_color).child(msg_text))
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::symbolic())
                        .child(format!("λ gen {sym_gen}")),
                )
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::accent())
                        .child(format!("{plugin_count} plugins")),
                )
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::text_muted())
                        .child(format!("Diff: {scope_label}")),
                ),
        )
        .child(
            div()
                .text_xs()
                .text_color(Palette::text_muted())
                .child("⌘K Palette · ⌘P Files · ⌘\\ Split · ⌘⇧D Scope · ⌘J Term · ⌘⇧S Symbolic"),
        )
}
