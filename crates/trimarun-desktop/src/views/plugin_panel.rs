use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_plugin_panel(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let plugins = wb.state.plugins.clone();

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
                        .text_color(Palette::text())
                        .child(format!("WebAssembly Plugins ({})", plugins.len())),
                )
                .child(
                    Button::new("plg-reload-all")
                        .label("Hot Reload All")
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(|this, _, _, _| {
                            this.bridge.send(UiCommand::PluginReload(None));
                        })),
                ),
        )
        .child(
            v_flex()
                .id("plugins-scroll")
                .flex_1()
                .overflow_y_scroll()
                .gap_2()
                .when(plugins.is_empty(), |el| {
                    el.child(
                        div()
                            .p_3()
                            .rounded_md()
                            .bg(Palette::surface_elevated())
                            .border_1()
                            .border_color(Palette::border())
                            .text_xs()
                            .text_color(Palette::text_muted())
                            .child("No Wasm plugins installed in ~/.config/trimarun/plugins/. Run `trimarun plugin install <dir>` to load a capability-gated plugin."),
                    )
                })
                .children(plugins.into_iter().map(|p| {
                    let pname_toggle = p.name.clone();
                    let pname_reload = p.name.clone();
                    let next_enabled = !p.enabled;
                    let caps: Vec<&str> = p.capabilities.iter().map(|c| c.as_str()).collect();

                    v_flex()
                        .p_2p5()
                        .rounded_md()
                        .bg(Palette::surface_elevated())
                        .border_1()
                        .border_color(if p.enabled {
                            Palette::border_strong()
                        } else {
                            Palette::border()
                        })
                        .gap_1()
                        .child(
                            h_flex()
                                .justify_between()
                                .items_center()
                                .child(
                                    div()
                                        .text_xs()
                                        .font_semibold()
                                        .text_color(Palette::text())
                                        .child(format!("{} v{}", p.name, p.version)),
                                )
                                .child(
                                    h_flex()
                                        .gap_1()
                                        .child(
                                            Button::new(format!("plg-rel-{}", p.name))
                                                .label("Reload")
                                                .xsmall()
                                                .ghost()
                                                .on_click(cx.listener(move |this, _, _, _| {
                                                    this.bridge.send(UiCommand::PluginReload(Some(
                                                        pname_reload.clone(),
                                                    )));
                                                })),
                                        )
                                        .child(
                                            Button::new(format!("plg-tog-{}", p.name))
                                                .label(if p.enabled { "Disable" } else { "Enable" })
                                                .xsmall()
                                                .outline()
                                                .on_click(cx.listener(move |this, _, _, _| {
                                                    this.bridge.send(UiCommand::PluginSetEnabled {
                                                        name: pname_toggle.clone(),
                                                        enabled: next_enabled,
                                                    });
                                                })),
                                        ),
                                ),
                        )
                        .child(
                            div()
                                .text_xs()
                                .text_color(Palette::text_muted())
                                .child(p.description.clone()),
                        )
                        .child(
                            div()
                                .text_xs()
                                .text_color(Palette::accent())
                                .child(format!("Capabilities: [{}]", caps.join(", "))),
                        )
                        .when_some(p.status_widget, |el, w| {
                            el.child(
                                div()
                                    .text_xs()
                                    .text_color(Palette::success())
                                    .child(format!("Widget · {}: {}", w.label, w.value)),
                            )
                        })
                })),
        )
}
