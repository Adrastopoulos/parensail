use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, prelude::FluentBuilder as _, px, rgba,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::{PaletteMode, RightTab, UiCommand};
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_palette_overlay(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let mode = wb.state.palette_mode;
    let query = wb.palette_input_state.read(cx).value().to_string();
    let trimmed = query.trim().to_string();
    let lower = trimmed.to_ascii_lowercase();
    let is_scheme = trimmed.starts_with('(');
    let preview = wb.state.symbolic_eval_preview.clone();
    let selected_tid = wb.state.selected_thread_id();

    let matching_files: Vec<String> = wb
        .state
        .files
        .iter()
        .filter(|f| lower.is_empty() || f.to_ascii_lowercase().contains(&lower))
        .take(12)
        .cloned()
        .collect();

    let matching_threads: Vec<_> = wb
        .state
        .threads
        .iter()
        .filter(|t| {
            lower.is_empty()
                || t.title.to_ascii_lowercase().contains(&lower)
                || t.harness.as_str().contains(&lower)
        })
        .take(6)
        .cloned()
        .collect();

    let sym_cmds = wb
        .state
        .symbolic
        .as_ref()
        .map(|s| s.commands.clone())
        .unwrap_or_default();

    let items_list = if mode == PaletteMode::FilePicker {
        let tid_c = selected_tid.clone();
        v_flex()
            .id("palette-items")
            .flex_1()
            .overflow_y_scroll()
            .gap_1()
            .children(matching_files.into_iter().map(|path| {
                let p1 = path.clone();
                let p2 = path.clone();
                let tid = tid_c.clone();
                h_flex()
                    .px_2()
                    .py_1()
                    .rounded_sm()
                    .justify_between()
                    .bg(Palette::surface_elevated())
                    .child(div().text_xs().text_color(Palette::text()).child(path))
                    .child(
                        h_flex()
                            .gap_1()
                            .child(
                                Button::new(format!("fp-open-{p1}"))
                                    .label("Open")
                                    .xsmall()
                                    .ghost()
                                    .on_click(cx.listener(move |this, _, _, cx| {
                                        if let Some(ref t) = tid {
                                            this.bridge.send(UiCommand::ReadFile {
                                                thread_id: t.clone(),
                                                path: p1.clone(),
                                            });
                                        }
                                        this.state.palette_mode = PaletteMode::Closed;
                                        cx.notify();
                                    })),
                            )
                            .child(
                                Button::new(format!("fp-mention-{p2}"))
                                    .label("@mention")
                                    .xsmall()
                                    .outline()
                                    .on_click(cx.listener(move |this, _, window, cx| {
                                        let cur = this.composer_state.read(cx).value().to_string();
                                        let next = if cur.is_empty() {
                                            format!("@{p2} ")
                                        } else {
                                            format!("{cur} @{p2} ")
                                        };
                                        this.composer_state
                                            .update(cx, |s, cx| s.set_value(next, window, cx));
                                        this.state.palette_mode = PaletteMode::Closed;
                                        cx.notify();
                                    })),
                            ),
                    )
            }))
    } else {
        v_flex()
            .id("palette-items")
            .flex_1()
            .overflow_y_scroll()
            .gap_1()
            .children(
                sym_cmds
                    .into_iter()
                    .filter(|c| lower.is_empty() || c.name.to_ascii_lowercase().contains(&lower))
                    .map(|cmd| {
                        let name = cmd.name.clone();
                        h_flex()
                            .px_2()
                            .py_1()
                            .rounded_sm()
                            .justify_between()
                            .bg(Palette::symbolic_bg())
                            .child(
                                div()
                                    .text_xs()
                                    .text_color(Palette::text())
                                    .child(format!("λ {} — {}", cmd.name, cmd.doc)),
                            )
                            .child(
                                Button::new(format!("pal-cmd-{}", cmd.name))
                                    .label("Run")
                                    .xsmall()
                                    .primary()
                                    .on_click(cx.listener(move |this, _, _, _| {
                                        this.bridge.send(UiCommand::SymbolicRunCommand {
                                            name: name.clone(),
                                            arg: String::new(),
                                        });
                                    })),
                            )
                    }),
            )
            .children(matching_threads.into_iter().map(|t| {
                let tid = t.id.clone();
                h_flex()
                    .id(format!("pal-thr-{}", t.id))
                    .px_2()
                    .py_1()
                    .rounded_sm()
                    .justify_between()
                    .cursor_pointer()
                    .bg(Palette::surface_elevated())
                    .on_click(cx.listener(move |this, _, _, cx| {
                        this.bridge.send(UiCommand::SelectThread(tid.clone()));
                        this.state.palette_mode = PaletteMode::Closed;
                        cx.notify();
                    }))
                    .child(
                        div()
                            .text_xs()
                            .text_color(Palette::text())
                            .child(format!("Thread · {}", t.title)),
                    )
                    .child(
                        div()
                            .text_xs()
                            .text_color(Palette::harness_color(t.harness))
                            .child(t.harness.title()),
                    )
            }))
            .child(
                h_flex()
                    .gap_1p5()
                    .pt_1()
                    .child(
                        Button::new("pal-act-sym")
                            .label("Open Symbolic Inspector (⌘⇧S)")
                            .xsmall()
                            .outline()
                            .on_click(cx.listener(|this, _, _, cx| {
                                this.state.right_tab = RightTab::Symbolic;
                                this.state.palette_mode = PaletteMode::Closed;
                                this.bridge.send(UiCommand::SymbolicRefresh);
                                cx.notify();
                            })),
                    )
                    .child(
                        Button::new("pal-act-plg")
                            .label("Open Plugin Manager")
                            .xsmall()
                            .outline()
                            .on_click(cx.listener(|this, _, _, cx| {
                                this.state.right_tab = RightTab::Plugins;
                                this.state.palette_mode = PaletteMode::Closed;
                                this.bridge.send(UiCommand::PluginRefresh);
                                cx.notify();
                            })),
                    ),
            )
    };

    div()
        .absolute()
        .inset_0()
        .bg(rgba(0x00000099))
        .flex()
        .justify_center()
        .pt(px(72.0))
        .child(
            v_flex()
                .w(px(620.0))
                .max_h(px(480.0))
                .rounded_lg()
                .bg(Palette::surface())
                .border_1()
                .border_color(Palette::border_strong())
                .p_3()
                .gap_2()
                .child(
                    h_flex()
                        .justify_between()
                        .items_center()
                        .child(
                            div()
                                .text_xs()
                                .font_semibold()
                                .text_color(Palette::accent())
                                .child(if mode == PaletteMode::FilePicker {
                                    "Fuzzy File & @file Picker (⌘P)"
                                } else {
                                    "Command & Symbolic Scheme Palette (⌘K)"
                                }),
                        )
                        .child(
                            Button::new("pal-close")
                                .label("Esc")
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.palette_mode = PaletteMode::Closed;
                                    cx.notify();
                                })),
                        ),
                )
                .child(
                    h_flex()
                        .gap_1p5()
                        .child(Input::new(&wb.palette_input_state).xsmall())
                        .when(is_scheme, |el| {
                            let code = trimmed.clone();
                            el.child(
                                Button::new("pal-eval-run")
                                    .label("Eval Scheme")
                                    .xsmall()
                                    .primary()
                                    .on_click(cx.listener(move |this, _, _, _| {
                                        this.bridge.send(UiCommand::SymbolicEval {
                                            code: code.clone(),
                                            stage_only: false,
                                            exercise: None,
                                        });
                                    })),
                            )
                        }),
                )
                .when_some(preview, |el, p| {
                    el.child(
                        div()
                            .px_2p5()
                            .py_1p5()
                            .rounded_md()
                            .bg(Palette::symbolic_bg())
                            .border_1()
                            .border_color(Palette::symbolic())
                            .text_xs()
                            .text_color(Palette::text())
                            .child(format!("Preview: {p}")),
                    )
                })
                .child(items_list),
        )
}
