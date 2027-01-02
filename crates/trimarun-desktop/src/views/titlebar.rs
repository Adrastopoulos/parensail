use gpui::{
    Context, InteractiveElement as _, ParentElement as _, Styled, Window, div,
    prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::{Sizable as _, h_flex};
use trimarun_protocol::{HarnessId, PermissionMode};

use crate::state::{PaletteMode, RightTab, UiCommand};
use crate::theme::{Palette, harness_badge, quota_glyph};
use crate::views::Workbench;

pub fn render_titlebar(
    wb: &mut Workbench,
    _window: &mut Window,
    cx: &mut Context<Workbench>,
) -> gpui::Div {
    let active_thread = wb.state.snapshot.as_ref().map(|s| s.thread.clone());
    let overlap_count = wb
        .state
        .symbolic
        .as_ref()
        .map(|s| s.overlaps.len())
        .unwrap_or(0);
    let first_quota = wb.state.quotas.first().cloned();

    h_flex()
        .w_full()
        .h(px(44.0))
        .px_3()
        .items_center()
        .justify_between()
        .bg(Palette::surface())
        .border_b_1()
        .border_color(Palette::border())
        .child(
            h_flex()
                .gap_2()
                .items_center()
                .child(
                    div()
                        .text_sm()
                        .font_semibold()
                        .text_color(Palette::text())
                        .child("Trimarun"),
                )
                .when_some(active_thread.as_ref(), |el, t| {
                    let tid = t.id.clone();
                    let cur_h = t.harness;
                    let cur_m = t.mode;
                    el.child(div().h(px(16.0)).w(px(1.0)).bg(Palette::border()))
                        .child(
                            h_flex()
                                .gap_1()
                                .children(HarnessId::all().into_iter().map(|h| {
                                    let tid_c = tid.clone();
                                    let active = h == cur_h;
                                    Button::new(format!("tb-h-{}", h.as_str()))
                                        .label(format!("{} {}", harness_badge(h), h.title()))
                                        .xsmall()
                                        .when(active, |b| b.primary())
                                        .when(!active, |b| b.ghost())
                                        .on_click(cx.listener(move |this, _, _, _| {
                                            this.bridge.send(UiCommand::SwitchHarness {
                                                thread_id: tid_c.clone(),
                                                harness: h,
                                            });
                                        }))
                                })),
                        )
                        .child(div().h(px(16.0)).w(px(1.0)).bg(Palette::border()))
                        .child(
                            h_flex().gap_1().children(
                                [
                                    PermissionMode::Ask,
                                    PermissionMode::Workspace,
                                    PermissionMode::Symbolic,
                                    PermissionMode::Auto,
                                ]
                                .into_iter()
                                .map(|m| {
                                    let tid_c = tid.clone();
                                    let active = m == cur_m;
                                    Button::new(format!("tb-mode-{}", m.as_str()))
                                        .label(m.label())
                                        .xsmall()
                                        .when(active, |b| b.primary())
                                        .when(!active, |b| b.ghost())
                                        .on_click(cx.listener(move |this, _, _, _| {
                                            this.bridge.send(UiCommand::SetMode {
                                                thread_id: tid_c.clone(),
                                                mode: m,
                                            });
                                        }))
                                }),
                            ),
                        )
                }),
        )
        .child(
            h_flex()
                .gap_1p5()
                .items_center()
                .when(overlap_count > 0, |el| {
                    el.child(
                        div()
                            .px_2()
                            .py_0p5()
                            .rounded_md()
                            .bg(Palette::warning_bg())
                            .border_1()
                            .border_color(Palette::warning())
                            .text_xs()
                            .text_color(Palette::warning())
                            .cursor_pointer()
                            .on_mouse_down(
                                gpui::MouseButton::Left,
                                cx.listener(|this, _, _, cx| {
                                    this.state.right_tab = RightTab::Symbolic;
                                    this.bridge.send(UiCommand::SymbolicRefresh);
                                    cx.notify();
                                }),
                            )
                            .child(format!("! {overlap_count} Overlap")),
                    )
                })
                .when_some(first_quota, |el, q| {
                    let color = Palette::quota_color(q.state);
                    let rem = q
                        .remaining_requests
                        .map(|r| format!("{r} req"))
                        .unwrap_or_else(|| q.state.as_str().to_string());
                    el.child(
                        div()
                            .px_2()
                            .py_0p5()
                            .rounded_md()
                            .bg(Palette::surface_elevated())
                            .border_1()
                            .border_color(Palette::border())
                            .text_xs()
                            .text_color(color)
                            .child(format!("{} {} · {rem}", quota_glyph(q.state), q.provider)),
                    )
                })
                .child(
                    Button::new("tb-palette")
                        .label("⌘K Palette")
                        .xsmall()
                        .ghost()
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.palette_mode = PaletteMode::CommandAndEval;
                            cx.notify();
                        })),
                )
                .child(
                    Button::new("tb-split")
                        .label(if wb.state.split_threads {
                            "Split ✓"
                        } else {
                            "Split"
                        })
                        .xsmall()
                        .when(wb.state.split_threads, |b| b.primary())
                        .when(!wb.state.split_threads, |b| b.ghost())
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.split_threads = !this.state.split_threads;
                            cx.notify();
                        })),
                )
                .child(
                    Button::new("tb-term")
                        .label("Terminal")
                        .xsmall()
                        .when(wb.state.terminal_open, |b| b.primary())
                        .when(!wb.state.terminal_open, |b| b.ghost())
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.terminal_open = !this.state.terminal_open;
                            if this.state.terminal_open
                                && let Some(tid) = this.state.selected_thread_id()
                            {
                                this.bridge.send(UiCommand::TerminalEnsure(tid));
                            }
                            cx.notify();
                        })),
                )
                .child(
                    Button::new("tb-mobile")
                        .label("Pair Mobile")
                        .xsmall()
                        .outline()
                        .on_click(cx.listener(|this, _, _, _| {
                            this.bridge.send(UiCommand::RequestMobilePairing {
                                enable: true,
                                rotate: false,
                            });
                        })),
                ),
        )
}
