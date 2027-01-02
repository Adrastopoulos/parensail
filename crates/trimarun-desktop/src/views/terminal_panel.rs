use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Input;
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::UiCommand;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_terminal_drawer(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let term_id = wb.state.terminal_info.as_ref().map(|t| t.id.clone());
    let cwd = wb
        .state
        .terminal_info
        .as_ref()
        .map(|t| t.cwd.clone())
        .unwrap_or_else(|| "worktree shell".to_string());
    let tail: String = wb
        .state
        .terminal_output
        .lines()
        .rev()
        .take(18)
        .collect::<Vec<_>>()
        .into_iter()
        .rev()
        .collect::<Vec<_>>()
        .join("\n");

    v_flex()
        .h(px(210.0))
        .w_full()
        .bg(Palette::bg())
        .border_t_1()
        .border_color(Palette::border_strong())
        .child(
            h_flex()
                .px_3()
                .py_1()
                .justify_between()
                .bg(Palette::surface())
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    div()
                        .text_xs()
                        .font_semibold()
                        .text_color(Palette::text())
                        .child(format!("Terminal · {cwd}")),
                )
                .child(
                    Button::new("term-close")
                        .label("Hide (⌘J)")
                        .xsmall()
                        .ghost()
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.state.terminal_open = false;
                            cx.notify();
                        })),
                ),
        )
        .child(
            v_flex()
                .id("term-out-scroll")
                .flex_1()
                .overflow_y_scroll()
                .p_2()
                .child(
                    div()
                        .text_xs()
                        .text_color(Palette::text())
                        .child(if tail.is_empty() {
                            "Shell ready.".to_string()
                        } else {
                            tail
                        }),
                ),
        )
        .child(
            h_flex()
                .px_2()
                .py_1p5()
                .gap_1p5()
                .border_t_1()
                .border_color(Palette::border())
                .child(Input::new(&wb.term_cmd_state).xsmall())
                .child(
                    Button::new("term-run")
                        .label("Run")
                        .xsmall()
                        .primary()
                        .on_click(cx.listener(move |this, _, window, cx| {
                            let cmd = this.term_cmd_state.read(cx).value().to_string();
                            if cmd.trim().is_empty() {
                                return;
                            }
                            this.term_cmd_state
                                .update(cx, |s, cx| s.set_value(String::new(), window, cx));
                            if let Some(ref id) = term_id {
                                this.bridge.send(UiCommand::TerminalWrite {
                                    terminal_id: id.clone(),
                                    data: format!("{cmd}\n"),
                                });
                            }
                        })),
                ),
        )
}
