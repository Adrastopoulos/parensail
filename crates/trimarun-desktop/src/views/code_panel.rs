use gpui::{
    Context, InteractiveElement as _, ParentElement as _, StatefulInteractiveElement as _, Styled,
    div, prelude::FluentBuilder as _, px,
};
use gpui_component::StyledExt as _;
use gpui_component::button::{Button, ButtonVariants as _};
use gpui_component::input::Editor;
use gpui_component::{Sizable as _, h_flex, v_flex};

use crate::state::UiCommand;
use crate::syntax::highlight_file_lines;
use crate::theme::Palette;
use crate::views::Workbench;

pub fn render_code_panel(wb: &mut Workbench, cx: &mut Context<Workbench>) -> gpui::Div {
    let Some(path) = wb.state.open_file_path.clone() else {
        return v_flex()
            .flex_1()
            .items_center()
            .justify_center()
            .p_4()
            .child(
                div()
                    .text_xs()
                    .text_color(Palette::text_muted())
                    .child("Open any file from the Files tab or press ⌘P."),
            );
    };

    let edit_mode = wb.state.editor_edit_mode;
    let lines = if edit_mode {
        Vec::new()
    } else {
        highlight_file_lines(&path, &wb.state.open_file_content, 400)
    };

    v_flex()
        .flex_1()
        .min_h(px(0.0))
        .child(
            h_flex()
                .px_2p5()
                .py_1p5()
                .justify_between()
                .border_b_1()
                .border_color(Palette::border())
                .child(
                    div()
                        .text_xs()
                        .font_semibold()
                        .text_color(Palette::text())
                        .child(path.clone()),
                )
                .child(
                    h_flex()
                        .gap_1()
                        .child(
                            Button::new("code-edit-toggle")
                                .label(if edit_mode { "View" } else { "Edit" })
                                .xsmall()
                                .ghost()
                                .on_click(cx.listener(|this, _, _, cx| {
                                    this.state.editor_edit_mode = !this.state.editor_edit_mode;
                                    cx.notify();
                                })),
                        )
                        .when(edit_mode, |el| {
                            let path_save = path.clone();
                            el.child(
                                Button::new("code-save")
                                    .label("Save")
                                    .xsmall()
                                    .primary()
                                    .on_click(cx.listener(move |this, _, _, cx| {
                                        if let Some(tid) = this.state.selected_thread_id() {
                                            let content =
                                                this.editor_state.read(cx).value().to_string();
                                            this.state.open_file_content = content.clone();
                                            this.bridge.send(UiCommand::WriteFile {
                                                thread_id: tid,
                                                path: path_save.clone(),
                                                content,
                                            });
                                        }
                                    })),
                            )
                        }),
                ),
        )
        .when(edit_mode, |el| {
            el.child(div().flex_1().p_2().child(Editor::new(&wb.editor_state)))
        })
        .when(!edit_mode, |el| {
            el.child(
                v_flex()
                    .id("code-view-scroll")
                    .flex_1()
                    .overflow_y_scroll()
                    .p_2()
                    .bg(Palette::bg())
                    .children(lines.into_iter().map(|(ln, styled)| {
                        h_flex()
                            .gap_2()
                            .child(
                                div()
                                    .w(px(34.0))
                                    .text_xs()
                                    .text_color(Palette::text_muted())
                                    .child(ln.to_string()),
                            )
                            .child(div().text_xs().child(styled))
                    })),
            )
        })
}
