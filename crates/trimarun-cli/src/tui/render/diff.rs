use ratatui::Frame;
use ratatui::layout::Rect;
use ratatui::style::{Color, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, Borders, Paragraph, Wrap};

use crate::tui::state::{PaneFocus, TuiState};

pub fn draw_diff(frame: &mut Frame, area: Rect, state: &TuiState) {
    let mut lines = Vec::new();
    if let Some(ref diff) = state.diff {
        let combined = format!("{}\n{}", diff.staged_patch, diff.patch);
        for raw in combined.lines().take(200) {
            let color = if raw.starts_with('+') && !raw.starts_with("+++") {
                Color::Green
            } else if raw.starts_with('-') && !raw.starts_with("---") {
                Color::Red
            } else if raw.starts_with("@@") {
                Color::Cyan
            } else {
                Color::Gray
            };
            lines.push(Line::from(Span::styled(
                raw.to_string(),
                Style::default().fg(color),
            )));
        }
    }
    if lines.is_empty() {
        lines.push(Line::from(Span::styled(
            "Clean working tree in this scope.",
            Style::default().fg(Color::DarkGray),
        )));
    }

    let border_color = if state.focus == PaneFocus::Diff {
        Color::Cyan
    } else {
        Color::DarkGray
    };
    let widget = Paragraph::new(lines).wrap(Wrap { trim: false }).block(
        Block::default()
            .title(format!(
                " Diff [{}] (Ctrl+R cycle) ",
                state.diff_scope.label()
            ))
            .borders(Borders::ALL)
            .border_style(Style::default().fg(border_color)),
    );
    frame.render_widget(widget, area);
}
