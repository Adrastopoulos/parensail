use ratatui::Frame;
use ratatui::layout::Rect;
use ratatui::style::{Color, Style};
use ratatui::widgets::Paragraph;

use crate::tui::state::TuiState;

pub fn draw_statusbar(frame: &mut Frame, area: Rect, state: &TuiState) {
    let gen_tag = state
        .symbolic
        .as_ref()
        .map(|s| format!("gen:{} · overlaps:{}", s.generation, s.overlaps.len()))
        .unwrap_or_else(|| "gen:0".to_string());
    let text = format!(" Trimarun | {gen_tag} | {}", state.status_line);
    let bar =
        Paragraph::new(text).style(Style::default().bg(Color::Rgb(20, 28, 42)).fg(Color::Gray));
    frame.render_widget(bar, area);
}
