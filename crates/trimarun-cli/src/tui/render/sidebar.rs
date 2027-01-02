use ratatui::Frame;
use ratatui::layout::Rect;
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, Borders, List, ListItem};
use trimarun_protocol::ThreadStatus;

use crate::tui::state::{PaneFocus, TuiState};

pub fn draw_sidebar(frame: &mut Frame, area: Rect, state: &TuiState) {
    let items: Vec<ListItem> = state
        .threads
        .iter()
        .enumerate()
        .map(|(i, t)| {
            let dot = match t.status {
                ThreadStatus::Running => ("●", Color::Green),
                ThreadStatus::WaitingApproval => ("●", Color::Yellow),
                ThreadStatus::Error => ("●", Color::Red),
                ThreadStatus::Idle => ("○", Color::DarkGray),
            };
            let style = if i == state.selected_idx {
                Style::default()
                    .bg(Color::Rgb(30, 46, 70))
                    .fg(Color::White)
                    .add_modifier(Modifier::BOLD)
            } else {
                Style::default().fg(Color::Gray)
            };
            ListItem::new(vec![
                Line::from(vec![
                    Span::styled(format!("{} ", dot.0), Style::default().fg(dot.1)),
                    Span::styled(t.title.clone(), style),
                ]),
                Line::from(Span::styled(
                    format!(
                        "  {} · {} · {}",
                        t.harness.as_str(),
                        t.mode.as_str(),
                        t.branch.as_deref().unwrap_or("dir")
                    ),
                    Style::default().fg(Color::DarkGray),
                )),
            ])
        })
        .collect();

    let border_color = if state.focus == PaneFocus::Threads {
        Color::Cyan
    } else {
        Color::DarkGray
    };
    let list = List::new(items).block(
        Block::default()
            .title(" Threads ")
            .borders(Borders::ALL)
            .border_style(Style::default().fg(border_color)),
    );
    frame.render_widget(list, area);
}
