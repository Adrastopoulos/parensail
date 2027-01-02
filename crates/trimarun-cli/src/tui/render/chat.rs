use ratatui::Frame;
use ratatui::layout::{Constraint, Direction, Layout, Rect};
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, Borders, Paragraph, Wrap};
use trimarun_protocol::{ApprovalStatus, MessageRole};

use crate::tui::state::{PaneFocus, TuiState};

pub fn draw_chat(frame: &mut Frame, area: Rect, state: &TuiState) {
    let chunks = Layout::default()
        .direction(Direction::Vertical)
        .constraints([Constraint::Min(6), Constraint::Length(4)])
        .split(area);

    let mut lines: Vec<Line> = Vec::new();
    let title = if let Some(ref snap) = state.snapshot {
        for ap in snap
            .approvals
            .iter()
            .filter(|a| a.status == ApprovalStatus::Pending)
        {
            lines.push(Line::from(Span::styled(
                format!(
                    "[APPROVAL] {} — press `y` to allow or `n` to decline",
                    ap.title
                ),
                Style::default()
                    .fg(Color::Yellow)
                    .add_modifier(Modifier::BOLD),
            )));
        }
        for msg in &snap.messages {
            let (who, color) = match msg.role {
                MessageRole::User => ("You".to_string(), Color::Cyan),
                MessageRole::Handoff => ("Handoff".to_string(), Color::Magenta),
                _ => (
                    msg.harness
                        .map(|h| h.title().to_string())
                        .unwrap_or_else(|| "Assistant".to_string()),
                    Color::Green,
                ),
            };
            lines.push(Line::from(Span::styled(
                who,
                Style::default().fg(color).add_modifier(Modifier::BOLD),
            )));
            for body_line in msg.content.lines() {
                lines.push(Line::from(body_line.to_string()));
            }
            lines.push(Line::from(""));
        }
        for p in &snap.pending_inputs {
            lines.push(Line::from(Span::styled(
                format!("[{:?} · {:?}] {}", p.kind, p.status, p.text),
                Style::default().fg(Color::Yellow),
            )));
        }
        format!(
            " {} · {} ({}) · {} ",
            snap.thread.title,
            snap.thread.harness.title(),
            snap.thread.model,
            snap.thread.mode.label()
        )
    } else {
        " Trimarun ".to_string()
    };

    let history = Paragraph::new(lines)
        .wrap(Wrap { trim: false })
        .scroll((state.scroll_offset, 0))
        .block(Block::default().title(title).borders(Borders::ALL));
    frame.render_widget(history, chunks[0]);

    let border_color = if state.focus == PaneFocus::Composer {
        Color::Cyan
    } else {
        Color::DarkGray
    };
    let composer = Paragraph::new(state.input.as_str())
        .wrap(Wrap { trim: false })
        .block(
            Block::default()
                .title(" Prompt · `(expr)` Scheme eval · `btw ` aside ")
                .borders(Borders::ALL)
                .border_style(Style::default().fg(border_color)),
        );
    frame.render_widget(composer, chunks[1]);
}
