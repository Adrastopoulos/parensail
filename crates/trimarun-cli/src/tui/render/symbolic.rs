use ratatui::Frame;
use ratatui::layout::Rect;
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, Borders, Paragraph, Wrap};

use crate::tui::state::{PaneFocus, TuiState};

pub fn draw_symbolic(frame: &mut Frame, area: Rect, state: &TuiState) {
    let mut lines = Vec::new();
    if let Some(ref sym) = state.symbolic {
        lines.push(Line::from(Span::styled(
            format!(
                "Generation {} · {} cmds · {} hooks · {} tools",
                sym.generation,
                sym.commands.len(),
                sym.hooks.len(),
                sym.tools.len()
            ),
            Style::default()
                .fg(Color::Cyan)
                .add_modifier(Modifier::BOLD),
        )));
        if !sym.overlaps.is_empty() {
            lines.push(Line::from(Span::styled(
                format!("! {} cross-worktree file overlaps:", sym.overlaps.len()),
                Style::default().fg(Color::Yellow),
            )));
            for ov in &sym.overlaps {
                lines.push(Line::from(format!(
                    "  {} <-> {} : {}",
                    ov.thread_a, ov.thread_b, ov.path
                )));
            }
        }
        lines.push(Line::from(""));
        lines.push(Line::from(Span::styled(
            format!("Derived Datalog Facts ({}):", sym.derived_facts.len()),
            Style::default().fg(Color::Green),
        )));
        for f in sym.derived_facts.iter().take(40) {
            lines.push(Line::from(format!(
                "  ({} {})",
                f.relation,
                f.args.join(" ")
            )));
        }
    } else {
        lines.push(Line::from("Loading symbolic engine state..."));
    }

    let border_color = if state.focus == PaneFocus::Symbolic {
        Color::Cyan
    } else {
        Color::DarkGray
    };
    let widget = Paragraph::new(lines).wrap(Wrap { trim: false }).block(
        Block::default()
            .title(" Symbolic & Datalog Inspector ")
            .borders(Borders::ALL)
            .border_style(Style::default().fg(border_color)),
    );
    frame.render_widget(widget, area);
}
