pub mod chat;
pub mod diff;
pub mod sidebar;
pub mod statusbar;
pub mod symbolic;

use ratatui::Frame;
use ratatui::layout::{Constraint, Direction, Layout};

use super::state::{RightPane, TuiState};

pub fn draw_ui(frame: &mut Frame, state: &TuiState) {
    let vertical = Layout::default()
        .direction(Direction::Vertical)
        .constraints([Constraint::Min(5), Constraint::Length(1)])
        .split(frame.area());

    let columns = match state.right_pane {
        RightPane::Hidden => Layout::default()
            .direction(Direction::Horizontal)
            .constraints([Constraint::Length(28), Constraint::Min(40)])
            .split(vertical[0]),
        RightPane::Diff | RightPane::Symbolic => Layout::default()
            .direction(Direction::Horizontal)
            .constraints([
                Constraint::Length(26),
                Constraint::Percentage(46),
                Constraint::Percentage(34),
            ])
            .split(vertical[0]),
    };

    sidebar::draw_sidebar(frame, columns[0], state);
    chat::draw_chat(frame, columns[1], state);
    if columns.len() > 2 {
        match state.right_pane {
            RightPane::Diff => diff::draw_diff(frame, columns[2], state),
            RightPane::Symbolic => symbolic::draw_symbolic(frame, columns[2], state),
            RightPane::Hidden => {}
        }
    }
    statusbar::draw_statusbar(frame, vertical[1], state);
}
