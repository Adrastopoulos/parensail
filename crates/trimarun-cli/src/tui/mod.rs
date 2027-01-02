pub mod input;
pub mod render;
pub mod state;

use std::io;
use std::time::Duration;

use anyhow::Result;
use crossterm::event::{self, Event};
use crossterm::execute;
use crossterm::terminal::{
    EnterAlternateScreen, LeaveAlternateScreen, disable_raw_mode, enable_raw_mode,
};
use ratatui::Terminal;
use ratatui::backend::CrosstermBackend;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, Thread};

use self::state::{TuiState, apply_event, refresh_selected};

pub async fn run_tui(client: DaemonClient, initial_dir: Option<String>) -> Result<()> {
    let _ = client
        .call_raw(ClientRequest::Subscribe { thread_id: None })
        .await?;
    let mut events_rx = client.subscribe_events();

    let mut state = TuiState::new();
    state.threads = client.call(ClientRequest::ListThreads).await?;

    if state.threads.is_empty() {
        let cwd = initial_dir.unwrap_or_else(|| {
            std::env::current_dir()
                .map(|p| p.to_string_lossy().into_owned())
                .unwrap_or_else(|_| ".".to_string())
        });
        let created: Thread = client
            .call(ClientRequest::CreateThread {
                root_path: cwd,
                title: None,
                harness: None,
                model: None,
                effort: None,
                mode: None,
                create_worktree: false,
                branch_name: None,
            })
            .await?;
        state.threads.push(created);
    }

    refresh_selected(&client, &mut state).await;

    enable_raw_mode()?;
    let mut stdout = io::stdout();
    execute!(stdout, EnterAlternateScreen)?;
    let backend = CrosstermBackend::new(stdout);
    let mut terminal = Terminal::new(backend)?;

    let res = run_event_loop(&mut terminal, &client, &mut events_rx, &mut state).await;

    disable_raw_mode()?;
    execute!(terminal.backend_mut(), LeaveAlternateScreen)?;
    terminal.show_cursor()?;
    res
}

async fn run_event_loop(
    terminal: &mut Terminal<CrosstermBackend<io::Stdout>>,
    client: &DaemonClient,
    events_rx: &mut tokio::sync::broadcast::Receiver<trimarun_protocol::DaemonEvent>,
    state: &mut TuiState,
) -> Result<()> {
    loop {
        while let Ok(ev) = events_rx.try_recv() {
            apply_event(state, ev);
        }
        terminal.draw(|frame| render::draw_ui(frame, state))?;

        if event::poll(Duration::from_millis(40))?
            && let Event::Key(key) = event::read()?
            && input::handle_key(client, state, key).await?
        {
            return Ok(());
        }
    }
}
