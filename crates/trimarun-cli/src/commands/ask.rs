use std::io::Write;

use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, DaemonEvent, MidTurnAction};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    prompt: String,
    steer: bool,
    queue: bool,
) -> Result<()> {
    let action = if steer {
        MidTurnAction::Steer
    } else if queue {
        MidTurnAction::Queue
    } else {
        MidTurnAction::Send
    };

    client
        .call_raw(ClientRequest::Subscribe {
            thread_id: Some(thread_id.clone()),
        })
        .await?;
    let mut rx = client.subscribe_events();

    let res = client
        .call_raw(ClientRequest::SendMessage {
            thread_id: thread_id.clone(),
            text: prompt,
            action,
        })
        .await?;
    if !res["pending"].is_null() {
        println!(
            "Dispatched ({:?}): {}",
            action,
            res["pending"]["id"].as_str().unwrap_or("")
        );
        return Ok(());
    }

    while let Ok(ev) = rx.recv().await {
        match ev {
            DaemonEvent::MessageDelta { delta, .. } => {
                print!("{delta}");
                let _ = std::io::stdout().flush();
            }
            DaemonEvent::ApprovalCreated { approval } => {
                eprintln!(
                    "\n[approval required] {} ({}) — approve in Trimarun Desktop, TUI, or Mobile",
                    approval.title, approval.id
                );
            }
            DaemonEvent::ThreadUpdated { thread }
                if thread.id == thread_id
                    && matches!(
                        thread.status,
                        trimarun_protocol::ThreadStatus::Idle
                            | trimarun_protocol::ThreadStatus::Error
                    ) =>
            {
                println!();
                break;
            }
            _ => {}
        }
    }
    Ok(())
}
