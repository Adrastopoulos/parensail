use anyhow::{Result, anyhow};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{AsideEntry, AsideStatus, ClientRequest, DaemonEvent, HarnessId};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    question: String,
    harness: Option<String>,
) -> Result<()> {
    let h = harness
        .as_deref()
        .map(|s| HarnessId::parse(s).ok_or_else(|| anyhow!("unknown harness: {s}")))
        .transpose()?;
    client
        .call_raw(ClientRequest::Subscribe {
            thread_id: Some(thread_id.clone()),
        })
        .await?;
    let mut rx = client.subscribe_events();
    let aside: AsideEntry = client
        .call(ClientRequest::AskAside {
            thread_id,
            question,
            harness: h,
            model: None,
        })
        .await?;

    while let Ok(ev) = rx.recv().await {
        if let DaemonEvent::AsideUpdated { aside: updated } = ev
            && updated.id == aside.id
            && updated.status != AsideStatus::Running
        {
            if let Some(err) = updated.error {
                return Err(anyhow!("aside failed: {err}"));
            }
            println!("{}", updated.answer);
            break;
        }
    }
    Ok(())
}
