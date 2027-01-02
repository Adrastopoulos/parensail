use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, PrInfo};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    create: bool,
    title: Option<String>,
    body: Option<String>,
    draft: bool,
) -> Result<()> {
    if create {
        let pr: PrInfo = client
            .call(ClientRequest::GitCreatePr {
                thread_id,
                title,
                body,
                draft,
            })
            .await?;
        println!("Created PR #{}: {} ({})", pr.number, pr.title, pr.url);
    } else {
        let pr: Option<PrInfo> = client
            .call(ClientRequest::GitPrStatus { thread_id })
            .await?;
        match pr {
            Some(p) => {
                println!(
                    "PR #{} [{}] {}\n  URL   : {}\n  Checks: {} passed · {} pending · {} failed ({} total)",
                    p.number,
                    if p.is_draft {
                        "DRAFT"
                    } else {
                        p.state.as_str()
                    },
                    p.title,
                    p.url,
                    p.checks.passed,
                    p.checks.pending,
                    p.checks.failed,
                    p.checks.total
                );
            }
            None => {
                println!("No open PR for this thread's branch. Use `trimarun pr <id> --create`.")
            }
        }
    }
    Ok(())
}
