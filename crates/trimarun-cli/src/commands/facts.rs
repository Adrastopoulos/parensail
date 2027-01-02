use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, FactTuple, FileOverlapAlert};

use crate::cli::FactsCmd;

pub async fn run(client: &DaemonClient, action: FactsCmd) -> Result<()> {
    match action {
        FactsCmd::List => {
            let facts: Vec<FactTuple> = client
                .call(ClientRequest::FactsQuery {
                    relation: None,
                    pattern: Vec::new(),
                })
                .await?;
            for f in facts {
                println!("({} {})", f.relation, f.args.join(" "));
            }
        }
        FactsCmd::Query { relation, pattern } => {
            let facts: Vec<FactTuple> = client
                .call(ClientRequest::FactsQuery {
                    relation: Some(relation),
                    pattern,
                })
                .await?;
            for f in facts {
                println!("({} {})", f.relation, f.args.join(" "));
            }
        }
        FactsCmd::Assert { relation, args } => {
            client
                .call_raw(ClientRequest::FactsAssert { relation, args })
                .await?;
            println!("Fact asserted.");
        }
        FactsCmd::Retract { relation, args } => {
            client
                .call_raw(ClientRequest::FactsRetract { relation, args })
                .await?;
            println!("Fact retracted.");
        }
        FactsCmd::Overlaps => {
            let overlaps: Vec<FileOverlapAlert> = client.call(ClientRequest::FactsOverlaps).await?;
            if overlaps.is_empty() {
                println!("No cross-worktree file overlaps detected.");
            } else {
                for ov in overlaps {
                    println!(
                        "OVERLAP  {}  <->  {}  : {}",
                        ov.thread_a, ov.thread_b, ov.path
                    );
                }
            }
        }
    }
    Ok(())
}
