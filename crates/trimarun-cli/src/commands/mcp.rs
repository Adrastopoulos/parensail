use anyhow::Result;
use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::ClientRequest;

use crate::cli::McpCmd;

pub async fn run(client: &DaemonClient, action: McpCmd) -> Result<()> {
    match action {
        McpCmd::Tools => {
            let tools = client.call_raw(ClientRequest::McpToolsList).await?;
            println!("{}", serde_json::to_string_pretty(&tools)?);
        }
        McpCmd::Call { name, arguments } => {
            let parsed: Value = serde_json::from_str(&arguments)?;
            let res = client
                .call_raw(ClientRequest::McpToolCall {
                    name,
                    arguments: parsed,
                })
                .await?;
            println!("{}", res["output"].as_str().unwrap_or(""));
        }
        McpCmd::Stdio => run_stdio_bridge(client).await?,
    }
    Ok(())
}

async fn run_stdio_bridge(client: &DaemonClient) -> Result<()> {
    let mut lines = BufReader::new(tokio::io::stdin()).lines();
    let mut stdout = tokio::io::stdout();

    while let Some(line) = lines.next_line().await? {
        if line.trim().is_empty() {
            continue;
        }
        let Ok(req) = serde_json::from_str::<Value>(&line) else {
            continue;
        };
        let id = req.get("id").cloned().unwrap_or(Value::Null);
        let method = req.get("method").and_then(Value::as_str).unwrap_or("");
        let params = req.get("params").cloned().unwrap_or(Value::Null);

        let resp = match method {
            "initialize" => json!({
                "jsonrpc": "2.0",
                "id": id,
                "result": {
                    "protocolVersion": "2025-03-26",
                    "serverInfo": { "name": "trimarun-workspace", "version": env!("CARGO_PKG_VERSION") },
                    "capabilities": { "tools": { "listChanged": true } }
                }
            }),
            "tools/list" => {
                let tools = client
                    .call_raw(ClientRequest::McpToolsList)
                    .await
                    .unwrap_or_else(|_| json!([]));
                json!({ "jsonrpc": "2.0", "id": id, "result": { "tools": tools } })
            }
            "tools/call" => {
                let name = params
                    .get("name")
                    .and_then(Value::as_str)
                    .unwrap_or("")
                    .to_string();
                let arguments = params
                    .get("arguments")
                    .cloned()
                    .unwrap_or_else(|| json!({}));
                match client
                    .call_raw(ClientRequest::McpToolCall { name, arguments })
                    .await
                {
                    Ok(v) => json!({
                        "jsonrpc": "2.0",
                        "id": id,
                        "result": {
                            "content": [{ "type": "text", "text": v["output"].as_str().unwrap_or("") }],
                            "isError": false
                        }
                    }),
                    Err(e) => json!({
                        "jsonrpc": "2.0",
                        "id": id,
                        "result": {
                            "content": [{ "type": "text", "text": e.to_string() }],
                            "isError": true
                        }
                    }),
                }
            }
            _ => json!({
                "jsonrpc": "2.0",
                "id": id,
                "error": { "code": -32601, "message": format!("unsupported method: {method}") }
            }),
        };

        let mut out = serde_json::to_string(&resp)?;
        out.push('\n');
        stdout.write_all(out.as_bytes()).await?;
        stdout.flush().await?;
    }
    Ok(())
}
