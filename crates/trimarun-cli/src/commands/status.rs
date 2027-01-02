use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, DaemonStatus, Thread};

pub async fn run(client: &DaemonClient) -> Result<()> {
    let status: DaemonStatus = client.call(ClientRequest::Status).await?;
    println!(
        "trimarund v{} (pid {}) · socket: {}",
        status.version, status.pid, status.socket_path
    );
    println!(
        "projects: {} · threads: {} · active turns: {} · symbolic gen: {} · plugins: {}",
        status.project_count,
        status.thread_count,
        status.active_turns,
        status.symbolic_generation,
        status.plugin_count
    );
    if let Some(ref mcp) = status.mcp_url {
        println!("workspace MCP: {mcp}");
    }
    if status.mobile_enabled
        && let Some(ref origin) = status.mobile_origin
    {
        println!("mobile companion: {origin} (256-bit capability auth)");
    }
    for h in status.harnesses {
        let state = if h.installed { "installed" } else { "missing" };
        let ver = h.version.as_deref().unwrap_or("-");
        let gw = h.base_url.as_deref().unwrap_or("native-login");
        println!("  - {:12} {:10} {:28} ({gw})", h.title, state, ver);
    }
    for q in status.quotas {
        println!(
            "  quota {:10} {:?} (req={:?}, tok={:?}, retry={:?}s)",
            q.provider, q.state, q.remaining_requests, q.remaining_tokens, q.retry_after_secs
        );
    }
    Ok(())
}

pub async fn run_threads(client: &DaemonClient) -> Result<()> {
    let threads: Vec<Thread> = client.call(ClientRequest::ListThreads).await?;
    if threads.is_empty() {
        println!("No threads yet. Create one with `trimarun new`.");
        return Ok(());
    }
    for t in threads {
        println!(
            "{}  [{:6}] [{:?}] [{:10}]  {}  ({})",
            t.id,
            t.harness.as_str(),
            t.status,
            t.mode.as_str(),
            t.title,
            t.branch.as_deref().unwrap_or(&t.cwd)
        );
    }
    Ok(())
}
