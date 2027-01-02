use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, PluginInfo};

use crate::cli::PluginCmd;

pub async fn run(client: &DaemonClient, action: PluginCmd) -> Result<()> {
    match action {
        PluginCmd::List => {
            let list: Vec<PluginInfo> = client.call(ClientRequest::PluginList).await?;
            if list.is_empty() {
                println!("No plugins loaded. Install one with `trimarun plugin install <dir>`.");
                return Ok(());
            }
            for p in list {
                let caps: Vec<&str> = p.capabilities.iter().map(|c| c.as_str()).collect();
                println!(
                    "{:18} v{:<8} {:8} [{}]  {}",
                    p.name,
                    p.version,
                    if p.enabled { "enabled" } else { "disabled" },
                    caps.join(","),
                    p.description
                );
            }
        }
        PluginCmd::Install { path } => {
            let info: PluginInfo = client
                .call(ClientRequest::PluginInstall { source_dir: path })
                .await?;
            println!("Installed plugin `{}` v{}", info.name, info.version);
        }
        PluginCmd::Reload { name } => {
            let list: Vec<PluginInfo> = client.call(ClientRequest::PluginReload { name }).await?;
            println!("Reloaded ({} plugins active).", list.len());
        }
        PluginCmd::Inspect { name } => {
            let info: PluginInfo = client.call(ClientRequest::PluginInspect { name }).await?;
            println!("{}", serde_json::to_string_pretty(&info)?);
        }
        PluginCmd::Enable { name } => {
            let info: PluginInfo = client
                .call(ClientRequest::PluginSetEnabled {
                    name,
                    enabled: true,
                })
                .await?;
            println!("Enabled `{}`.", info.name);
        }
        PluginCmd::Disable { name } => {
            let info: PluginInfo = client
                .call(ClientRequest::PluginSetEnabled {
                    name,
                    enabled: false,
                })
                .await?;
            println!("Disabled `{}`.", info.name);
        }
    }
    Ok(())
}
