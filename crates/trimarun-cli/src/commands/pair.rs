use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, MobilePairingInfo};

pub async fn run(
    client: &DaemonClient,
    rotate: bool,
    port: Option<u16>,
    bind: Option<String>,
) -> Result<()> {
    let info: MobilePairingInfo = client
        .call(ClientRequest::MobilePairing {
            enable: true,
            rotate,
            port,
            bind_addr: bind,
        })
        .await?;
    println!("Trimarun Mobile Companion is live (256-bit capability token auth)");
    println!("  Bind : {}", info.bind_addr);
    println!("  URL  : {}", info.url);
    println!("\nScan this QR code from your phone:\n");
    println!("{}", info.qr_unicode);
    Ok(())
}
