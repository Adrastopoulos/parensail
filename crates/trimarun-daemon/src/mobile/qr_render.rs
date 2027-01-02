use std::net::{IpAddr, SocketAddr, UdpSocket};

use anyhow::{Result, anyhow};
use qrcode::QrCode;
use qrcode::render::unicode;

pub fn render_qr(payload: &str) -> Result<(String, usize, Vec<bool>)> {
    let code = QrCode::new(payload.as_bytes()).map_err(|e| anyhow!("QR encode failed: {e}"))?;
    let qr_unicode = code
        .render::<unicode::Dense1x2>()
        .dark_color(unicode::Dense1x2::Light)
        .light_color(unicode::Dense1x2::Dark)
        .quiet_zone(true)
        .build();
    let size = code.width();
    let mut modules = Vec::with_capacity(size * size);
    for y in 0..size {
        for x in 0..size {
            modules.push(code[(x, y)] == qrcode::Color::Dark);
        }
    }
    Ok((qr_unicode, size, modules))
}

/// Prefer Tailscale IPv4 (`tailscale ip -4`), then local LAN egress IPv4, falling back to loopback.
pub fn detect_preferred_host_ip() -> String {
    if let Ok(output) = std::process::Command::new("tailscale")
        .args(["ip", "-4"])
        .output()
        && output.status.success()
    {
        let stdout = String::from_utf8_lossy(&output.stdout);
        if let Some(first) = stdout.lines().next().map(str::trim)
            && first.parse::<IpAddr>().is_ok()
        {
            return first.to_string();
        }
    }

    if let Ok(sock) = UdpSocket::bind("0.0.0.0:0")
        && sock.connect("1.1.1.1:80").is_ok()
        && let Ok(SocketAddr::V4(addr)) = sock.local_addr()
        && !addr.ip().is_loopback()
    {
        return addr.ip().to_string();
    }

    "127.0.0.1".to_string()
}
