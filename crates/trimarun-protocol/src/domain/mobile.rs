use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct MobilePairingInfo {
    pub enabled: bool,
    pub bind_addr: String,
    pub host: String,
    pub port: u16,
    pub origin: String,
    pub url: String,
    pub token: String,
    pub qr_unicode: String,
    pub qr_size: usize,
    pub qr_modules: Vec<bool>,
}
