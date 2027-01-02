use std::fs;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, anyhow};
use trimarun_protocol::PluginManifest;

use crate::capability::CapabilityGate;

pub fn load_manifest(plugin_dir: &Path) -> Result<(PluginManifest, PathBuf, CapabilityGate)> {
    let manifest_path = plugin_dir.join("plugin.toml");
    let raw = fs::read_to_string(&manifest_path)
        .with_context(|| format!("failed to read {}", manifest_path.display()))?;
    let manifest: PluginManifest = toml::from_str(&raw)
        .with_context(|| format!("invalid plugin.toml in {}", manifest_path.display()))?;

    if manifest.name.trim().is_empty() {
        return Err(anyhow!("plugin name cannot be empty"));
    }
    let entry_path = plugin_dir.join(&manifest.entry);
    if !entry_path.is_file() {
        return Err(anyhow!(
            "plugin `{}` entry wasm not found at {}",
            manifest.name,
            entry_path.display()
        ));
    }
    let canonical_dir = fs::canonicalize(plugin_dir)?;
    let canonical_entry = fs::canonicalize(&entry_path)?;
    if !canonical_entry.starts_with(&canonical_dir) {
        return Err(anyhow!(
            "plugin `{}` entry path escapes plugin directory",
            manifest.name
        ));
    }
    let gate = CapabilityGate::from_manifest(&manifest)?;
    Ok((manifest, canonical_entry, gate))
}
