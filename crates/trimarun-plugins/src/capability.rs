use std::collections::HashSet;

use anyhow::{Result, anyhow};
use trimarun_protocol::{PluginCapability, PluginManifest};

/// Enforces explicit capability declarations from `plugin.toml`.
#[derive(Debug, Clone)]
pub struct CapabilityGate {
    plugin_name: String,
    granted: HashSet<PluginCapability>,
}

impl CapabilityGate {
    pub fn from_manifest(manifest: &PluginManifest) -> Result<Self> {
        let granted: HashSet<PluginCapability> = manifest.capabilities.iter().copied().collect();
        if !manifest.hooks.is_empty() && !granted.contains(&PluginCapability::Hooks) {
            return Err(anyhow!(
                "plugin `{}` declares hooks without `hooks` capability",
                manifest.name
            ));
        }
        if !manifest.commands.is_empty() && !granted.contains(&PluginCapability::Commands) {
            return Err(anyhow!(
                "plugin `{}` declares commands without `commands` capability",
                manifest.name
            ));
        }
        if !manifest.mcp_tools.is_empty() && !granted.contains(&PluginCapability::McpTools) {
            return Err(anyhow!(
                "plugin `{}` declares mcp_tools without `mcp_tools` capability",
                manifest.name
            ));
        }
        if manifest.harness_driver.is_some() && !granted.contains(&PluginCapability::HarnessDriver)
        {
            return Err(anyhow!(
                "plugin `{}` declares harness_driver without `harness_driver` capability",
                manifest.name
            ));
        }
        if manifest.status_widget && !granted.contains(&PluginCapability::StatusWidget) {
            return Err(anyhow!(
                "plugin `{}` declares status_widget without `status_widget` capability",
                manifest.name
            ));
        }
        Ok(Self {
            plugin_name: manifest.name.clone(),
            granted,
        })
    }

    pub fn has(&self, cap: PluginCapability) -> bool {
        self.granted.contains(&cap)
    }

    pub fn require(&self, cap: PluginCapability) -> Result<()> {
        if self.has(cap) {
            Ok(())
        } else {
            Err(anyhow!(
                "plugin `{}` lacks required capability `{}`",
                self.plugin_name,
                cap.as_str()
            ))
        }
    }
}
