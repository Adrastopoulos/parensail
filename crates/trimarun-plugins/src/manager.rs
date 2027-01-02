use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_protocol::{
    PluginCapability, PluginInfo, PluginManifest, PluginStatusWidget, PluginToolSpec,
};

use crate::capability::CapabilityGate;
use crate::manifest::load_manifest;
use crate::sandbox::WasmPluginSandbox;

struct LoadedPlugin {
    manifest: PluginManifest,
    dir: PathBuf,
    enabled: bool,
    gate: CapabilityGate,
    sandbox: Option<WasmPluginSandbox>,
    last_error: Option<String>,
}

/// Manages discovery, capability-gated loading, hot-reload, and execution of Wasm plugins.
#[derive(Clone)]
pub struct PluginManager {
    plugins_dir: PathBuf,
    plugins: Arc<Mutex<BTreeMap<String, LoadedPlugin>>>,
}

impl PluginManager {
    pub fn new(plugins_dir: PathBuf) -> Self {
        Self {
            plugins_dir,
            plugins: Arc::new(Mutex::new(BTreeMap::new())),
        }
    }

    pub fn default_plugins_dir() -> PathBuf {
        dirs::config_dir()
            .unwrap_or_else(|| {
                dirs::home_dir()
                    .unwrap_or_else(|| PathBuf::from("/tmp"))
                    .join(".config")
            })
            .join("trimarun")
            .join("plugins")
    }

    pub fn plugins_dir(&self) -> &Path {
        &self.plugins_dir
    }

    pub fn discover_and_load(&self) -> Result<Vec<PluginInfo>> {
        if !self.plugins_dir.exists() {
            return Ok(Vec::new());
        }
        let mut loaded = BTreeMap::new();
        for entry in fs::read_dir(&self.plugins_dir)?.flatten() {
            let dir = entry.path();
            if !dir.is_dir() || !dir.join("plugin.toml").is_file() {
                continue;
            }
            match load_plugin_from_dir(&dir, true) {
                Ok(plugin) => {
                    loaded.insert(plugin.manifest.name.clone(), plugin);
                }
                Err(err) => {
                    tracing::warn!(dir = %dir.display(), "skipping invalid plugin: {err}");
                }
            }
        }
        *self.plugins.lock().unwrap() = loaded;
        Ok(self.list())
    }

    pub fn install(&self, source_dir: &Path) -> Result<PluginInfo> {
        let (manifest, _, _) = load_manifest(source_dir)?;
        let target_dir = self.plugins_dir.join(&manifest.name);
        fs::create_dir_all(&target_dir)?;
        copy_dir_recursive(source_dir, &target_dir)?;
        let plugin = load_plugin_from_dir(&target_dir, true)?;
        let name = plugin.manifest.name.clone();
        self.plugins.lock().unwrap().insert(name.clone(), plugin);
        self.inspect(&name)
    }

    pub fn reload(&self, name: Option<&str>) -> Result<Vec<PluginInfo>> {
        let Some(target) = name else {
            return self.discover_and_load();
        };
        let (dir, enabled) = {
            let map = self.plugins.lock().unwrap();
            let existing = map
                .get(target)
                .ok_or_else(|| anyhow!("plugin not found: {target}"))?;
            (existing.dir.clone(), existing.enabled)
        };
        let reloaded = load_plugin_from_dir(&dir, enabled)?;
        self.plugins
            .lock()
            .unwrap()
            .insert(target.to_string(), reloaded);
        Ok(self.list())
    }

    pub fn set_enabled(&self, name: &str, enabled: bool) -> Result<PluginInfo> {
        {
            let mut map = self.plugins.lock().unwrap();
            let plugin = map
                .get_mut(name)
                .ok_or_else(|| anyhow!("plugin not found: {name}"))?;
            plugin.enabled = enabled;
        }
        self.inspect(name)
    }

    pub fn list(&self) -> Vec<PluginInfo> {
        let map = self.plugins.lock().unwrap();
        map.values().map(plugin_to_info).collect()
    }

    pub fn inspect(&self, name: &str) -> Result<PluginInfo> {
        let map = self.plugins.lock().unwrap();
        map.get(name)
            .map(plugin_to_info)
            .ok_or_else(|| anyhow!("plugin not found: {name}"))
    }

    pub fn mcp_tools(&self) -> Vec<(String, PluginToolSpec)> {
        let map = self.plugins.lock().unwrap();
        let mut out = Vec::new();
        for plugin in map.values().filter(|p| p.enabled) {
            if plugin.gate.has(PluginCapability::McpTools) {
                for tool in &plugin.manifest.mcp_tools {
                    out.push((plugin.manifest.name.clone(), tool.clone()));
                }
            }
        }
        out
    }

    pub fn invoke_mcp_tool(&self, tool_name: &str, args: &Value) -> Result<String> {
        let map = self.plugins.lock().unwrap();
        for plugin in map.values().filter(|p| p.enabled) {
            if !plugin
                .manifest
                .mcp_tools
                .iter()
                .any(|t| t.name == tool_name)
            {
                continue;
            }
            plugin.gate.require(PluginCapability::McpTools)?;
            let sandbox = plugin
                .sandbox
                .as_ref()
                .ok_or_else(|| anyhow!("plugin `{}` sandbox not loaded", plugin.manifest.name))?;
            let payload = json!({ "tool": tool_name, "arguments": args }).to_string();
            return sandbox.call_json("invoke_tool", &payload);
        }
        Err(anyhow!("plugin MCP tool not found: {tool_name}"))
    }

    pub fn run_command(&self, cmd_name: &str, arg: &str) -> Result<String> {
        let map = self.plugins.lock().unwrap();
        for plugin in map.values().filter(|p| p.enabled) {
            if !plugin.manifest.commands.iter().any(|c| c.name == cmd_name) {
                continue;
            }
            plugin.gate.require(PluginCapability::Commands)?;
            let sandbox = plugin
                .sandbox
                .as_ref()
                .ok_or_else(|| anyhow!("plugin `{}` sandbox not loaded", plugin.manifest.name))?;
            let payload = json!({ "command": cmd_name, "arg": arg }).to_string();
            return sandbox.call_json("run_command", &payload);
        }
        Err(anyhow!("plugin command not found: {cmd_name}"))
    }

    pub fn fire_hook(&self, event: &str, context_json: &str) -> Vec<(String, Result<String>)> {
        let map = self.plugins.lock().unwrap();
        let mut results = Vec::new();
        for plugin in map.values().filter(|p| p.enabled) {
            if !plugin.manifest.hooks.iter().any(|h| h == event) {
                continue;
            }
            if !plugin.gate.has(PluginCapability::Hooks) {
                continue;
            }
            if let Some(ref sandbox) = plugin.sandbox {
                let payload = json!({ "event": event, "context": context_json }).to_string();
                results.push((
                    plugin.manifest.name.clone(),
                    sandbox.call_json("on_hook", &payload),
                ));
            }
        }
        results
    }

    pub fn invoke_harness_driver(&self, driver_id: &str, request_json: &str) -> Result<String> {
        let map = self.plugins.lock().unwrap();
        for plugin in map.values().filter(|p| p.enabled) {
            let Some(ref drv) = plugin.manifest.harness_driver else {
                continue;
            };
            if drv.id != driver_id {
                continue;
            }
            plugin.gate.require(PluginCapability::HarnessDriver)?;
            let sandbox = plugin
                .sandbox
                .as_ref()
                .ok_or_else(|| anyhow!("plugin `{}` sandbox not loaded", plugin.manifest.name))?;
            return sandbox.call_json("run_harness_turn", request_json);
        }
        Err(anyhow!(
            "custom plugin harness driver not found: {driver_id}"
        ))
    }

    pub fn status_widgets(&self) -> Vec<PluginStatusWidget> {
        self.list()
            .into_iter()
            .filter_map(|p| p.status_widget)
            .collect()
    }
}

fn load_plugin_from_dir(dir: &Path, enabled: bool) -> Result<LoadedPlugin> {
    let (manifest, entry_wasm, gate) = load_manifest(dir)?;
    let (sandbox, last_error) = match WasmPluginSandbox::from_file(&entry_wasm, gate.clone()) {
        Ok(sb) => (Some(sb), None),
        Err(err) => (None, Some(err.to_string())),
    };
    Ok(LoadedPlugin {
        manifest,
        dir: dir.to_path_buf(),
        enabled,
        gate,
        sandbox,
        last_error,
    })
}

fn plugin_to_info(plugin: &LoadedPlugin) -> PluginInfo {
    let status_widget = if plugin.enabled && plugin.manifest.status_widget {
        plugin
            .sandbox
            .as_ref()
            .and_then(|sb| sb.call_json("render_widget", "{}").ok())
            .and_then(|raw| serde_json::from_str::<Value>(&raw).ok())
            .map(|v| PluginStatusWidget {
                plugin: plugin.manifest.name.clone(),
                label: v
                    .get("label")
                    .and_then(Value::as_str)
                    .unwrap_or(&plugin.manifest.name)
                    .to_string(),
                value: v
                    .get("value")
                    .and_then(Value::as_str)
                    .unwrap_or("ok")
                    .to_string(),
                tone: v
                    .get("tone")
                    .and_then(Value::as_str)
                    .unwrap_or("info")
                    .to_string(),
            })
    } else {
        None
    };

    PluginInfo {
        name: plugin.manifest.name.clone(),
        version: plugin.manifest.version.clone(),
        description: plugin.manifest.description.clone(),
        path: plugin.dir.to_string_lossy().into_owned(),
        enabled: plugin.enabled,
        capabilities: plugin.manifest.capabilities.clone(),
        commands: plugin.manifest.commands.clone(),
        hooks: plugin.manifest.hooks.clone(),
        mcp_tools: plugin.manifest.mcp_tools.clone(),
        harness_driver: plugin.manifest.harness_driver.clone(),
        status_widget,
        last_error: plugin.last_error.clone(),
    }
}

fn copy_dir_recursive(src: &Path, dst: &Path) -> Result<()> {
    fs::create_dir_all(dst)?;
    for entry in fs::read_dir(src)?.flatten() {
        let from = entry.path();
        let to = dst.join(entry.file_name());
        if from.is_dir() {
            copy_dir_recursive(&from, &to)?;
        } else {
            fs::copy(&from, &to)?;
        }
    }
    Ok(())
}
