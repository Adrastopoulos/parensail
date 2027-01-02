use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum PluginCapability {
    Hooks,
    Commands,
    McpTools,
    HarnessDriver,
    StatusWidget,
    FsRead,
    Network,
}

impl PluginCapability {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Hooks => "hooks",
            Self::Commands => "commands",
            Self::McpTools => "mcp_tools",
            Self::HarnessDriver => "harness_driver",
            Self::StatusWidget => "status_widget",
            Self::FsRead => "fs_read",
            Self::Network => "network",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginToolSpec {
    pub name: String,
    pub description: String,
    #[serde(default = "default_schema")]
    pub input_schema_json: String,
}

fn default_schema() -> String {
    r#"{"type":"object","properties":{}}"#.to_string()
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginCommandSpec {
    pub name: String,
    pub doc: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginHarnessSpec {
    pub id: String,
    pub title: String,
    pub default_model: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginManifest {
    pub name: String,
    pub version: String,
    #[serde(default)]
    pub description: String,
    pub entry: String,
    #[serde(default)]
    pub capabilities: Vec<PluginCapability>,
    #[serde(default)]
    pub commands: Vec<PluginCommandSpec>,
    #[serde(default)]
    pub hooks: Vec<String>,
    #[serde(default)]
    pub mcp_tools: Vec<PluginToolSpec>,
    #[serde(default)]
    pub harness_driver: Option<PluginHarnessSpec>,
    #[serde(default)]
    pub status_widget: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginStatusWidget {
    pub plugin: String,
    pub label: String,
    pub value: String,
    pub tone: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PluginInfo {
    pub name: String,
    pub version: String,
    pub description: String,
    pub path: String,
    pub enabled: bool,
    pub capabilities: Vec<PluginCapability>,
    pub commands: Vec<PluginCommandSpec>,
    pub hooks: Vec<String>,
    pub mcp_tools: Vec<PluginToolSpec>,
    pub harness_driver: Option<PluginHarnessSpec>,
    pub status_widget: Option<PluginStatusWidget>,
    pub last_error: Option<String>,
}
