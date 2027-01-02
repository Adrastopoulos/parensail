use std::collections::BTreeMap;

use trimarun_protocol::{SymbolicCommandSpec, SymbolicHookSpec, SymbolicToolSpec};

/// Snapshotable registry of live Scheme commands, lifecycle hooks, and workspace MCP tools.
#[derive(Debug, Clone, Default)]
pub struct SymbolicRegistry {
    pub commands: BTreeMap<String, SymbolicCommandSpec>,
    pub hooks: BTreeMap<(String, String), SymbolicHookSpec>,
    pub tools: BTreeMap<String, SymbolicToolSpec>,
    pub sources: Vec<String>,
}

impl SymbolicRegistry {
    pub fn register_command(&mut self, name: String, doc: String) {
        self.commands
            .insert(name.clone(), SymbolicCommandSpec { name, doc });
    }

    pub fn register_hook(&mut self, event: String, name: String) {
        self.hooks.insert(
            (event.clone(), name.clone()),
            SymbolicHookSpec { event, name },
        );
    }

    pub fn register_tool(&mut self, name: String, description: String, input_schema_json: String) {
        self.tools.insert(
            name.clone(),
            SymbolicToolSpec {
                name,
                description,
                input_schema_json,
            },
        );
    }

    pub fn hooks_for_event(&self, event: &str) -> Vec<SymbolicHookSpec> {
        self.hooks
            .values()
            .filter(|h| h.event == event)
            .cloned()
            .collect()
    }

    pub fn commands_list(&self) -> Vec<SymbolicCommandSpec> {
        self.commands.values().cloned().collect()
    }

    pub fn hooks_list(&self) -> Vec<SymbolicHookSpec> {
        self.hooks.values().cloned().collect()
    }

    pub fn tools_list(&self) -> Vec<SymbolicToolSpec> {
        self.tools.values().cloned().collect()
    }
}
