use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct FactTuple {
    pub relation: String,
    pub args: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DatalogRuleSpec {
    pub head: FactTuple,
    pub body: Vec<FactTuple>,
    #[serde(default)]
    pub negated_body: Vec<FactTuple>,
    #[serde(default)]
    pub inequalities: Vec<(String, String)>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolicCommandSpec {
    pub name: String,
    pub doc: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolicHookSpec {
    pub event: String,
    pub name: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolicToolSpec {
    pub name: String,
    pub description: String,
    pub input_schema_json: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FileOverlapAlert {
    pub thread_a: String,
    pub thread_b: String,
    pub path: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolicEvalResult {
    pub generation: u64,
    pub staged: bool,
    pub value: String,
    pub stdout: String,
    pub rolled_back: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolicSnapshot {
    pub generation: u64,
    pub has_staged: bool,
    pub commands: Vec<SymbolicCommandSpec>,
    pub hooks: Vec<SymbolicHookSpec>,
    pub tools: Vec<SymbolicToolSpec>,
    pub base_facts: Vec<FactTuple>,
    pub derived_facts: Vec<FactTuple>,
    pub rules: Vec<DatalogRuleSpec>,
    pub overlaps: Vec<FileOverlapAlert>,
    pub last_fault: Option<String>,
}
