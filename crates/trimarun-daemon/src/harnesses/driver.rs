use std::future::Future;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::Arc;

use anyhow::Result;
use tokio::sync::{mpsc, watch};
use trimarun_protocol::{
    ApprovalKind, ContextUsage, EffortLevel, HarnessId, PermissionMode, TokenUsage, ToolStatus,
};

#[derive(Debug, Clone)]
pub struct SteerCommand {
    pub id: String,
    pub text: String,
}

#[derive(Debug, Clone)]
pub struct ApprovalPrompt {
    pub kind: ApprovalKind,
    pub tool_name: String,
    pub title: String,
    pub detail: String,
    pub cwd: Option<String>,
}

#[derive(Debug, Clone)]
pub struct ToolEvent {
    pub id: String,
    pub name: String,
    pub title: String,
    pub status: ToolStatus,
    pub input_summary: String,
    pub output_summary: String,
}

#[derive(Debug, Clone)]
pub struct TurnRequest {
    pub harness: HarnessId,
    pub executable: PathBuf,
    pub args: Vec<String>,
    pub cwd: PathBuf,
    pub agent_home: PathBuf,
    pub base_url: Option<String>,
    pub api_key: Option<String>,
    pub mcp_url: Option<String>,
    pub model: String,
    pub effort: Option<EffortLevel>,
    pub mode: PermissionMode,
    pub aside: bool,
    pub resume_session_id: Option<String>,
    pub prompt: String,
    pub instructions: Option<String>,
}

#[derive(Debug, Clone)]
pub struct TurnOutcome {
    pub session_id: String,
    pub text: String,
    pub usage: Option<TokenUsage>,
    pub interrupted: bool,
}

pub trait TurnSink: Send + Sync {
    fn on_session_id(&self, session_id: String);
    fn on_delta(&self, delta: String);
    fn on_status(&self, text: String);
    fn on_tool(&self, event: ToolEvent);
    fn on_context(&self, context: ContextUsage);
    fn on_steer_delivered(&self, steer_id: String);
    fn request_approval(
        &self,
        prompt: ApprovalPrompt,
    ) -> Pin<Box<dyn Future<Output = bool> + Send + '_>>;
}

pub type BoxFuture<'a, T> = Pin<Box<dyn Future<Output = T> + Send + 'a>>;

pub trait HarnessDriver: Send + Sync {
    fn run_turn<'a>(
        &'a self,
        req: TurnRequest,
        sink: Arc<dyn TurnSink>,
        steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
        cancel_rx: watch::Receiver<bool>,
    ) -> BoxFuture<'a, Result<TurnOutcome>>;
}

pub struct LiveHarnessDriver;

impl HarnessDriver for LiveHarnessDriver {
    fn run_turn<'a>(
        &'a self,
        req: TurnRequest,
        sink: Arc<dyn TurnSink>,
        steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
        cancel_rx: watch::Receiver<bool>,
    ) -> BoxFuture<'a, Result<TurnOutcome>> {
        Box::pin(async move {
            match req.harness {
                HarnessId::Claude => super::claude::run_turn(req, sink, steer_rx, cancel_rx).await,
                HarnessId::Codex => super::codex::run_turn(req, sink, steer_rx, cancel_rx).await,
                HarnessId::Agy => super::acp::run_turn(req, sink, steer_rx, cancel_rx).await,
            }
        })
    }
}
