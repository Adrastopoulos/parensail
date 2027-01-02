use std::convert::Infallible;
use std::net::SocketAddr;

use anyhow::{Result, anyhow};
use http_body_util::{BodyExt, Full};
use hyper::body::{Bytes, Incoming};
use hyper::header::CONTENT_TYPE;
use hyper::server::conn::http1;
use hyper::service::service_fn;
use hyper::{Method, Request, Response, StatusCode};
use hyper_util::rt::TokioIo;
use serde_json::{Value, json};
use tokio::net::TcpListener;
use tokio::task::JoinHandle;
use trimarun_plugins::PluginManager;
use trimarun_symbolic::SymbolicRuntime;

/// Built-in Streamable-HTTP & Stdio Workspace MCP Server exposing Datalog facts,
/// cross-worktree overlap checks, symbolic Scheme `(define-tool ...)` tools,
/// and WebAssembly plugin tools directly to coding agents.
pub struct WorkspaceMcpServer {
    pub url: String,
    pub addr: SocketAddr,
    task: JoinHandle<()>,
}

impl Drop for WorkspaceMcpServer {
    fn drop(&mut self) {
        self.task.abort();
    }
}

impl WorkspaceMcpServer {
    pub async fn start(symbolic: SymbolicRuntime, plugins: PluginManager) -> Result<Self> {
        let listener = TcpListener::bind("127.0.0.1:0").await?;
        let addr = listener.local_addr()?;
        let url = format!("http://127.0.0.1:{}/mcp", addr.port());
        let url_log = url.clone();

        let task = tokio::spawn(async move {
            tracing::info!(url = %url_log, "trimarund built-in Workspace MCP server listening");
            loop {
                let Ok((stream, _)) = listener.accept().await else {
                    break;
                };
                let sym = symbolic.clone();
                let plg = plugins.clone();
                tokio::spawn(async move {
                    let io = TokioIo::new(stream);
                    let svc = service_fn(move |req| {
                        let sym = sym.clone();
                        let plg = plg.clone();
                        async move { Ok::<_, Infallible>(handle_http_mcp(req, sym, plg).await) }
                    });
                    let _ = http1::Builder::new().serve_connection(io, svc).await;
                });
            }
        });

        Ok(Self { url, addr, task })
    }
}

async fn handle_http_mcp(
    req: Request<Incoming>,
    symbolic: SymbolicRuntime,
    plugins: PluginManager,
) -> Response<Full<Bytes>> {
    if req.method() != Method::POST || req.uri().path() != "/mcp" {
        return json_resp(
            StatusCode::NOT_FOUND,
            json!({ "error": "POST /mcp expected" }),
        );
    }
    let body = match req.into_body().collect().await {
        Ok(b) => b.to_bytes(),
        Err(err) => {
            return json_resp(
                StatusCode::BAD_REQUEST,
                json!({ "error": format!("body read failed: {err}") }),
            );
        }
    };
    let payload: Value = match serde_json::from_slice(&body) {
        Ok(v) => v,
        Err(err) => {
            return json_resp(
                StatusCode::BAD_REQUEST,
                json!({
                    "jsonrpc": "2.0",
                    "id": null,
                    "error": { "code": -32700, "message": format!("invalid JSON: {err}") }
                }),
            );
        }
    };
    let response = handle_mcp_jsonrpc(&payload, &symbolic, &plugins);
    json_resp(StatusCode::OK, response)
}

fn json_resp(status: StatusCode, body: Value) -> Response<Full<Bytes>> {
    Response::builder()
        .status(status)
        .header(CONTENT_TYPE, "application/json; charset=utf-8")
        .body(Full::new(Bytes::from(body.to_string())))
        .unwrap()
}

pub fn list_all_mcp_tools(symbolic: &SymbolicRuntime, plugins: &PluginManager) -> Vec<Value> {
    let mut tools = vec![
        json!({
            "name": "trimarun_query_facts",
            "description": "Query live Datalog facts across Trimarun threads, worktrees, and quotas.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "relation": { "type": "string" },
                    "pattern": { "type": "array", "items": { "type": "string" } }
                }
            }
        }),
        json!({
            "name": "trimarun_check_overlaps",
            "description": "Detect files concurrently modified across multiple active Git worktree threads.",
            "inputSchema": { "type": "object", "properties": {} }
        }),
    ];

    if let Ok(sym_tools) = symbolic.list_tools() {
        for t in sym_tools {
            let schema: Value = serde_json::from_str(&t.input_schema_json)
                .unwrap_or_else(|_| json!({"type": "object"}));
            tools.push(json!({
                "name": t.name,
                "description": t.description,
                "inputSchema": schema,
                "source": "symbolic"
            }));
        }
    }

    for (plugin_name, t) in plugins.mcp_tools() {
        let schema: Value = serde_json::from_str(&t.input_schema_json)
            .unwrap_or_else(|_| json!({"type": "object"}));
        tools.push(json!({
            "name": t.name,
            "description": t.description,
            "inputSchema": schema,
            "source": format!("plugin:{plugin_name}")
        }));
    }

    tools
}

pub fn call_mcp_tool(
    name: &str,
    arguments: &Value,
    symbolic: &SymbolicRuntime,
    plugins: &PluginManager,
) -> Result<String> {
    match name {
        "trimarun_query_facts" => {
            let rel = arguments
                .get("relation")
                .and_then(Value::as_str)
                .map(str::to_string);
            let pattern = arguments
                .get("pattern")
                .and_then(Value::as_array)
                .map(|arr| {
                    arr.iter()
                        .filter_map(Value::as_str)
                        .map(str::to_string)
                        .collect()
                })
                .unwrap_or_default();
            let facts = symbolic.query_facts(rel, pattern)?;
            Ok(serde_json::to_string_pretty(&facts)?)
        }
        "trimarun_check_overlaps" => {
            let overlaps = symbolic.file_overlaps()?;
            Ok(serde_json::to_string_pretty(&overlaps)?)
        }
        other => {
            if let Ok(sym_tools) = symbolic.list_tools()
                && sym_tools.iter().any(|t| t.name == other)
            {
                return symbolic.invoke_tool(other, &arguments.to_string());
            }
            if plugins.mcp_tools().iter().any(|(_, t)| t.name == other) {
                return plugins.invoke_mcp_tool(other, arguments);
            }
            Err(anyhow!("unknown MCP tool: {other}"))
        }
    }
}

pub fn handle_mcp_jsonrpc(
    req: &Value,
    symbolic: &SymbolicRuntime,
    plugins: &PluginManager,
) -> Value {
    let id = req.get("id").cloned().unwrap_or(Value::Null);
    let method = req.get("method").and_then(Value::as_str).unwrap_or("");
    let params = req.get("params").cloned().unwrap_or(Value::Null);

    match method {
        "initialize" => json!({
            "jsonrpc": "2.0",
            "id": id,
            "result": {
                "protocolVersion": "2025-03-26",
                "serverInfo": { "name": "trimarun-workspace", "version": env!("CARGO_PKG_VERSION") },
                "capabilities": { "tools": { "listChanged": true } }
            }
        }),
        "tools/list" => json!({
            "jsonrpc": "2.0",
            "id": id,
            "result": { "tools": list_all_mcp_tools(symbolic, plugins) }
        }),
        "tools/call" => {
            let name = params.get("name").and_then(Value::as_str).unwrap_or("");
            let args = params
                .get("arguments")
                .cloned()
                .unwrap_or_else(|| json!({}));
            match call_mcp_tool(name, &args, symbolic, plugins) {
                Ok(text) => json!({
                    "jsonrpc": "2.0",
                    "id": id,
                    "result": {
                        "content": [{ "type": "text", "text": text }],
                        "isError": false
                    }
                }),
                Err(err) => json!({
                    "jsonrpc": "2.0",
                    "id": id,
                    "result": {
                        "content": [{ "type": "text", "text": err.to_string() }],
                        "isError": true
                    }
                }),
            }
        }
        _ => json!({
            "jsonrpc": "2.0",
            "id": id,
            "error": { "code": -32601, "message": format!("unsupported MCP method: {method}") }
        }),
    }
}
