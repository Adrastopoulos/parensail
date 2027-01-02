use anyhow::Result;
use serde_json::json;
use tempfile::TempDir;
use trimarun_plugins::PluginManager;

fn build_plugin_wasm(response_json: &str) -> Vec<u8> {
    let escaped = response_json.replace('\\', "\\\\").replace('"', "\\\"");
    let len = response_json.len();
    // Linear memory: offset 1024 holds static JSON response; offset 0..1024 used for host request writes.
    let wat = format!(
        r#"
        (module
          (import "trimarun" "host_log" (func $host_log (param i32 i32)))
          (import "trimarun" "host_fs_read" (func $host_fs_read (param i32 i32 i32 i32) (result i32)))
          (import "trimarun" "host_net_allowed" (func $host_net_allowed (result i32)))
          (memory (export "memory") 1)
          (data (i32.const 1024) "{escaped}")
          (data (i32.const 2048) "/etc/hosts")
          (func (export "alloc") (param $size i32) (result i32)
            (i32.const 0)
          )
          (func (export "invoke_tool") (param $ptr i32) (param $len i32) (result i64)
            (call $host_log (local.get $ptr) (local.get $len))
            ;; Return packed (1024 << 32) | len
            (i64.or
              (i64.shl (i64.const 1024) (i64.const 32))
              (i64.const {len})
            )
          )
          (func (export "render_widget") (param $ptr i32) (param $len i32) (result i64)
            (i64.or
              (i64.shl (i64.const 1024) (i64.const 32))
              (i64.const {len})
            )
          )
          (func (export "try_fs_read") (param $ptr i32) (param $len i32) (result i64)
            (local $rc i32)
            (local.set $rc (call $host_fs_read (i32.const 2048) (i32.const 10) (i32.const 4096) (i32.const 64)))
            (if (i32.lt_s (local.get $rc) (i32.const 0))
              (then (return (i64.const -1)))
            )
            (i64.or
              (i64.shl (i64.const 1024) (i64.const 32))
              (i64.const {len})
            )
          )
        )
        "#
    );
    wat::parse_str(&wat).expect("valid wat")
}

#[test]
fn wasm_plugin_executes_enforces_capabilities_and_hot_reloads() -> Result<()> {
    let root = TempDir::new()?;
    let src = TempDir::new()?;
    let plugin_src = src.path().join("demo-plugin");
    std::fs::create_dir_all(&plugin_src)?;

    // 1. Manifest declaring mcp_tools WITHOUT mcp_tools capability MUST be rejected!
    std::fs::write(
        plugin_src.join("plugin.toml"),
        r#"
name = "demo"
version = "0.1.0"
description = "Demo Wasm plugin"
entry = "plugin.wasm"
capabilities = ["status_widget"]
status_widget = true

[[mcp_tools]]
name = "demo_echo"
description = "Echo from Wasm"
"#,
    )?;
    std::fs::write(
        plugin_src.join("plugin.wasm"),
        build_plugin_wasm(r#"{"label":"demo","value":"v1","tone":"ok"}"#),
    )?;

    let mgr = PluginManager::new(root.path().to_path_buf());
    assert!(mgr.install(&plugin_src).is_err());

    // 2. Grant `mcp_tools` and `status_widget` (still NO `fs_read`!) -> installs & executes cleanly
    std::fs::write(
        plugin_src.join("plugin.toml"),
        r#"
name = "demo"
version = "0.1.0"
description = "Demo Wasm plugin"
entry = "plugin.wasm"
capabilities = ["mcp_tools", "status_widget"]
status_widget = true

[[mcp_tools]]
name = "demo_echo"
description = "Echo from Wasm"
"#,
    )?;
    let info = mgr.install(&plugin_src)?;
    assert_eq!(info.name, "demo");
    assert_eq!(info.version, "0.1.0");
    assert_eq!(info.status_widget.as_ref().unwrap().value, "v1");

    let out = mgr.invoke_mcp_tool("demo_echo", &json!({"msg": "hi"}))?;
    assert!(out.contains("\"value\":\"v1\""));

    // 3. Verify Wasm sandbox blocks unauthorized host_fs_read when `fs_read` capability is absent
    let installed_wasm = root.path().join("demo").join("plugin.wasm");
    let (_, _, gate) = trimarun_plugins::load_manifest(&root.path().join("demo"))?;
    let sb = trimarun_plugins::WasmPluginSandbox::from_file(&installed_wasm, gate)?;
    assert!(sb.call_json("try_fs_read", "{}").is_err());

    // 4. Hot-reload: update plugin.wasm on disk and call reload("demo") -> serves v2 immediately!
    std::fs::write(
        &installed_wasm,
        build_plugin_wasm(r#"{"label":"demo","value":"v2-reloaded","tone":"ok"}"#),
    )?;
    mgr.reload(Some("demo"))?;
    let out2 = mgr.invoke_mcp_tool("demo_echo", &json!({}))?;
    assert!(out2.contains("v2-reloaded"));
    assert_eq!(
        mgr.inspect("demo")?.status_widget.unwrap().value,
        "v2-reloaded"
    );

    // 5. Disabling plugin prevents MCP tool invocation
    mgr.set_enabled("demo", false)?;
    assert!(mgr.invoke_mcp_tool("demo_echo", &json!({})).is_err());

    Ok(())
}
