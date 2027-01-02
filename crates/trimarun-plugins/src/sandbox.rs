use std::path::Path;

use anyhow::{Result, anyhow};
use trimarun_protocol::PluginCapability;
use wasmi::{Caller, Config, Engine, Linker, Module, Store};

use crate::capability::CapabilityGate;

const DEFAULT_FUEL: u64 = 4_000_000;
const MAX_PAYLOAD_BYTES: usize = 512 * 1024;

struct HostState {
    gate: CapabilityGate,
    logs: Vec<String>,
}

/// Pure-Rust fuel-metered WebAssembly sandbox powered by `wasmi`.
pub struct WasmPluginSandbox {
    engine: Engine,
    module: Module,
    gate: CapabilityGate,
}

impl WasmPluginSandbox {
    pub fn from_file(wasm_path: &Path, gate: CapabilityGate) -> Result<Self> {
        let bytes = std::fs::read(wasm_path)?;
        Self::from_bytes(&bytes, gate)
    }

    pub fn from_bytes(bytes: &[u8], gate: CapabilityGate) -> Result<Self> {
        let mut config = Config::default();
        config.consume_fuel(true);
        let engine = Engine::new(&config);
        let module =
            Module::new(&engine, bytes).map_err(|e| anyhow!("invalid WebAssembly module: {e}"))?;
        Ok(Self {
            engine,
            module,
            gate,
        })
    }

    pub fn call_json(&self, export_name: &str, payload: &str) -> Result<String> {
        if payload.len() > MAX_PAYLOAD_BYTES {
            return Err(anyhow!("plugin payload exceeds 512 KiB limit"));
        }

        let mut store = Store::new(
            &self.engine,
            HostState {
                gate: self.gate.clone(),
                logs: Vec::new(),
            },
        );
        store
            .set_fuel(DEFAULT_FUEL)
            .map_err(|e| anyhow!("failed to initialize wasm fuel: {e}"))?;

        let mut linker = <Linker<HostState>>::new(&self.engine);
        register_host_imports(&mut linker)?;

        let instance = linker
            .instantiate_and_start(&mut store, &self.module)
            .map_err(|e| anyhow!("wasm instantiation failed: {e}"))?;

        let memory = instance
            .get_memory(&store, "memory")
            .ok_or_else(|| anyhow!("wasm plugin must export linear `memory`"))?;

        let in_bytes = payload.as_bytes();
        let in_ptr: i32 = if let Ok(alloc) = instance.get_typed_func::<i32, i32>(&store, "alloc") {
            alloc
                .call(&mut store, in_bytes.len() as i32)
                .map_err(|e| anyhow!("wasm `alloc` trapped: {e}"))?
        } else {
            0
        };

        memory
            .write(&mut store, in_ptr as usize, in_bytes)
            .map_err(|e| anyhow!("failed writing request to wasm memory: {e}"))?;

        let func = instance
            .get_typed_func::<(i32, i32), i64>(&store, export_name)
            .map_err(|e| anyhow!("wasm export `{export_name}` unavailable: {e}"))?;

        let packed = func
            .call(&mut store, (in_ptr, in_bytes.len() as i32))
            .map_err(|e| anyhow!("wasm `{export_name}` trapped: {e}"))?;

        if packed < 0 {
            return Err(anyhow!(
                "plugin `{export_name}` returned error code {packed}"
            ));
        }

        let out_ptr = ((packed as u64) >> 32) as usize;
        let out_len = ((packed as u64) & 0xffff_ffff) as usize;
        if out_len > MAX_PAYLOAD_BYTES {
            return Err(anyhow!("plugin output exceeds 512 KiB limit"));
        }

        let mut out_buf = vec![0u8; out_len];
        memory
            .read(&store, out_ptr, &mut out_buf)
            .map_err(|e| anyhow!("failed reading response from wasm memory: {e}"))?;

        String::from_utf8(out_buf).map_err(|e| anyhow!("plugin returned invalid UTF-8: {e}"))
    }
}

fn register_host_imports(linker: &mut Linker<HostState>) -> Result<()> {
    linker.func_wrap(
        "trimarun",
        "host_log",
        |mut caller: Caller<'_, HostState>, ptr: i32, len: i32| {
            if ptr < 0 || len < 0 || (len as usize) > 16_384 {
                return;
            }
            if let Some(mem) = caller.get_export("memory").and_then(|e| e.into_memory()) {
                let mut buf = vec![0u8; len as usize];
                if mem.read(&caller, ptr as usize, &mut buf).is_ok()
                    && let Ok(text) = String::from_utf8(buf)
                {
                    tracing::debug!(plugin_log = %text, "wasm plugin log");
                    caller.data_mut().logs.push(text);
                }
            }
        },
    )?;

    linker.func_wrap(
        "trimarun",
        "host_fs_read",
        |mut caller: Caller<'_, HostState>,
         path_ptr: i32,
         path_len: i32,
         out_ptr: i32,
         out_cap: i32|
         -> i32 {
            if !caller.data().gate.has(PluginCapability::FsRead) {
                return -1;
            }
            if path_ptr < 0 || path_len < 0 || out_ptr < 0 || out_cap < 0 {
                return -2;
            }
            let Some(mem) = caller.get_export("memory").and_then(|e| e.into_memory()) else {
                return -2;
            };
            let mut path_buf = vec![0u8; path_len as usize];
            if mem.read(&caller, path_ptr as usize, &mut path_buf).is_err() {
                return -2;
            }
            let Ok(path_str) = String::from_utf8(path_buf) else {
                return -2;
            };
            let Ok(content) = std::fs::read(&path_str) else {
                return -3;
            };
            let take = content.len().min(out_cap as usize);
            if mem
                .write(&mut caller, out_ptr as usize, &content[..take])
                .is_err()
            {
                return -4;
            }
            take as i32
        },
    )?;

    linker.func_wrap(
        "trimarun",
        "host_net_allowed",
        |caller: Caller<'_, HostState>| -> i32 {
            if caller.data().gate.has(PluginCapability::Network) {
                1
            } else {
                -1
            }
        },
    )?;

    Ok(())
}
