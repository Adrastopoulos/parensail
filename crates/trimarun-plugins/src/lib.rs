pub mod capability;
pub mod manager;
pub mod manifest;
pub mod sandbox;

pub use capability::CapabilityGate;
pub use manager::PluginManager;
pub use manifest::load_manifest;
pub use sandbox::WasmPluginSandbox;
