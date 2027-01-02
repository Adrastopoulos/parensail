use gpui::{App, KeyBinding, actions};

actions!(
    trimarun,
    [
        ToggleCommandPalette,
        ToggleFilePicker,
        ToggleSplitPanes,
        CycleDiffScope,
        ToggleTerminalDrawer,
        ToggleSymbolicInspector,
        ToggleAsideDrawer,
        SendComposer,
        QueueComposer,
        SteerComposer,
        DismissOrStop,
    ]
);

pub fn register_keybindings(cx: &mut App) {
    cx.bind_keys([
        KeyBinding::new("cmd-k", ToggleCommandPalette, None),
        KeyBinding::new("ctrl-k", ToggleCommandPalette, None),
        KeyBinding::new("cmd-p", ToggleFilePicker, None),
        KeyBinding::new("ctrl-p", ToggleFilePicker, None),
        KeyBinding::new("cmd-\\", ToggleSplitPanes, None),
        KeyBinding::new("ctrl-\\", ToggleSplitPanes, None),
        KeyBinding::new("cmd-shift-d", CycleDiffScope, None),
        KeyBinding::new("ctrl-shift-d", CycleDiffScope, None),
        KeyBinding::new("cmd-j", ToggleTerminalDrawer, None),
        KeyBinding::new("ctrl-j", ToggleTerminalDrawer, None),
        KeyBinding::new("cmd-shift-s", ToggleSymbolicInspector, None),
        KeyBinding::new("ctrl-shift-s", ToggleSymbolicInspector, None),
        KeyBinding::new("cmd-b", ToggleAsideDrawer, None),
        KeyBinding::new("ctrl-b", ToggleAsideDrawer, None),
        KeyBinding::new("cmd-enter", SendComposer, None),
        KeyBinding::new("ctrl-enter", SendComposer, None),
        KeyBinding::new("alt-enter", QueueComposer, None),
        KeyBinding::new("cmd-shift-enter", SteerComposer, None),
        KeyBinding::new("ctrl-shift-enter", SteerComposer, None),
        KeyBinding::new("escape", DismissOrStop, None),
    ]);
}
