mod keymap;
mod state;
mod syntax;
mod theme;
mod views;

use std::path::PathBuf;

use gpui::{AppContext as _, Bounds, Size, WindowBounds, WindowOptions, px};
use gpui_component::Root;
use gpui_component::theme::{Theme, ThemeMode};

fn main() {
    tracing_subscriber::fmt()
        .with_writer(std::io::stderr)
        .init();

    let socket = std::env::var("TRIMARUN_SOCKET").ok().map(PathBuf::from);
    let bridge = std::sync::Arc::new(state::DaemonBridge::spawn(socket));

    gpui_platform::application()
        .with_assets(gpui_kit_assets::Assets)
        .run(move |cx| {
            gpui_component::init(cx);
            keymap::register_keybindings(cx);
            Theme::change(ThemeMode::Dark, None, cx);

            let bounds = Bounds::centered(None, Size::new(px(1480.0), px(920.0)), cx);
            let options = WindowOptions {
                window_bounds: Some(WindowBounds::Windowed(bounds)),
                titlebar: Some(gpui::TitlebarOptions {
                    title: Some("Trimarun".into()),
                    ..Default::default()
                }),
                ..Default::default()
            };

            let bridge_clone = bridge.clone();
            cx.spawn(async move |cx| {
                let handle = cx
                    .open_window(options, |window, cx| {
                        let view = cx.new(|cx| views::Workbench::new(bridge_clone, window, cx));
                        cx.new(|cx| Root::new(view, window, cx))
                    })
                    .await;

                #[cfg(feature = "capture")]
                if let (Ok(win), Ok(out_path)) = (handle, std::env::var("TRIMARUN_SNAPSHOT_OUT")) {
                    cx.background_executor()
                        .timer(std::time::Duration::from_millis(2000))
                        .await;
                    let _ = cx.update_window(win.into(), |_, window, cx| {
                        match window.render_to_image() {
                            Ok(img) => {
                                if let Err(e) = img.save(&out_path) {
                                    eprintln!("snapshot save error: {e}");
                                }
                            }
                            Err(e) => eprintln!("render_to_image error: {e:#}"),
                        }
                        cx.quit();
                    });
                }
                #[cfg(not(feature = "capture"))]
                let _ = handle;
            })
            .detach();
        });
}
