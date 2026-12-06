// MR Studio desktop shell — week-1 prototype.
// Opens a local loading page, starts the R engine, then points the window at
// the engine's one-time login URL. Kills the engine when the app exits.
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]

mod engine;
mod smoke;

use std::sync::Mutex;
use std::time::Duration;
use tauri::{Manager, RunEvent, WebviewUrl, WebviewWindowBuilder};

struct EngineState(Mutex<Option<engine::Engine>>);

fn main() {
    let app = tauri::Builder::default()
        .plugin(tauri_plugin_notification::init())   // Round 72e: "run finished" notifications shown as MR Studio
        .manage(EngineState(Mutex::new(None)))
        .setup(|app| {
            let win = WebviewWindowBuilder::new(app, "main", WebviewUrl::App("index.html".into()))
                .title("MR Studio")
                .inner_size(1440.0, 900.0)
                .min_inner_size(1024.0, 700.0)
                // Round 80: keep the page running when the window is covered, hidden or minimised (macOS 14 and later); otherwise macOS
                // pauses it and the Run screen catches up only when the window comes back (the engine itself never stops)
                .background_throttling(tauri::utils::config::BackgroundThrottlingPolicy::Disabled)
                // Round 115: studies are dragged between projects inside the page; on Windows the page gets drag and drop events only
                // when the window's own file-drop handler is off (files are imported with a file picker, so it is not used)
                .disable_drag_drop_handler()
                .build()?;
            let loading_url = win.url()?;
            let resource_dir = app.path().resource_dir()?;
            let log_path = app.path().app_log_dir()?.join("engine.log");
            let handle = app.handle().clone();

            std::thread::spawn(move || {
                let (r_home, engine_dir) = engine::locate(&resource_dir);
                let nh = handle.clone();
                let notify: Box<dyn Fn(String, String) + Send> = Box::new(move |title, body| {
                    use tauri_plugin_notification::NotificationExt;
                    let _ = nh.notification().builder().title(title).body(body).show();
                });
                match engine::start(&r_home, &engine_dir, &log_path, Duration::from_secs(90), notify) {
                    Ok(eng) => {
                        if std::env::var_os("MRGUI_SMOKE").is_some() {
                            let passed = smoke::run(eng.port, &eng.login_token);
                            *handle.state::<EngineState>().0.lock().unwrap() = Some(eng);
                            handle.exit(if passed { 0 } else { 1 });
                            return;
                        }
                        let url = format!("http://127.0.0.1:{}/auth?t={}", eng.port, eng.login_token);
                        *handle.state::<EngineState>().0.lock().unwrap() = Some(eng);
                        if let Ok(u) = url.parse() { let _ = win.navigate(u); }
                    }
                    Err(msg) => {
                        if std::env::var_os("MRGUI_SMOKE").is_some() {
                            println!("FAIL engine start: {msg}");
                            handle.exit(1);
                            return;
                        }
                        let mut u = loading_url.clone();
                        u.query_pairs_mut().append_pair("error", &msg);
                        let _ = win.navigate(u);
                    }
                }
            });
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("error while building MR Studio");

    app.run(|handle, event| {
        if let RunEvent::Exit = event {
            if let Some(mut eng) = handle.state::<EngineState>().0.lock().unwrap().take() {
                let _ = eng.child.kill();
                let _ = eng.child.wait();
            }
        }
    });
}
