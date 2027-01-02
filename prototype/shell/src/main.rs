// MR Studio desktop shell — week-1 prototype.
// Opens a local loading page, starts the R engine, then points the window at
// the engine's one-time login URL. Kills the engine when the app exits.
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]

mod engine;
mod smoke;

use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Mutex;
use std::time::{Duration, Instant};
use tauri::{AppHandle, Manager, RunEvent, Url, WebviewUrl, WebviewWindowBuilder};

struct EngineState(Mutex<Option<engine::Engine>>);

// Round 119 (I-216): set when the app quits, so the engine stopped on purpose is not restarted
static QUITTING: AtomicBool = AtomicBool::new(false);
// Round 119 (I-216): at most this many automatic restarts within RESTART_WINDOW; then the window shows why it stopped
const MAX_RESTARTS: usize = 3;
const RESTART_WINDOW: Duration = Duration::from_secs(600);

/// Starts the engine and points the window at it. Returns false when it could not start (the window then shows why).
fn launch(handle: &AppHandle, resource_dir: &PathBuf, log_path: &PathBuf, loading_url: &Url) -> bool {
    let (r_home, engine_dir) = engine::locate(resource_dir);
    let nh = handle.clone();
    let notify: Box<dyn Fn(String, String) + Send> = Box::new(move |title, body| {
        use tauri_plugin_notification::NotificationExt;
        let _ = nh.notification().builder().title(title).body(body).show();
    });
    let win = handle.get_webview_window("main");
    // Round 136 (A-477): 600 seconds (it was 90), because a permission question of the system holds the engine until it is answered; the
    // test of the build pipeline keeps 90
    let wait = if std::env::var_os("MRGUI_SMOKE").is_some() { 90 } else { 600 };
    match engine::start(&r_home, &engine_dir, log_path, Duration::from_secs(wait), notify) {
        Ok(eng) => {
            let url = format!("http://127.0.0.1:{}/auth?t={}", eng.port, eng.login_token);
            *handle.state::<EngineState>().0.lock().unwrap() = Some(eng);
            // the smoke test logs in itself with the one-time token, so the window is not pointed at it then
            if std::env::var_os("MRGUI_SMOKE").is_none() {
                if let (Some(w), Ok(u)) = (win, url.parse()) { let _ = w.navigate(u); }
            }
            true
        }
        Err(msg) => {
            engine::log_line(log_path, &format!("engine could not start: {msg}"));
            show_error(handle, loading_url, &msg);
            false
        }
    }
}

fn show_error(handle: &AppHandle, loading_url: &Url, msg: &str) {
    let mut u = loading_url.clone();
    u.query_pairs_mut().append_pair("error", msg);
    if let Some(w) = handle.get_webview_window("main") { let _ = w.navigate(u); }
}

/// Round 119 (I-216): watches the engine. When it ends while the app is open (a crash, or a signal from another program: on
/// 14 Dec 2026 a test clean-up's `pkill -f` killed it, and nothing was logged), the shell writes the time and the exit code or
/// signal into engine.log and starts a new engine, which reopens the window; after MAX_RESTARTS within RESTART_WINDOW it stops
/// trying and the window says why.
fn supervise(handle: AppHandle, resource_dir: PathBuf, log_path: PathBuf, loading_url: Url) {
    let mut restarts: Vec<Instant> = Vec::new();
    let theme_file = engine::window_theme_file(&log_path);
    let mut theme_now = String::new();
    loop {
        std::thread::sleep(Duration::from_secs(1));
        if QUITTING.load(Ordering::SeqCst) { return; }
        apply_window_theme(&handle, &theme_file, &mut theme_now);
        let ended = {
            let state = handle.state::<EngineState>();
            let mut guard = state.0.lock().unwrap();
            match guard.as_mut().map(|e| e.child.try_wait()) {
                Some(Ok(Some(status))) => { guard.take(); Some(engine::describe_exit(&status)) }
                Some(Err(e)) => { guard.take(); Some(format!("could not be watched ({e})")) }
                _ => None,
            }
        };
        let Some(how) = ended else { continue };
        if QUITTING.load(Ordering::SeqCst) { return; }
        engine::log_line(&log_path, &format!("engine ended while the app was open: {how}"));
        restarts.retain(|t| t.elapsed() < RESTART_WINDOW);
        if restarts.len() >= MAX_RESTARTS {
            engine::log_line(&log_path, "not restarted: it ended too often within ten minutes");
            show_error(&handle, &loading_url, &format!("The analysis engine stopped ({how}) and stopped again each time it was restarted. \
                Close MR Studio and open it again; if it keeps stopping, send the file engine.log from the app's log folder. \
                It can hold names of folders on this computer, so look at it first."));
            return;
        }
        restarts.push(Instant::now());
        engine::log_line(&log_path, "restarting the engine");
        if !launch(&handle, &resource_dir, &log_path, &loading_url) { return; }
    }
}

/// Round 119 (I-360): the title bar followed the system's light or dark setting, so a dark app theme had a white title bar on
/// Windows (and a light one a dark bar when the system was dark). The engine writes the app theme's look into a file; when it
/// changes, the window takes it.
fn apply_window_theme(handle: &AppHandle, path: &PathBuf, now: &mut String) {
    let Ok(t) = std::fs::read_to_string(path) else { return };
    let t = t.trim().to_string();
    if t == *now { return; }
    let theme = match t.as_str() { "dark" => tauri::Theme::Dark, "light" => tauri::Theme::Light, _ => return };
    if let Some(w) = handle.get_webview_window("main") {
        if w.set_theme(Some(theme)).is_ok() { *now = t; }
    }
}

/// The build pipeline's smoke test (MRGUI_SMOKE=1): the C10 handshake of the engine, then (Round 119, I-216) the engine is
/// stopped from outside, as on 14 Dec 2026, and the shell must log how it ended, start a new engine and pass the handshake again.
fn smoke_with_restart(handle: &AppHandle, resource_dir: &PathBuf, log_path: &PathBuf, loading_url: &Url) -> bool {
    if !launch(handle, resource_dir, log_path, loading_url) { println!("FAIL engine start (see engine.log)"); return false; }
    let first = |h: &AppHandle| h.state::<EngineState>().0.lock().unwrap().as_ref().map(|e| (e.child.id(), e.port, e.login_token.clone()));
    let Some((pid1, port1, tok1)) = first(handle) else { println!("FAIL engine state missing"); return false; };
    let mut ok = smoke::run(port1, &tok1);
    let (h2, r2, l2, u2) = (handle.clone(), resource_dir.clone(), log_path.clone(), loading_url.clone());
    std::thread::spawn(move || supervise(h2, r2, l2, u2));
    if let Some(e) = handle.state::<EngineState>().0.lock().unwrap().as_mut() { let _ = e.child.kill(); }
    let t0 = Instant::now();
    let mut second = None;
    while t0.elapsed() < Duration::from_secs(150) {
        std::thread::sleep(Duration::from_millis(500));
        if let Some((pid, port, tok)) = first(handle) { if pid != pid1 { second = Some((port, tok)); break; } }
    }
    let log = std::fs::read_to_string(log_path).unwrap_or_default();
    let logged = log.contains("engine ended while the app was open:") && log.contains("restarting the engine");
    println!("{} engine stopped from outside: the shell logs how it ended and restarts it", if second.is_some() && logged { "PASS" } else { "FAIL" });
    ok &= second.is_some() && logged;
    if let Some((port, tok)) = second { ok &= smoke::run(port, &tok); }
    QUITTING.store(true, Ordering::SeqCst);
    ok
}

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
            // MRGUI_LOG_DIR: tests and local runs of the shell keep their log apart from the installed app's
            let log_dir = std::env::var_os("MRGUI_LOG_DIR").map(PathBuf::from).map(Ok).unwrap_or_else(|| app.path().app_log_dir())?;
            let log_path = log_dir.join("engine.log");
            engine::rotate_log(&log_path);   // Round 119 (I-216): the previous session's log is kept as engine.previous.log
            let handle = app.handle().clone();

            std::thread::spawn(move || {
                if std::env::var_os("MRGUI_SMOKE").is_some() {
                    let passed = smoke_with_restart(&handle, &resource_dir, &log_path, &loading_url);
                    handle.exit(if passed { 0 } else { 1 });
                    return;
                }
                if launch(&handle, &resource_dir, &log_path, &loading_url) {
                    supervise(handle, resource_dir, log_path, loading_url);
                }
            });
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("error while building MR Studio");

    app.run(|handle, event| {
        if let RunEvent::ExitRequested { .. } = event {
            QUITTING.store(true, Ordering::SeqCst);
        }
        if let RunEvent::Exit = event {
            QUITTING.store(true, Ordering::SeqCst);
            if let Some(mut eng) = handle.state::<EngineState>().0.lock().unwrap().take() {
                let _ = eng.child.kill();
                let _ = eng.child.wait();
            }
        }
    });
}
