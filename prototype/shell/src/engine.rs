//! Starts and stops the bundled R engine (contracts C10).
//!
//! The secret and one-time login token are generated here and passed on the
//! engine's standard input, never as arguments or environment variables. The
//! engine answers with one JSON line on standard output once it is listening.

use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

pub struct Engine {
    pub child: Child,
    pub port: u16,
    pub login_token: String,
}

fn random_hex(bytes: usize) -> Result<String, String> {
    let mut buf = vec![0u8; bytes];
    getrandom::getrandom(&mut buf).map_err(|e| format!("random generator failed: {e}"))?;
    Ok(buf.iter().map(|b| format!("{b:02x}")).collect())
}

/// Locations of the R home and engine scripts. Development builds may point
/// elsewhere with MRGUI_R_HOME and MRGUI_ENGINE_DIR.
pub fn locate(resource_dir: &Path) -> (PathBuf, PathBuf) {
    let r_home = std::env::var_os("MRGUI_R_HOME").map(PathBuf::from).unwrap_or_else(|| {
        if cfg!(windows) { resource_dir.join("runtime").join("Lib").join("R") }
        else { resource_dir.join("runtime").join("lib").join("R") }
    });
    let engine_dir = std::env::var_os("MRGUI_ENGINE_DIR").map(PathBuf::from)
        .unwrap_or_else(|| resource_dir.join("engine"));
    (r_home, engine_dir)
}

/// The R executable started directly (the `Rscript` wrapper is not relocatable).
fn r_binary(r_home: &Path) -> PathBuf {
    if cfg!(windows) { r_home.join("bin").join("x64").join("Rterm.exe") }
    else { r_home.join("bin").join("exec").join("R") }
}

/// Round 119 (I-341): the folders of the Windows runtime that hold the DLLs R and the compiled packages need (libgcc_s_seh-1.dll
/// and the other conda-forge libraries are in Library\bin, not beside Rterm.exe), in the order conda activation puts them on PATH.
/// Windows looks for a DLL only beside the program, in the system folders and on PATH, so without them R did not start on a
/// clean PC (build-88, a tester: "libgcc_s_seh-1.dll was not found"). The runtime is two levels above R_HOME (runtime\Lib\R).
fn runtime_dll_dirs(r_home: &Path) -> Vec<PathBuf> {
    let rt = r_home.parent().and_then(Path::parent).map(Path::to_path_buf).unwrap_or_else(|| r_home.to_path_buf());
    vec![rt.clone(), rt.join("Library").join("mingw-w64").join("bin"), rt.join("Library").join("usr").join("bin"),
         rt.join("Library").join("bin"), rt.join("Scripts"), rt.join("bin"), r_home.join("bin").join("x64")]
}

/// PATH for the engine: the runtime's folders first, then the user's PATH as it was. Every R the engine starts inherits it.
fn engine_path(r_home: &Path, old: Option<std::ffi::OsString>, sep: &str) -> std::ffi::OsString {
    let mut out = std::ffi::OsString::new();
    for (i, d) in runtime_dll_dirs(r_home).iter().enumerate() { if i > 0 { out.push(sep); } out.push(d.as_os_str()); }
    if let Some(o) = old.filter(|o| !o.is_empty()) { out.push(sep); out.push(o); }
    out
}

/// `notify` receives (title, body) for every notification line the engine prints after its ready line (Round 72e).
pub fn start(r_home: &Path, engine_dir: &Path, log_path: &Path, timeout: Duration, notify: Box<dyn Fn(String, String) + Send>) -> Result<Engine, String> {
    let secret = random_hex(32)?;
    let login_token = random_hex(32)?;
    let bin = r_binary(r_home);
    if !bin.exists() {
        return Err(format!("R engine not found at {}", bin.display()));
    }
    if let Some(dir) = log_path.parent() { let _ = std::fs::create_dir_all(dir); }
    // Round 119 (I-216): appended, so a restart keeps what the stopped engine wrote; the shell rotates it once per app start
    let mut log = std::fs::OpenOptions::new().create(true).append(true).open(log_path).map_err(|e| format!("cannot open log: {e}"))?;
    let _ = writeln!(log, "=== {} engine starting ===", utc_now());

    let mut cmd = Command::new(&bin);
    cmd.arg("--no-echo").arg("--no-restore").arg("--vanilla")
        .arg(format!("--file={}", engine_dir.join("main.R").display()))
        .env("R_HOME", r_home)
        .env("R_SHARE_DIR", r_home.join("share"))
        .env("R_INCLUDE_DIR", r_home.join("include"))
        .env("R_DOC_DIR", r_home.join("doc"))
        .env("OMP_NUM_THREADS", "1")            // contracts C8.4: one thread per task
        .env("OPENBLAS_NUM_THREADS", "1")
        .env("MKL_NUM_THREADS", "1")
        .env("MKL_THREADING_LAYER", "SEQUENTIAL") // Round 119 (I-181): MKL on Windows threads through TBB otherwise
        .env("MKL_CBWR", "COMPATIBLE") // Round 119 (I-182): one MKL code path on every CPU and for any memory alignment
        .env("MRGUI_WINDOW_THEME_FILE", window_theme_file(log_path)) // Round 119 (I-360): the engine writes "dark" or "light" here for the title bar
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::from(log.try_clone().map_err(|e| format!("cannot open log: {e}"))?));
    if !cfg!(windows) {
        cmd.env("LANG", "en_US.UTF-8").env("LC_ALL", "en_US.UTF-8"); // contracts C10.1
    }
    if cfg!(windows) {
        cmd.env("PATH", engine_path(r_home, std::env::var_os("PATH"), ";")); // Round 119 (I-341)
    }
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt;
        const CREATE_NO_WINDOW: u32 = 0x0800_0000;
        cmd.creation_flags(CREATE_NO_WINDOW);
    }

    let mut child = cmd.spawn().map_err(|e| format!("cannot start engine: {e}"))?;
    log_line(log_path, &format!("engine started, pid {}", child.id()));
    #[cfg(windows)]
    if let Err(e) = kill_with_shell(&child) {
        let _ = child.kill();
        return Err(e);
    }
    {
        let mut stdin = child.stdin.take().ok_or("engine stdin unavailable")?;
        let init = serde_json::json!({ "secret": secret, "login_token": login_token,
                                       "parent_pid": std::process::id() });
        writeln!(stdin, "{init}").map_err(|e| format!("cannot send secrets: {e}"))?;
    } // stdin dropped here: the engine sees end of input

    let stdout = child.stdout.take().ok_or("engine stdout unavailable")?;
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let mut reader = BufReader::new(stdout);
        let mut line = String::new();
        let _ = reader.read_line(&mut line);
        let _ = tx.send(line);
        // Round 72e: keep reading, so the engine's output never fills the pipe, and show its notifications
        // (one line each: MRSTUDIO_NOTIFY {"title": ..., "body": ...}). Nothing else on this channel is acted on.
        let mut next = String::new();
        while reader.read_line(&mut next).map(|n| n > 0).unwrap_or(false) {
            if let Some(rest) = next.trim().strip_prefix("MRSTUDIO_NOTIFY ") {
                if let Ok(v) = serde_json::from_str::<serde_json::Value>(rest) {
                    let title = v.get("title").and_then(|t| t.as_str()).unwrap_or("MR Studio").chars().take(80).collect::<String>();
                    let body = v.get("body").and_then(|t| t.as_str()).unwrap_or("").chars().take(240).collect::<String>();
                    notify(title, body);
                }
            }
            next.clear();
        }
    });
    let line = match rx.recv_timeout(timeout) {
        Ok(l) => l,
        Err(_) => { let _ = child.kill(); return Err("It did not become ready in time. Quit MR Studio and start it again. If your computer shows a question, for example about access to a folder, please answer it first.".into()); }
    };
    let ready: serde_json::Value = serde_json::from_str(line.trim())
        .map_err(|_| { let _ = child.kill(); format!("unexpected engine output: {}", line.trim()) })?;
    let port = ready.get("port").and_then(|p| p.as_u64()).filter(|p| *p > 0 && *p < 65536)
        .ok_or_else(|| { let _ = child.kill(); "engine did not report a port".to_string() })? as u16;
    Ok(Engine { child, port, login_token })
}

/// Round 119 (I-216): the current time in UTC, as 2026-12-14 12:08:18 UTC (no date crate is needed for one line per event).
pub fn utc_now() -> String {
    let s = SystemTime::now().duration_since(UNIX_EPOCH).map(|d| d.as_secs()).unwrap_or(0) as i64;
    let (days, rem) = (s.div_euclid(86_400), s.rem_euclid(86_400));
    // civil date from days since 1970-01-01 (Howard Hinnant's algorithm)
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = yoe + era * 400 + if m <= 2 { 1 } else { 0 };
    format!("{y:04}-{m:02}-{d:02} {:02}:{:02}:{:02} UTC", rem / 3_600, rem % 3_600 / 60, rem % 60)
}

/// Round 119 (I-216): one line in the engine log, written by the shell (the engine's own messages go there too).
pub fn log_line(log_path: &Path, text: &str) {
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(log_path) {
        let _ = writeln!(f, "=== {} {} ===", utc_now(), text);
    }
}

/// Round 119 (I-216): how the engine ended, for the log and the page: its exit code, or the signal that stopped it.
pub fn describe_exit(status: &ExitStatus) -> String {
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if let Some(sig) = status.signal() {
            let name = match sig { 1 => "SIGHUP", 2 => "SIGINT", 3 => "SIGQUIT", 6 => "SIGABRT", 9 => "SIGKILL", 10 => "SIGBUS", 11 => "SIGSEGV", 13 => "SIGPIPE", 15 => "SIGTERM", _ => "signal" };
            return format!("stopped by signal {sig} ({name}){}", if sig == 9 || sig == 15 { ", sent by another program or by the system" } else { "" });
        }
    }
    match status.code() { Some(c) => format!("exited with code {c}"), None => "exited".into() }
}

/// Round 119 (I-216): keep the log of the previous app session as engine.previous.log, so an engine that stopped is still
/// explained after the app is reopened (the old code truncated engine.log at every start).
pub fn rotate_log(log_path: &Path) {
    if std::fs::metadata(log_path).map(|m| m.len() > 0).unwrap_or(false) {
        let _ = std::fs::rename(log_path, log_path.with_file_name("engine.previous.log"));
    }
}

/// Windows: put the engine in a job object that is killed when the last handle
/// to it closes. The handle is deliberately kept open for the life of the shell,
/// so the OS stops the engine if the shell exits or crashes.
#[cfg(windows)]
fn kill_with_shell(child: &Child) -> Result<(), String> {
    use std::os::windows::io::AsRawHandle;
    use windows_sys::Win32::System::JobObjects::{
        AssignProcessToJobObject, CreateJobObjectW, JobObjectExtendedLimitInformation,
        SetInformationJobObject, JOBOBJECT_EXTENDED_LIMIT_INFORMATION, JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE,
    };
    unsafe {
        let job = CreateJobObjectW(std::ptr::null(), std::ptr::null());
        if job.is_null() {
            return Err("cannot create job object".into());
        }
        let mut info: JOBOBJECT_EXTENDED_LIMIT_INFORMATION = std::mem::zeroed();
        info.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
        let ok = SetInformationJobObject(
            job,
            JobObjectExtendedLimitInformation,
            &info as *const _ as *const core::ffi::c_void,
            std::mem::size_of::<JOBOBJECT_EXTENDED_LIMIT_INFORMATION>() as u32,
        );
        if ok == 0 {
            return Err("cannot configure job object".into());
        }
        if AssignProcessToJobObject(job, child.as_raw_handle() as _) == 0 {
            return Err("cannot assign engine to job object".into());
        }
        // `job` is intentionally never closed: closing happens when the shell exits.
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    // Round 119 (I-341): the engine's PATH starts with the runtime's DLL folders and keeps the user's PATH after them
    #[test]
    fn engine_path_puts_the_runtime_first() {
        let rh = Path::new("C").join("MR Studio").join("runtime").join("Lib").join("R");
        let rt = Path::new("C").join("MR Studio").join("runtime");
        let p = engine_path(&rh, Some("C:\\Windows\\System32;C:\\Windows".into()), ";").into_string().unwrap();
        let parts: Vec<&str> = p.split(';').collect();
        let want: Vec<PathBuf> = vec![rt.clone(), rt.join("Library").join("mingw-w64").join("bin"), rt.join("Library").join("usr").join("bin"),
            rt.join("Library").join("bin"), rt.join("Scripts"), rt.join("bin"), rh.join("bin").join("x64")];
        assert_eq!(parts.len(), 9);
        for (a, b) in parts.iter().zip(want.iter()) { assert_eq!(Path::new(a), b.as_path()); }
        assert_eq!(&parts[7..], &["C:\\Windows\\System32", "C:\\Windows"]);
        assert!(parts.contains(&rt.join("Library").join("bin").to_str().unwrap()));
        let q = engine_path(&rh, None, ";").into_string().unwrap();
        assert_eq!(q.split(';').count(), 7);
        assert!(!q.ends_with(';'));
        assert_eq!(engine_path(&rh, Some("".into()), ";"), engine_path(&rh, None, ";"));
    }
}

/// Round 119 (I-360): the file where the engine writes "dark" or "light" for the app's theme, beside engine.log; the shell reads it and
/// gives the window (title bar included) the same light or dark look, on Windows and macOS
pub fn window_theme_file(log_path: &Path) -> PathBuf {
    log_path.with_file_name("window_theme.txt")
}
