//! Starts Rancher Desktop the moment something talks to docker, and forwards to it after.
//!
//! launchd owns the socket `~/.rd/ondemand.sock` (`dev.radu.rancher-ondemand`) and starts this
//! program at login; it then stays up. `DOCKER_HOST` points at that
//! socket (`.config/fish/conf.d/docker.fish`), so every docker client reaches it, including the
//! ones that ignore `docker context` (act, testcontainers, editor plugins).
//!
//! A connection to a running Rancher costs an `accept`, a `connect` and two copy loops, with no
//! probe. If the connect fails, or the daemon has not answered yet, Rancher is started (hidden, in
//! the background) and the client waits in `connect` until `GET /_ping` succeeds. Nothing is
//! written to the client meanwhile: it would read that as part of the HTTP stream.
//!
//! It is a byte pipe and understands none of the protocol, so hijacked streams (`docker run -it`,
//! `exec`, `attach`, BuildKit's gRPC session) work as they do on the real socket. Each direction
//! passes a half-close on, because `echo x | docker run -i ... cat` depends on it.
//!
//! The probe exists because, while Rancher boots, the forwarded socket accepts connections before
//! the daemon in the VM is up, and a client that gets through then is dropped. A quit Rancher
//! removes the socket, so the next connect fails and that client starts it.
//!
//! The same program quits Rancher again once nothing has used it for a while (see `idle`, and
//! `--check` to run its checks once). A tool that polls docker every few minutes brings Rancher
//! back after each quit; the log (`~/Library/Logs/rancher-ondemand.log`, written by launchd)
//! names the process behind every cold start.
//!
//! About one connection in two thousand does not see the daemon's close until the client closes
//! first. That is a property of the forwarded socket (a plain relay shows it too), and it only
//! matters to a client that reads until EOF. Docker's clients frame responses by length.

mod idle;

use std::ffi::{c_char, c_int, c_long, c_void};
use std::io::{self, Read, Write};
use std::net::Shutdown;
use std::os::fd::{AsRawFd, FromRawFd};
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::PathBuf;
use std::process::Command;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{LazyLock, Mutex};
use std::thread;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

/// Cold start is about a minute; Kubernetes pods coming back make it longer.
const START_TIMEOUT: Duration = Duration::from_secs(300);
/// Between two launches while waiting. `open` on an app that is still starting is harmless but
/// pointless, and a Rancher that is shutting down needs a moment to exit before it can start.
const RELAUNCH_AFTER: Duration = Duration::from_secs(30);
const POLL: Duration = Duration::from_secs(2);
const PING_TIMEOUT: Duration = Duration::from_secs(3);
/// Backs off when `accept` fails, such as at the descriptor limit, instead of spinning on it.
const ACCEPT_RETRY: Duration = Duration::from_millis(50);
const APP: &str = "Rancher Desktop";
const APP_PATTERN: &str = r"Rancher Desktop\.app/Contents/MacOS/Rancher Desktop$";
/// `<sys/un.h>` values, which Rust's std does not export.
const SOL_LOCAL: c_int = 0;
const LOCAL_PEERPID: c_int = 2;

/// `struct tm` from `<time.h>` on macOS.
#[repr(C)]
struct Tm {
    sec: c_int,
    min: c_int,
    hour: c_int,
    mday: c_int,
    mon: c_int,
    year: c_int,
    wday: c_int,
    yday: c_int,
    isdst: c_int,
    gmtoff: c_long,
    zone: *const c_char,
}

unsafe extern "C" {
    fn launch_activate_socket(
        name: *const c_char,
        fds: *mut *mut c_int,
        count: *mut usize,
    ) -> c_int;
    fn getsockopt(
        socket: c_int,
        level: c_int,
        name: c_int,
        value: *mut c_void,
        len: *mut u32,
    ) -> c_int;
    fn localtime_r(time: *const i64, out: *mut Tm) -> *mut Tm;
}

/// Rancher's directory: the daemon socket, and `bin/` with its docker and rdctl.
static RD: LazyLock<PathBuf> =
    LazyLock::new(|| PathBuf::from(std::env::var_os("HOME").expect("HOME is set")).join(".rd"));
/// The real daemon socket, which Rancher forwards from its VM.
static UPSTREAM: LazyLock<PathBuf> = LazyLock::new(|| RD.join("docker.sock"));

/// Whether the daemon has answered a ping since the last failed connect.
static READY: AtomicBool = AtomicBool::new(false);
/// Held while one connection starts Rancher, so the others wait for it instead of launching again.
static STARTING: Mutex<()> = Mutex::new(());

/// One line on stderr, which launchd writes to the log file.
fn log(msg: &str) {
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| d.as_secs() as i64);
    // SAFETY: an all-zero `Tm` is a valid value, and both pointers are valid for the call.
    let mut tm: Tm = unsafe { std::mem::zeroed() };
    unsafe { localtime_r(&now, &mut tm) };
    eprintln!(
        "{:04}-{:02}-{:02}T{:02}:{:02}:{:02} [{}] {msg}",
        tm.year + 1900,
        tm.mon + 1,
        tm.mday,
        tm.hour,
        tm.min,
        tm.sec,
        std::process::id()
    );
}

/// True if the daemon behind the real socket answers `GET /_ping`.
fn ping() -> bool {
    let Ok(mut s) = UnixStream::connect(&*UPSTREAM) else {
        return false;
    };
    let _ = s.set_read_timeout(Some(PING_TIMEOUT));
    let mut head = [0u8; 32];
    if s.write_all(b"GET /_ping HTTP/1.0\r\n\r\n").is_err() {
        return false;
    }
    let n = s.read(&mut head).unwrap_or(0);
    let head = &head[..n];
    head.starts_with(b"HTTP/1.") && head.windows(5).any(|w| w == b" 200 ")
}

/// `pid command` of whoever connected, for the log.
fn peer_description(client: &UnixStream) -> String {
    let mut pid: c_int = 0;
    let mut len = size_of::<c_int>() as u32;
    // SAFETY: `pid` and `len` are valid for the call, and `len` is the size of `pid`.
    let rc = unsafe {
        getsockopt(
            client.as_raw_fd(),
            SOL_LOCAL,
            LOCAL_PEERPID,
            (&raw mut pid).cast(),
            &mut len,
        )
    };
    if rc != 0 {
        return "unknown client".into();
    }
    let cmd = Command::new("ps")
        .args(["-o", "command=", "-p", &pid.to_string()])
        .output();
    let cmd = cmd.map(|o| {
        String::from_utf8_lossy(&o.stdout)
            .trim()
            .chars()
            .take(200)
            .collect::<String>()
    });
    format!("{pid} {}", cmd.unwrap_or_default())
}

fn app_running() -> bool {
    Command::new("pgrep")
        .args(["-f", APP_PATTERN])
        .output()
        .is_ok_and(|o| o.status.success())
}

/// Blocks until the daemon answers, starting Rancher if it is not running.
fn wait_for_daemon(client: &UnixStream) -> bool {
    let _starting = STARTING.lock().unwrap_or_else(|e| e.into_inner());
    if ping() {
        return true; // another connection brought it up while this one waited for the lock
    }
    log(&format!(
        "daemon down, starting {APP} for: {}",
        peer_description(client)
    ));
    let started = Instant::now();
    let mut next_launch = started;
    while started.elapsed() < START_TIMEOUT {
        if Instant::now() >= next_launch && !app_running() {
            // -g: stay in the background, -j: hidden. Rancher also starts without a window.
            let _ = Command::new("open").args(["-g", "-j", "-a", APP]).output();
            next_launch = Instant::now() + RELAUNCH_AFTER;
        }
        thread::sleep(POLL);
        if ping() {
            log(&format!("daemon up after {}s", started.elapsed().as_secs()));
            return true;
        }
    }
    log(&format!(
        "gave up after {}s, daemon still down",
        START_TIMEOUT.as_secs()
    ));
    false
}

fn open_upstream(client: &UnixStream) -> Option<UnixStream> {
    if READY.load(Ordering::Relaxed) {
        if let Ok(up) = UnixStream::connect(&*UPSTREAM) {
            return Some(up);
        }
        READY.store(false, Ordering::Relaxed);
    }
    if !wait_for_daemon(client) {
        return None;
    }
    READY.store(true, Ordering::Relaxed);
    UnixStream::connect(&*UPSTREAM)
        .inspect_err(|e| log(&format!("cannot reach the daemon: {e}")))
        .ok()
}

/// Copy until `src` closes, then pass the half-close on.
fn pump(mut src: &UnixStream, mut dst: &UnixStream) {
    let _ = io::copy(&mut src, &mut dst);
    let _ = dst.shutdown(Shutdown::Write);
}

fn handle(client: UnixStream) {
    let Some(up) = open_upstream(&client) else {
        return;
    };
    thread::scope(|s| {
        s.spawn(|| pump(&client, &up));
        pump(&up, &client);
        // The daemon hung up. Closing the client's side too ends the other direction's read.
        let _ = client.shutdown(Shutdown::Both);
    });
}

/// The listening socket launchd holds for the `Listeners` entry of the plist.
fn launchd_listener() -> UnixListener {
    let mut fds: *mut c_int = std::ptr::null_mut();
    let mut count: usize = 0;
    // SAFETY: both out-pointers are valid; on success `fds` is a malloc'd array of `count` fds.
    let rc = unsafe { launch_activate_socket(c"Listeners".as_ptr(), &mut fds, &mut count) };
    if rc != 0 || count == 0 {
        eprintln!(
            "launchd has no `Listeners` socket for this process (error {rc}); it must be started by launchd"
        );
        std::process::exit(1);
    }
    // SAFETY: launchd returned `count >= 1` valid listening sockets, and this takes the first.
    unsafe { UnixListener::from_raw_fd(*fds) }
}

fn main() {
    if std::env::args().nth(1).as_deref() == Some("--check") {
        idle::report();
        return;
    }
    thread::spawn(idle::monitor);
    for conn in launchd_listener().incoming() {
        match conn {
            Ok(client) => {
                thread::spawn(move || {
                    handle(client);
                    idle::touch();
                });
            }
            Err(e) => {
                log(&format!("accept failed: {e}"));
                thread::sleep(ACCEPT_RETRY);
            }
        }
    }
}
