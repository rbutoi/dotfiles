//! Starts Rancher Desktop the moment something talks to docker, and forwards to it after.
//!
//! launchd owns the socket `~/.rd/ondemand.sock` (`dev.radu.rancher-ondemand`) and starts this
//! program on the first connection. `DOCKER_HOST` points at that socket
//! (`.config/fish/conf.d/docker.fish`), so every docker client reaches it, including the ones
//! that ignore `docker context` (act, testcontainers, editor plugins).
//!
//! It is one resident process, so a connection to a running Rancher costs an `accept`, a
//! `connect` and two copy loops, and nothing else. Spawning a process per connection (what
//! launchd's inetd mode does) was most of the 80 ms an earlier Python version added to every
//! `docker` command.
//!
//! What one connection does:
//!
//! 1. If the real daemon (`~/.rd/docker.sock`) answered last time, connect to it and copy bytes
//!    both ways until it hangs up. There is no probe on this path.
//! 2. If the connect fails, or the daemon never answered, start Rancher Desktop (hidden, in the
//!    background), wait until `GET /_ping` succeeds, then do step 1. The client sits in `connect`
//!    the whole time, so the first `docker ps` of the day takes about as long as Rancher boots.
//!    Nothing is written to the client: it would read that as part of the HTTP stream.
//!
//! It is a byte pipe and understands none of the protocol, so hijacked streams (`docker run -it`,
//! `exec`, `attach`, BuildKit's gRPC session) work as they do on the real socket. Each direction
//! passes a half-close on, because `echo x | docker run -i ... cat` depends on it.
//!
//! The probe exists because, while Rancher boots, the forwarded socket accepts connections before
//! the daemon in the VM is up, and a client that gets through then is dropped. A quit Rancher
//! removes the socket, so the connect in step 1 fails and sends the next client to step 2.
//!
//! `rancher-idle-quit.py` talks to the real socket, so checking whether Rancher is idle never
//! starts it. The flip side is that a tool polling docker every few minutes brings Rancher back
//! after each idle quit. The log names the process behind every cold start
//! (`~/Library/Logs/rancher-ondemand.log`), so such a tool is easy to find.
//!
//! Known property of the forwarded socket, not of this program: about one connection in two
//! thousand does not see the daemon's close until the client closes first. A plain Python relay
//! shows the same rate and a client on the real socket never does. It only affects a client that
//! reads until EOF (an HTTP/1.0 request); docker's clients frame responses by length on kept-alive
//! connections, and the probe below reads a status line, so none of them wait on it.
//!
//! Build with `cargo build --release` in this directory; the LaunchAgent runs
//! `target/release/rancher-ondemand`.

use std::ffi::{c_char, c_int, c_void};
use std::fs::OpenOptions;
use std::io::{Read, Write};
use std::net::Shutdown;
use std::os::fd::FromRawFd;
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{LazyLock, Mutex};
use std::thread;
use std::time::{Duration, Instant};

/// Cold start is about a minute; Kubernetes pods coming back make it longer.
const START_TIMEOUT: Duration = Duration::from_secs(300);
/// Between two launches while waiting. `open` on an app that is still starting is harmless but
/// pointless, and a Rancher that is shutting down needs a moment to exit before it can start.
const RELAUNCH_AFTER: Duration = Duration::from_secs(30);
const POLL: Duration = Duration::from_secs(2);
const PING_TIMEOUT: Duration = Duration::from_secs(3);
const APP: &str = "Rancher Desktop";
const APP_PATTERN: &str = r"Rancher Desktop\.app/Contents/MacOS/Rancher Desktop$";
/// `<sys/un.h>` values, which Rust's std does not export.
const SOL_LOCAL: c_int = 0;
const LOCAL_PEERPID: c_int = 2;
/// A bigger buffer than `io::copy`'s 8 KiB keeps image pushes and `docker save` fast.
const COPY_BUF: usize = 256 * 1024;

unsafe extern "C" {
    fn launch_activate_socket(name: *const c_char, fds: *mut *mut c_int, count: *mut usize) -> c_int;
    fn getsockopt(socket: c_int, level: c_int, name: c_int, value: *mut c_void, len: *mut u32) -> c_int;
}

static HOME: LazyLock<PathBuf> = LazyLock::new(|| PathBuf::from(std::env::var_os("HOME").expect("HOME is set")));
static UPSTREAM: LazyLock<PathBuf> = LazyLock::new(|| HOME.join(".rd/docker.sock"));

/// Whether the daemon has answered a ping since the last failed connect.
static READY: AtomicBool = AtomicBool::new(false);
/// Held while one connection starts Rancher, so the others wait for it instead of launching again.
static STARTING: Mutex<()> = Mutex::new(());

fn log(msg: &str) {
    let now = Command::new("date").arg("+%FT%T").output().map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    let path = HOME.join("Library/Logs/rancher-ondemand.log");
    if let Ok(mut f) = OpenOptions::new().create(true).append(true).open(path) {
        let _ = writeln!(f, "{} [{}] {msg}", now.unwrap_or_default(), std::process::id());
    }
}

/// True if the daemon behind the real socket answers `GET /_ping`.
fn ping() -> bool {
    let Ok(mut s) = UnixStream::connect(&*UPSTREAM) else { return false };
    let _ = s.set_read_timeout(Some(PING_TIMEOUT));
    let _ = s.set_write_timeout(Some(PING_TIMEOUT));
    // The status line is all that matters, and it comes first.
    let mut head = [0u8; 32];
    if s.write_all(b"GET /_ping HTTP/1.0\r\n\r\n").is_err() {
        return false;
    }
    let n = s.read(&mut head).unwrap_or(0);
    head[..n].starts_with(b"HTTP/1.") && head[..n].windows(5).any(|w| w == b" 200 ")
}

fn quiet(cmd: &mut Command) -> Command {
    let mut c = Command::new(cmd.get_program());
    c.args(cmd.get_args()).stdin(Stdio::null()).stdout(Stdio::null()).stderr(Stdio::null());
    c
}

fn app_running() -> bool {
    quiet(Command::new("pgrep").args(["-f", APP_PATTERN])).status().is_ok_and(|s| s.success())
}

fn launch_app() {
    // -g: stay in the background, -j: hidden. Rancher also starts without a window.
    let _ = quiet(Command::new("open").args(["-g", "-j", "-a", APP])).status();
}

/// `pid command` of whoever connected, for the log.
fn peer_description(client: &UnixStream) -> String {
    use std::os::fd::AsRawFd;
    let mut pid: c_int = 0;
    let mut len = size_of::<c_int>() as u32;
    // SAFETY: `pid` and `len` are valid for the call, and `len` is the size of `pid`.
    let rc = unsafe { getsockopt(client.as_raw_fd(), SOL_LOCAL, LOCAL_PEERPID, (&raw mut pid).cast(), &mut len) };
    if rc != 0 {
        return "unknown client".into();
    }
    let cmd = Command::new("ps").args(["-o", "command=", "-p", &pid.to_string()]).output().map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());
    format!("{pid} {}", cmd.unwrap_or_default().chars().take(200).collect::<String>())
}

/// Blocks until the daemon answers, starting Rancher if nothing is running.
fn wait_for_daemon(client: &UnixStream) -> bool {
    let _starting = STARTING.lock().unwrap_or_else(|e| e.into_inner());
    if ping() {
        // Another connection brought it up while this one waited for the lock.
        READY.store(true, Ordering::Relaxed);
        return true;
    }
    log(&format!("daemon down, starting {APP} for: {}", peer_description(client)));
    let started = Instant::now();
    let mut last_launch: Option<Instant> = None;
    while started.elapsed() < START_TIMEOUT {
        if last_launch.is_none_or(|t| t.elapsed() >= RELAUNCH_AFTER) && !app_running() {
            launch_app();
            last_launch = Some(Instant::now());
        }
        thread::sleep(POLL);
        if ping() {
            log(&format!("daemon up after {}s", started.elapsed().as_secs()));
            READY.store(true, Ordering::Relaxed);
            return true;
        }
    }
    log(&format!("gave up after {}s, daemon still down", START_TIMEOUT.as_secs()));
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
    UnixStream::connect(&*UPSTREAM).inspect_err(|e| log(&format!("cannot reach the daemon: {e}"))).ok()
}

/// Copy until `src` closes, then pass the half-close on.
fn pump(mut src: UnixStream, dst: UnixStream) {
    let mut buf = vec![0u8; COPY_BUF];
    let mut dst_w = &dst;
    loop {
        match src.read(&mut buf) {
            Ok(0) | Err(_) => break,
            Ok(n) => {
                if dst_w.write_all(&buf[..n]).is_err() {
                    break;
                }
            }
        }
    }
    let _ = dst.shutdown(Shutdown::Write);
}

fn handle(client: UnixStream) {
    let Some(up) = open_upstream(&client) else { return };
    let (Ok(client_in), Ok(up_in)) = (client.try_clone(), up.try_clone()) else { return };
    let to_daemon = thread::spawn(move || pump(client_in, up));
    pump(up_in, client.try_clone().expect("clone of an open socket"));
    // The daemon hung up. Closing the client's side too ends the other direction's read.
    let _ = client.shutdown(Shutdown::Both);
    let _ = to_daemon.join();
}

/// The listening socket launchd holds for the `Listeners` entry of the plist.
fn launchd_listener() -> Result<UnixListener, String> {
    let mut fds: *mut c_int = std::ptr::null_mut();
    let mut count: usize = 0;
    // SAFETY: both out-pointers are valid; on success `fds` is a malloc'd array of `count` fds.
    let rc = unsafe { launch_activate_socket(c"Listeners".as_ptr(), &mut fds, &mut count) };
    if rc != 0 || count == 0 {
        return Err(format!("launchd has no `Listeners` socket for this process (error {rc}); it must be started by launchd"));
    }
    // SAFETY: launchd returned `count >= 1` valid listening sockets, and this takes the first.
    Ok(unsafe { UnixListener::from_raw_fd(*fds) })
}

fn main() {
    let listener = launchd_listener().unwrap_or_else(|e| {
        eprintln!("rancher-ondemand: {e}");
        std::process::exit(1);
    });
    for conn in listener.incoming().flatten() {
        thread::spawn(move || handle(conn));
    }
}
