//! Quits Rancher Desktop once nothing has used it for a while, so its VM stops holding RAM (12 GB
//! here) for work that is not happening. Starting it again is the proxy's job: the first docker
//! client to connect after a quit brings it back.
//!
//! The monitor thread waits on a channel that every ended connection sends to, with `IDLE` as the
//! timeout. A timeout is "nothing connected for `IDLE`": it runs the checks once and, if Rancher is
//! in use, waits another `IDLE`. The checks look at the real socket, never the proxy's, so asking
//! whether Rancher is idle cannot start it.
//!
//! The crate has no dependencies, so docker's output is read through `--format` templates, not JSON.
//!
//! What counts as "in use"
//! -----------------------
//! At a check, Rancher is idle only if ALL of these hold:
//!
//!   1. No docker CLI is running on the host (`docker`, `docker-compose`, `docker-buildx`,
//!      `nerdctl`). This is what catches a build in progress: a build leaves no container behind
//!      and no event until it finishes, but the client is alive the whole time. It also covers a
//!      client on the real socket or the docker context, which the proxy never sees.
//!   2. No workload container is running.
//!   3. No workload docker event within the last `IDLE` (a container that started and exited in
//!      between, an image pulled or tagged).
//!   4. The VM's 5-minute load average is below 1.0. A backstop for work no client or container
//!      shows, such as a build driven through the API by an editor.
//!
//! A "workload" container is one that is not infrastructure Rancher keeps up on its own:
//!
//!   * `io.kubernetes.pod.namespace=kube-system`: with Kubernetes enabled, eleven k3s system pods
//!     run forever. Counting them would mean `docker ps` is never empty and Rancher never idles.
//!     Pods in any other namespace are real work and do count.
//!   * `buildx_buildkit_*`: the builder daemons `docker buildx create` leaves running for good. A
//!     build that uses one is still caught by signals 1 and 4.
//!
//! `kubectl` is deliberately not in signal 1: here it mostly talks to remote clusters. An open
//! connection does not count either, since editors keep an events stream open all day.
//!
//! Time is measured on the monotonic clock, which stops while the Mac sleeps. Wall-clock time
//! would count a closed lid as idleness, and the first check after waking would quit Rancher just
//! as someone opens a terminal to build.
//!
//! Anything unexpected (daemon not answering, VM unreachable) counts as in use: a Rancher that is
//! still starting must not be shot, and a failure here must never cost anyone a running build.
//! The only action is `rdctl shutdown`, which stops the app and the VM cleanly.

use std::collections::BTreeSet;
use std::ffi::OsStr;
use std::io::Read;
use std::process::{Command, Stdio};
use std::sync::OnceLock;
use std::sync::mpsc::{self, RecvTimeoutError, Sender};
use std::thread;
use std::time::Duration;

use crate::{RD, UPSTREAM, app_running, log};

/// How long without a connection before a check, and between two checks. `RANCHER_IDLE_SECS`
/// overrides it; set it with `launchctl setenv` to see a quit without waiting.
fn idle() -> Duration {
    let secs = std::env::var("RANCHER_IDLE_SECS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(30 * 60);
    Duration::from_secs(secs)
}

/// Covers the time a check itself takes, so two windows leave no gap.
const EVENT_WINDOW_MARGIN: Duration = Duration::from_secs(60);
const CLIENTS: [&str; 4] = ["docker", "docker-compose", "docker-buildx", "nerdctl"];
const INFRA_NAMESPACE: &str = "kube-system";
const INFRA_NAME_PREFIX: &str = "buildx_buildkit_";
const LOAD5_BUSY: f64 = 1.0;
const QUICK: Duration = Duration::from_secs(10);
const DOCKER_CALL: Duration = Duration::from_secs(30);
/// `rdctl shutdown` waits for the VM to stop.
const SHUTDOWN: Duration = Duration::from_secs(300);

static ACTIVITY: OnceLock<Sender<()>> = OnceLock::new();

/// Called when a connection ends, so a long build counts from its end.
pub fn touch() {
    if let Some(tx) = ACTIVITY.get() {
        let _ = tx.send(());
    }
}

/// Runs until the process exits.
pub fn monitor() {
    let (tx, rx) = mpsc::channel();
    let _ = ACTIVITY.set(tx);
    let idle = idle();
    loop {
        match rx.recv_timeout(idle) {
            Ok(()) => {} // a connection ended, which restarts the wait
            Err(RecvTimeoutError::Timeout) => match busy_reasons(idle) {
                None => {}
                Some(reasons) if reasons.is_empty() => quit(idle),
                Some(reasons) => log(&format!("in use, left running: {}", reasons.join("; "))),
            },
            Err(RecvTimeoutError::Disconnected) => return,
        }
    }
}

fn quit(idle: Duration) {
    log(&format!(
        "idle for {} minutes, running rdctl shutdown",
        idle.as_secs() / 60
    ));
    log(if rdctl(&["shutdown"], SHUTDOWN).is_some() {
        "Rancher Desktop shut down"
    } else {
        "rdctl shutdown failed"
    });
}

/// `--check`: the monitor's checks, run once, with every reason printed. Quits nothing.
pub fn report() {
    match busy_reasons(idle()) {
        None => println!("Rancher Desktop is not running."),
        Some(reasons) if reasons.is_empty() => println!("idle: nothing uses Rancher"),
        Some(reasons) => {
            println!("in use:");
            for r in reasons {
                println!("  {r}");
            }
        }
    }
}

/// Stdout of the command, or `None` if it failed, timed out or is missing.
fn run(program: impl AsRef<OsStr>, args: &[&str], timeout: Duration) -> Option<String> {
    let mut child = Command::new(program)
        .args(args)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .ok()?;
    let mut stdout = child.stdout.take()?;
    let (tx, rx) = mpsc::channel();
    // Read on a thread so a full pipe cannot stall the child while this waits on the timeout.
    thread::spawn(move || {
        let mut out = String::new();
        let _ = tx.send(stdout.read_to_string(&mut out).map(|_| out));
    });
    match rx.recv_timeout(timeout) {
        Ok(Ok(out)) => child.wait().ok()?.success().then_some(out),
        _ => {
            let _ = child.kill();
            let _ = child.wait();
            None // the reader ends when the pipe closes
        }
    }
}

/// A docker command against the real socket.
fn docker(args: &[&str]) -> Option<String> {
    let host = format!("unix://{}", UPSTREAM.display());
    let mut full = vec!["-H", &host];
    full.extend_from_slice(args);
    run(RD.join("bin/docker"), &full, DOCKER_CALL)
}

fn rdctl(args: &[&str], timeout: Duration) -> Option<String> {
    run(RD.join("bin/rdctl"), args, timeout)
}

fn is_infra(namespace: &str, name: &str) -> bool {
    namespace == INFRA_NAMESPACE || name.starts_with(INFRA_NAME_PREFIX)
}

/// `pid name` for every docker CLI on the host.
fn docker_clients() -> Vec<String> {
    let out = run("ps", &["-axo", "pid=,comm="], QUICK).unwrap_or_default();
    out.lines()
        .filter_map(|line| {
            let (pid, comm) = line.trim().split_once(' ')?;
            let name = comm.trim().rsplit('/').next().unwrap_or(comm);
            CLIENTS.contains(&name).then(|| format!("{pid} {name}"))
        })
        .collect()
}

/// Names of running workload containers, or `None` if the daemon did not answer.
fn workload_containers() -> Option<Vec<String>> {
    let out = docker(&[
        "ps",
        "--format",
        "{{.Names}}\t{{.Label \"io.kubernetes.pod.namespace\"}}",
    ])?;
    Some(
        out.lines()
            .filter_map(|line| {
                let (name, ns) = line.split_once('\t')?;
                (!is_infra(ns, name)).then(|| name.to_string())
            })
            .collect(),
    )
}

/// `type action` of every non-infrastructure docker event in the last `window`, or `None` if the
/// daemon did not answer.
fn workload_events(window: Duration) -> Option<BTreeSet<String>> {
    let since = format!("{}s", window.as_secs());
    // The action goes last: `exec_start: ...` carries the command line.
    let out = docker(&[
        "events",
        "--since",
        &since,
        "--until",
        "0s",
        "--format",
        "{{index .Actor.Attributes \"name\"}}\t{{index .Actor.Attributes \"io.kubernetes.pod.namespace\"}}\t{{.Type}}\t{{.Action}}",
    ])?;
    Some(
        out.lines()
            .filter_map(|line| {
                // A line that does not parse is a continuation of an action; count it as an event.
                let fields: Vec<&str> = line.splitn(4, '\t').collect();
                let [name, ns, kind, action] = fields[..] else {
                    return Some("unparsed event".to_string());
                };
                let action = action.split_once(':').map_or(action, |(a, _)| a);
                (!is_infra(ns, name)).then(|| format!("{kind} {action}"))
            })
            .collect(),
    )
}

/// The VM's 5-minute load average.
fn vm_load5() -> Option<f64> {
    let out = rdctl(&["shell", "cat", "/proc/loadavg"], DOCKER_CALL)?;
    out.split_whitespace().nth(1)?.parse().ok()
}

/// Why Rancher is in use right now, empty when it is idle, or `None` if it is not running.
fn busy_reasons(idle: Duration) -> Option<Vec<String>> {
    if !app_running() {
        return None;
    }
    let mut reasons: Vec<String> = docker_clients()
        .into_iter()
        .map(|c| format!("docker client running: {c}"))
        .collect();

    let Some(containers) = workload_containers() else {
        // Nothing more can be learned, and a daemon that is not answering is probably starting.
        reasons.push("docker daemon not answering".into());
        return Some(reasons);
    };
    if !containers.is_empty() {
        reasons.push(format!(
            "workload containers running: {}",
            containers.join(", ")
        ));
    }

    match workload_events(idle + EVENT_WINDOW_MARGIN) {
        None => reasons.push("docker events unreadable".into()),
        Some(events) if !events.is_empty() => reasons.push(format!(
            "docker events in the last {} minutes: {}",
            idle.as_secs() / 60,
            events.into_iter().collect::<Vec<_>>().join(", ")
        )),
        Some(_) => {}
    }

    if reasons.is_empty() {
        // The VM probe is an ssh into the guest, so it only runs when nothing else answered.
        match vm_load5() {
            None => reasons.push("VM load unreadable".into()),
            Some(load) if load >= LOAD5_BUSY => {
                reasons.push(format!("VM 5-minute load {load:.2} >= {LOAD5_BUSY}"));
            }
            Some(_) => {}
        }
    }
    Some(reasons)
}
