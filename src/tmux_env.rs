//! Refresh desktop session variables from tmux in long-lived interactive shells.
//!
//! Why: a ush started inside tmux keeps the WAYLAND_DISPLAY /
//! HYPRLAND_INSTANCE_SIGNATURE / ... it was born with. After a Hyprland restart,
//! or when the pane was created from a session whose environment was broken,
//! those copies go stale and wl-copy and friends fail ("Failed to connect to a
//! Wayland server") until a new terminal is opened. tmux's own environment is
//! kept correct, so before each command the REPL pulls these variables from
//! tmux and updates only the ones that changed.
//!
//! The query runs when a line is accepted, at most once per second, with a
//! single tmux call (~3ms); if tmux does not answer within 200ms the command
//! runs without it and the late answer is applied before a later command.

use std::collections::HashMap;
use std::env;
use std::process::{Command, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::{Duration, Instant};

use crate::state::ShellState;

/// Variables mirrored from tmux. Nothing else is touched.
pub const DESKTOP_VARS: &[&str] = &[
    "DISPLAY",
    "WAYLAND_DISPLAY",
    "HYPRLAND_INSTANCE_SIGNATURE",
    "XDG_RUNTIME_DIR",
    "DBUS_SESSION_BUS_ADDRESS",
    "XDG_SESSION_ID",
    "XDG_SESSION_TYPE",
    "XDG_CURRENT_DESKTOP",
];

const SESSION_MARKER: &str = "ush:session-environment";

/// How long an accepted line waits for tmux before running without it.
const APPLY_WAIT: Duration = Duration::from_millis(200);
/// Minimum time between tmux queries.
const MIN_INTERVAL: Duration = Duration::from_secs(1);

#[derive(Default)]
pub struct TmuxEnvRefresher {
    pending: Option<Receiver<Option<HashMap<String, String>>>>,
    last_start: Option<Instant>,
}

impl TmuxEnvRefresher {
    /// Refresh before running an accepted line. Returns the names that changed.
    pub fn refresh(&mut self, state: &mut ShellState) -> Vec<String> {
        if self.pending.is_none() && self.last_start.is_none_or(|t| t.elapsed() >= MIN_INTERVAL) {
            self.start();
        }
        self.apply(state)
    }

    /// Start a background query if inside tmux and none is in flight.
    fn start(&mut self) {
        if self.pending.is_some() || env::var_os("TMUX").is_none_or(|v| v.is_empty()) {
            return;
        }
        self.last_start = Some(Instant::now());
        let target = env::var("TMUX_PANE").ok().filter(|v| !v.is_empty());
        let (tx, rx) = mpsc::channel();
        let spawned = std::thread::Builder::new()
            .name("ush-tmux-env".into())
            .spawn(move || {
                let _ = tx.send(query_tmux(target.as_deref()));
            });
        if spawned.is_ok() {
            self.pending = Some(rx);
        }
    }

    /// Apply the finished query, if any. Returns the names that changed.
    fn apply(&mut self, state: &mut ShellState) -> Vec<String> {
        let Some(rx) = self.pending.as_ref() else {
            return Vec::new();
        };
        let result = match rx.recv_timeout(APPLY_WAIT) {
            Ok(result) => result,
            // tmux is slow; keep waiting on it and try again next line
            Err(RecvTimeoutError::Timeout) => return Vec::new(),
            Err(RecvTimeoutError::Disconnected) => None,
        };
        self.pending = None;
        match result {
            Some(values) => apply_values(state, &values),
            None => Vec::new(),
        }
    }
}

fn query_tmux(target: Option<&str>) -> Option<HashMap<String, String>> {
    // One tmux invocation: global environment, a marker line, then the
    // session environment of the session holding this pane.
    let mut cmd = Command::new("tmux");
    cmd.args(["show-environment", "-g", ";", "display-message", "-p"])
        .arg(SESSION_MARKER)
        .args([";", "show-environment"]);
    if let Some(target) = target {
        cmd.args(["-t", target]);
    }
    let output = cmd
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .output()
        .ok()?;
    if !output.status.success() {
        return None;
    }
    Some(parse_tmux_environment(&String::from_utf8_lossy(
        &output.stdout,
    )))
}

/// Merge `show-environment -g` and session output (session wins, `-NAME`
/// removes) and keep only non-empty desktop variables.
pub fn parse_tmux_environment(output: &str) -> HashMap<String, String> {
    let mut merged: HashMap<String, Option<String>> = HashMap::new();
    for line in output.lines() {
        if line == SESSION_MARKER {
            continue;
        }
        if let Some(name) = line.strip_prefix('-') {
            merged.insert(name.to_string(), None);
        } else if let Some((name, value)) = line.split_once('=') {
            merged.insert(name.to_string(), Some(value.to_string()));
        }
    }
    DESKTOP_VARS
        .iter()
        .filter_map(|name| {
            let value = merged.get(*name)?.as_ref()?;
            (!value.is_empty()).then(|| (name.to_string(), value.clone()))
        })
        .collect()
}

/// Update changed variables. Variables tmux lacks or has empty are left
/// alone: a missing value in tmux should not break a shell that still works.
fn apply_values(state: &mut ShellState, values: &HashMap<String, String>) -> Vec<String> {
    let mut changed = Vec::new();
    for name in DESKTOP_VARS {
        let Some(value) = values.get(*name) else {
            continue;
        };
        if env::var(name).ok().as_ref() == Some(value) {
            continue;
        }
        // Single-threaded here: the query thread has already sent its result
        // and the ctl listener never reads the environment.
        unsafe {
            env::set_var(name, value);
        }
        if state.vars.contains_key(*name) {
            state.set_var(name, value.clone());
        }
        changed.push(name.to_string());
    }
    changed
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn session_overrides_global_and_removals_drop() {
        let out = "DISPLAY=:0\nWAYLAND_DISPLAY=wayland-1\nXDG_SESSION_ID=2\nHOME=/h\n\
                   ush:session-environment\nWAYLAND_DISPLAY=wayland-3\n-XDG_SESSION_ID\n\
                   XDG_SESSION_TYPE=\n";
        let values = parse_tmux_environment(out);
        assert_eq!(values.get("DISPLAY").map(String::as_str), Some(":0"));
        assert_eq!(
            values.get("WAYLAND_DISPLAY").map(String::as_str),
            Some("wayland-3")
        );
        assert!(!values.contains_key("XDG_SESSION_ID"));
        assert!(!values.contains_key("XDG_SESSION_TYPE"));
        assert!(!values.contains_key("HOME"));
    }
}
