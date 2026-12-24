use std::fs;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::thread;
use std::time::{Duration, Instant};
use std::time::{SystemTime, UNIX_EPOCH};

struct Fixture {
    name: String,
    script: PathBuf,
    stdout: String,
    stderr: String,
    status: Option<i32>,
}

#[test]
fn run_all_fixtures() {
    for fixture in load_fixtures().expect("fixtures") {
        let output = Command::new(env!("CARGO_BIN_EXE_ush"))
            .arg("--norc")
            .arg(&fixture.script)
            .output()
            .expect("failed to run ush");

        if let Some(status) = fixture.status {
            assert_eq!(
                output.status.code(),
                Some(status),
                "exit status for {}",
                fixture.name
            );
        }

        let actual_stdout = String::from_utf8(output.stdout).expect("stdout not UTF-8");
        let actual_stderr = String::from_utf8(output.stderr).expect("stderr not UTF-8");

        assert_eq!(
            actual_stdout, fixture.stdout,
            "stdout mismatch for fixture '{}'",
            fixture.name
        );
        assert_eq!(
            actual_stderr, fixture.stderr,
            "stderr mismatch for fixture '{}'",
            fixture.name
        );
    }
}

fn load_fixtures() -> std::io::Result<Vec<Fixture>> {
    let mut fixtures = Vec::new();
    let dir = Path::new("tests/fixtures");

    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let path = entry.path();

        if path.extension().and_then(|ext| ext.to_str()) != Some("ush") {
            continue;
        }

        let name = path
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("unknown")
            .to_string();

        let stdout = read_optional(&path.with_extension("stdout"));
        let stderr = read_optional(&path.with_extension("stderr"));

        fixtures.push(Fixture {
            name,
            script: path.clone(),
            stdout,
            stderr,
            status: fs::read_to_string(path.with_extension("status"))
                .ok()
                .map(|s| s.trim().parse().expect("fixture status")),
        });
    }

    fixtures.sort_by(|a, b| a.name.cmp(&b.name));
    Ok(fixtures)
}

fn read_optional(path: &Path) -> String {
    match fs::read_to_string(path) {
        Ok(s) => s,
        Err(_) => String::new(),
    }
}

#[test]
fn sigint_resets_when_parent_ignores() {
    let script = Path::new("tests/fixtures/sigint_reset.ush");
    let stdout = read_optional(&script.with_extension("stdout"));
    let stderr = read_optional(&script.with_extension("stderr"));
    let command = format!(
        "trap '' INT; exec {} --norc {}",
        env!("CARGO_BIN_EXE_ush"),
        script.display()
    );

    let output = Command::new("sh")
        .arg("-c")
        .arg(command)
        .output()
        .expect("failed to run ush with ignored SIGINT");

    let actual_stdout = String::from_utf8(output.stdout).expect("stdout not UTF-8");
    let actual_stderr = String::from_utf8(output.stderr).expect("stderr not UTF-8");

    assert_eq!(
        actual_stdout, stdout,
        "stdout mismatch for sigint_reset fixture"
    );
    assert_eq!(
        actual_stderr, stderr,
        "stderr mismatch for sigint_reset fixture"
    );
}

#[test]
fn foreach_break_closes_large_upstream() {
    let mut child = Command::new(env!("CARGO_BIN_EXE_ush"))
        .arg("--norc")
        .arg("-c")
        .arg("seq 100000 | foreach line { break }\necho done")
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to run foreach break test");

    let deadline = Instant::now() + Duration::from_secs(5);
    let status = loop {
        if let Some(status) = child.try_wait().expect("failed to poll ush") {
            break status;
        }
        if Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("foreach break left the upstream process blocked");
        }
        thread::sleep(Duration::from_millis(10));
    };

    let mut stdout = String::new();
    child
        .stdout
        .take()
        .unwrap()
        .read_to_string(&mut stdout)
        .expect("stdout not readable");
    let mut stderr = String::new();
    child
        .stderr
        .take()
        .unwrap()
        .read_to_string(&mut stderr)
        .expect("stderr not readable");

    assert!(status.success(), "ush failed: {stderr}");
    assert_eq!(stdout, "done\n");
    assert_eq!(stderr, "");
}

#[test]
fn capture_uses_replacement_binary_after_running_executable_is_deleted() {
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let dir = std::env::temp_dir().join(format!("ush-replaced-binary-{nanos}"));
    fs::create_dir(&dir).unwrap();
    let old_exe = dir.join("ush-old");
    fs::copy(env!("CARGO_BIN_EXE_ush"), &old_exe).unwrap();

    let replacement_dir = Path::new(env!("CARGO_BIN_EXE_ush")).parent().unwrap();
    let path = format!(
        "{}:{}",
        replacement_dir.display(),
        std::env::var("PATH").unwrap_or_default()
    );
    let child = Command::new(&old_exe)
        .arg("--norc")
        .arg("-c")
        .arg("sleep 0.2\necho [printf capture-ok]")
        .env("PATH", path)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to start copied ush");

    fs::remove_file(&old_exe).unwrap();
    let output = child
        .wait_with_output()
        .expect("failed to wait for copied ush");
    fs::remove_dir(&dir).unwrap();

    assert!(
        output.status.success(),
        "ush failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(String::from_utf8(output.stdout).unwrap(), "capture-ok\n");
    assert_eq!(String::from_utf8(output.stderr).unwrap(), "");
}

fn tmux(socket: &str, args: &[&str]) -> Option<String> {
    let output = Command::new("tmux")
        .arg("-L")
        .arg(socket)
        .arg("-f")
        .arg("/dev/null")
        .args(args)
        .output()
        .ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).into_owned())
}

fn ctl(pid: &str, verb: &str, text: &str) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_ush"))
        .args(["--ctl", pid, verb, text])
        .output()
        .expect("failed to run ush --ctl")
}

/// `ctl`, retrying while the shell is still finishing its previous command.
fn ctl_when_idle(pid: &str, verb: &str, text: &str) -> std::process::Output {
    let deadline = Instant::now() + Duration::from_secs(5);
    loop {
        let out = ctl(pid, verb, text);
        if out.status.success()
            || !String::from_utf8_lossy(&out.stderr).contains("busy")
            || Instant::now() > deadline
        {
            return out;
        }
        thread::sleep(Duration::from_millis(20));
    }
}

fn wait_for_pane(socket: &str, want: &str) -> String {
    let deadline = Instant::now() + Duration::from_secs(5);
    loop {
        let screen = tmux(socket, &["capture-pane", "-p"]).unwrap_or_default();
        if screen.contains(want) || Instant::now() > deadline {
            return screen;
        }
        thread::sleep(Duration::from_millis(50));
    }
}

/// Pasted text arrives in one read, so all but its first character sits in the
/// line editor's own buffer, where `select` on the terminal can't see it. The
/// whole paste must still show at once, not on the next key press.
#[test]
fn paste_shows_without_another_key() {
    if Command::new("tmux").arg("-V").output().is_err() {
        eprintln!("tmux not found; skipping");
        return;
    }
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let socket = format!("ush-paste-test-{nanos}");
    let hist = std::env::temp_dir().join(format!("ush-paste-test-hist-{nanos}"));
    let shell = format!(
        "env USH_HISTFILE={} {} --norc",
        hist.display(),
        env!("CARGO_BIN_EXE_ush"),
    );
    tmux(
        &socket,
        &["new-session", "-d", "-x", "100", "-y", "20", &shell],
    )
    .expect("tmux new-session");
    let socket_path = tmux(&socket, &["display-message", "-p", "#{socket_path}"]);
    let result = std::panic::catch_unwind(|| {
        wait_for_pane(&socket, "unshell>");
        // Plain, then bracketed (-p).
        tmux(&socket, &["set-buffer", "foo bar baz"]).unwrap();
        tmux(&socket, &["paste-buffer"]).unwrap();
        let screen = wait_for_pane(&socket, "unshell> foo bar baz");
        assert!(screen.contains("unshell> foo bar baz"), "{screen}");
        tmux(&socket, &["set-buffer", " and more"]).unwrap();
        tmux(&socket, &["paste-buffer", "-p"]).unwrap();
        let screen = wait_for_pane(&socket, "foo bar baz and more");
        assert!(screen.contains("foo bar baz and more"), "{screen}");
    });
    let _ = tmux(&socket, &["kill-server"]);
    if let Some(path) = socket_path {
        let _ = fs::remove_file(path.trim());
    }
    let _ = fs::remove_file(&hist);
    if let Err(err) = result {
        std::panic::resume_unwind(err);
    }
}

/// Drives a real interactive ush in a private tmux server (tmux only provides
/// the terminal): the control socket (`ush --ctl`) and the
/// `unshell_after_command_input` hook it goes through. Skipped without tmux.
#[test]
fn ctl_socket_and_after_command_hook() {
    if Command::new("tmux").arg("-V").output().is_err() {
        eprintln!("tmux not found; skipping");
        return;
    }
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let socket = format!("ush-ctl-test-{nanos}");
    let hist = std::env::temp_dir().join(format!("ush-ctl-test-hist-{nanos}"));
    // The hook exports the accepted line before it runs.
    let rc = std::env::temp_dir().join(format!("ush-ctl-test-rc-{nanos}"));
    fs::write(
        &rc,
        "def unshell_after_command_input\n\texport HOOK_LINE=$1\n",
    )
    .unwrap();
    let shell = format!(
        "env USH_HISTFILE={} {} --rc {}",
        hist.display(),
        env!("CARGO_BIN_EXE_ush"),
        rc.display()
    );
    tmux(
        &socket,
        &["new-session", "-d", "-x", "100", "-y", "20", &shell],
    )
    .expect("tmux new-session");

    let socket_path = tmux(&socket, &["display-message", "-p", "#{socket_path}"]);
    let result = std::panic::catch_unwind(|| {
        wait_for_pane(&socket, "unshell>");
        let pid = tmux(&socket, &["display-message", "-p", "#{pane_pid}"]).unwrap();
        let pid = pid.trim();

        let out = ctl(pid, "set-line", "echo edited-line");
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        let screen = wait_for_pane(&socket, "unshell> echo edited-line");
        assert!(screen.contains("unshell> echo edited-line"), "{screen}");

        // run replaces the half-typed line and submits it; the hook runs
        // first, in the shell itself, so its export reaches the command.
        let out = ctl(pid, "run", "sh -c 'echo hook=$HOOK_LINE'");
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        let screen = wait_for_pane(&socket, "hook=sh -c");
        assert!(
            screen.contains("\nhook=sh -c 'echo hook=$HOOK_LINE'"),
            "{screen}"
        );
        assert!(!screen.contains("edited-line\n"), "{screen}");

        // While a command runs, requests are refused rather than queued.
        let out = ctl_when_idle(pid, "run", "sleep 1");
        assert!(out.status.success());
        wait_for_pane(&socket, "sleep 1");
        thread::sleep(Duration::from_millis(200));
        let out = ctl(pid, "set-line", "too-early");
        assert!(!out.status.success());
        assert!(String::from_utf8_lossy(&out.stderr).contains("busy"));

        let out = ctl("999999999", "set-line", "x");
        assert!(!out.status.success());

        // Exiting removes the socket.
        thread::sleep(Duration::from_millis(1200));
        let sock = Path::new(&std::env::var("XDG_RUNTIME_DIR").unwrap_or_default())
            .join("ush")
            .join(format!("{pid}.sock"));
        assert!(sock.exists(), "{}", sock.display());
        assert!(ctl_when_idle(pid, "run", "exit").status.success());
        let deadline = Instant::now() + Duration::from_secs(5);
        while sock.exists() && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(50));
        }
        assert!(!sock.exists());
    });
    let _ = tmux(&socket, &["kill-server"]);
    if let Some(path) = socket_path {
        let _ = fs::remove_file(path.trim());
    }
    let _ = fs::remove_file(&hist);
    let _ = fs::remove_file(&rc);
    if let Err(err) = result {
        std::panic::resume_unwind(err);
    }
}
