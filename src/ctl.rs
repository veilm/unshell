//! Control socket for a running interactive shell.
//!
//! Each interactive ush listens on `$XDG_RUNTIME_DIR/ush/PID.sock` (falling
//! back to `/run/user/UID/ush`). Another process can then replace the line
//! being edited, or replace and submit it, without faking key presses:
//!
//!     ush --ctl PID set-line TEXT
//!     ush --ctl PID run TEXT
//!
//! Wire format: the client sends `VERB\n` followed by TEXT and closes its write
//! side; the shell answers `ok\n` or `error: MESSAGE\n`. Requests are refused
//! (not queued) while the shell is not at its prompt, so text never lands in a
//! running program or on a later prompt.

use std::io::{Read, Write};
use std::os::unix::net::UnixStream;
use std::path::PathBuf;
use std::time::Duration;

const IO_TIMEOUT: Duration = Duration::from_secs(2);
const MAX_REQUEST: u64 = 1 << 20;

pub const CTL_USAGE: &str = "usage: ush --ctl PID set-line TEXT\n       ush --ctl PID run TEXT\n\n\
set-line replaces the line being edited at the prompt of interactive ush PID;\n\
run does the same and submits it. Fails if that shell is not at its prompt.";

fn uid() -> u32 {
    unsafe { libc::getuid() }
}

pub fn socket_dir() -> Option<PathBuf> {
    let base = match std::env::var_os("XDG_RUNTIME_DIR").filter(|v| !v.is_empty()) {
        Some(dir) => PathBuf::from(dir),
        None => {
            let dir = PathBuf::from(format!("/run/user/{}", uid()));
            if !dir.is_dir() {
                return None;
            }
            dir
        }
    };
    Some(base.join("ush"))
}

pub fn socket_path(pid: u32) -> Option<PathBuf> {
    socket_dir().map(|dir| dir.join(format!("{pid}.sock")))
}

/// `ush --ctl ...`; returns the exit status.
pub fn run_ctl_client(args: &[String]) -> i32 {
    if args.iter().any(|a| a == "-h" || a == "--help") {
        println!("{CTL_USAGE}");
        return 0;
    }
    if let Some(bad) = args.iter().take(2).find(|a| a.starts_with('-')) {
        eprintln!("unshell: --ctl: unknown option '{bad}'\n{CTL_USAGE}");
        return 2;
    }
    let (pid, verb, text) = match args {
        [pid, verb, text] => (pid, verb.as_str(), text),
        _ => {
            eprintln!("{CTL_USAGE}");
            return 2;
        }
    };
    if !matches!(verb, "set-line" | "run") {
        eprintln!("unshell: --ctl: unknown command '{verb}'\n{CTL_USAGE}");
        return 2;
    }
    let Ok(pid) = pid.parse::<u32>() else {
        eprintln!("unshell: --ctl: invalid pid '{pid}'");
        return 2;
    };
    match send_request(pid, verb, text) {
        Ok(()) => 0,
        Err(err) => {
            eprintln!("unshell: --ctl {pid}: {err}");
            1
        }
    }
}

fn send_request(pid: u32, verb: &str, text: &str) -> Result<(), String> {
    let path = socket_path(pid).ok_or("no XDG_RUNTIME_DIR")?;
    let mut stream = UnixStream::connect(&path)
        .map_err(|err| format!("no interactive ush at {}: {err}", path.display()))?;
    let _ = stream.set_read_timeout(Some(IO_TIMEOUT));
    let _ = stream.set_write_timeout(Some(IO_TIMEOUT));
    stream
        .write_all(format!("{verb}\n{text}").as_bytes())
        .and_then(|_| stream.shutdown(std::net::Shutdown::Write))
        .map_err(|err| format!("send failed: {err}"))?;
    let mut reply = String::new();
    stream
        .take(4096)
        .read_to_string(&mut reply)
        .map_err(|err| format!("no reply: {err}"))?;
    let reply = reply.trim_end();
    if reply == "ok" {
        Ok(())
    } else if let Some(msg) = reply.strip_prefix("error: ") {
        Err(msg.to_string())
    } else {
        Err(format!("unexpected reply '{reply}'"))
    }
}

/// A parsed request.
#[derive(Debug, PartialEq)]
pub struct Request {
    pub text: String,
    pub accept: bool,
}

pub fn parse_request(raw: &[u8]) -> Result<Request, String> {
    let raw = std::str::from_utf8(raw).map_err(|_| "request is not UTF-8".to_string())?;
    let (verb, text) = raw.split_once('\n').unwrap_or((raw, ""));
    let accept = match verb {
        "set-line" => false,
        "run" => true,
        _ => return Err(format!("unknown command '{verb}'")),
    };
    Ok(Request {
        text: text.to_string(),
        accept,
    })
}

#[cfg(feature = "repl")]
pub use server::CtlServer;

#[cfg(feature = "repl")]
mod server {
    use super::*;
    use rustyline::PosixExternalPrinter;
    use std::fs;
    use std::os::unix::fs::{DirBuilderExt, MetadataExt};
    use std::os::unix::io::AsRawFd;
    use std::os::unix::net::UnixListener;
    use std::path::Path;
    use std::sync::{Arc, Mutex};

    /// Where requests go: the printer of the REPL's current editor.
    pub type Sink = Arc<Mutex<Option<PosixExternalPrinter>>>;

    pub struct CtlServer {
        path: PathBuf,
        pub sink: Sink,
    }

    impl CtlServer {
        /// Bind the socket and serve it on a background thread.
        pub fn start() -> Result<Self, String> {
            let dir = socket_dir().ok_or("no XDG_RUNTIME_DIR")?;
            prepare_dir(&dir)?;
            remove_stale_sockets(&dir);
            let path = dir.join(format!("{}.sock", std::process::id()));
            // Our own pid: any file here is from a previous image of this
            // process (refresh-repl exec) or a dead process that had our pid.
            let _ = fs::remove_file(&path);
            let listener = UnixListener::bind(&path)
                .map_err(|err| format!("bind {}: {err}", path.display()))?;
            let sink: Sink = Arc::new(Mutex::new(None));
            let thread_sink = sink.clone();
            std::thread::Builder::new()
                .name("ush-ctl".into())
                .spawn(move || serve(listener, thread_sink))
                .map_err(|err| format!("spawn: {err}"))?;
            Ok(Self { path, sink })
        }
    }

    impl Drop for CtlServer {
        fn drop(&mut self) {
            let _ = fs::remove_file(&self.path);
        }
    }

    fn prepare_dir(dir: &Path) -> Result<(), String> {
        match fs::DirBuilder::new().mode(0o700).create(dir) {
            Ok(()) => {}
            Err(err) if err.kind() == std::io::ErrorKind::AlreadyExists => {}
            Err(err) => return Err(format!("mkdir {}: {err}", dir.display())),
        }
        let meta = fs::symlink_metadata(dir).map_err(|err| err.to_string())?;
        if !meta.is_dir() || meta.uid() != uid() || meta.mode() & 0o077 != 0 {
            return Err(format!("{} is not a private directory", dir.display()));
        }
        Ok(())
    }

    /// Remove sockets whose shell is gone (e.g. killed by SIGHUP).
    fn remove_stale_sockets(dir: &Path) {
        let Ok(entries) = fs::read_dir(dir) else {
            return;
        };
        for entry in entries.flatten() {
            let name = entry.file_name();
            let Some(pid) = name
                .to_str()
                .and_then(|n| n.strip_suffix(".sock"))
                .and_then(|n| n.parse::<u32>().ok())
            else {
                continue;
            };
            if !Path::new(&format!("/proc/{pid}")).exists() {
                let _ = fs::remove_file(entry.path());
            }
        }
    }

    fn peer_uid(stream: &UnixStream) -> Option<u32> {
        let mut cred: libc::ucred = unsafe { std::mem::zeroed() };
        let mut len = std::mem::size_of::<libc::ucred>() as libc::socklen_t;
        let rc = unsafe {
            libc::getsockopt(
                stream.as_raw_fd(),
                libc::SOL_SOCKET,
                libc::SO_PEERCRED,
                &mut cred as *mut _ as *mut libc::c_void,
                &mut len,
            )
        };
        (rc == 0).then_some(cred.uid)
    }

    fn serve(listener: UnixListener, sink: Sink) {
        for stream in listener.incoming() {
            let Ok(mut stream) = stream else {
                continue;
            };
            let reply = match handle(&mut stream, &sink) {
                Ok(()) => "ok\n".to_string(),
                Err(err) => format!("error: {err}\n"),
            };
            let _ = stream.write_all(reply.as_bytes());
        }
    }

    fn handle(stream: &mut UnixStream, sink: &Sink) -> Result<(), String> {
        if peer_uid(stream) != Some(uid()) {
            return Err("permission denied".into());
        }
        let _ = stream.set_read_timeout(Some(IO_TIMEOUT));
        let _ = stream.set_write_timeout(Some(IO_TIMEOUT));
        let mut raw = Vec::new();
        (&mut *stream)
            .take(MAX_REQUEST)
            .read_to_end(&mut raw)
            .map_err(|err| format!("read: {err}"))?;
        let request = parse_request(&raw)?;
        let mut guard = sink.lock().map_err(|_| "internal error".to_string())?;
        let printer = guard.as_mut().ok_or("shell has no line editor")?;
        if !printer.is_reading() {
            return Err("shell is busy (not at its prompt)".into());
        }
        printer
            .set_line(request.text, request.accept)
            .map_err(|err| format!("{err}"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_request_verbs() {
        assert_eq!(
            parse_request(b"set-line\necho a b\nc"),
            Ok(Request {
                text: "echo a b\nc".into(),
                accept: false
            })
        );
        assert_eq!(
            parse_request(b"run\nls"),
            Ok(Request {
                text: "ls".into(),
                accept: true
            })
        );
        assert!(parse_request(b"bogus\nx").is_err());
    }
}
