use std::collections::HashMap;
use std::env;
use std::fs::{File, OpenOptions};
use std::io::IsTerminal;
use std::io::{self, BufRead, BufReader, Read, Write};
use std::os::unix::io::{AsRawFd, FromRawFd};
use std::os::unix::process::{CommandExt, ExitStatusExt};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitStatus, Stdio};

mod ctl;
mod expand;
mod parser;
#[cfg(feature = "repl")]
mod repl;
mod state;
mod term;
mod tmux_env;
mod workers;

use crate::expand::{
    ExpandedToken, expand_tokens, expand_tokens_with_meta, is_var_char, is_var_start,
};
use crate::parser::{
    BraceParse, LogicOp, append_pipeline_tail, collect_brace_block, parse_args, parse_brace_block,
    parse_foreach_line, split_indent, split_on_pipes, unindent_block_lines,
};
use crate::state::{
    CompletionRule, FunctionBody, FunctionDef, ShellState, debug_log_line_to, format_command,
    format_function_body, lookup_var, read_locals_file, read_shell_state_file, write_locals_file,
    write_shell_state_file,
};
#[cfg(not(feature = "repl"))]
use crate::term::print_prompt_spacer;
#[cfg(feature = "repl")]
use crate::workers::trim_trailing_newline;
use crate::workers::{
    run_block_worker, run_capture_worker, run_foreach_worker, run_function_worker, write_block_file,
};

pub(crate) const DEFAULT_PROMPT: &str = "unshell> ";
const FUNCTION_MAX_DEPTH: usize = 64;
const REFRESH_NOTICE_ENV: &str = "USH_REFRESH_NOTICE";

fn debug_log_run(path: Option<&str>, command: &str) {
    debug_log_line_to(path, &format!("run: {command}"));
}

fn debug_log_exit(path: Option<&str>, command: &str, status: i32) {
    debug_log_line_to(path, &format!("exit: {command} -> {status}"));
}

fn debug_log_alias(path: Option<&str>, name: &str, value: &str, global: bool) {
    if global {
        debug_log_line_to(path, &format!("alias(global): {name} -> {value}"));
    } else {
        debug_log_line_to(path, &format!("alias: {name} -> {value}"));
    }
}

fn debug_log_function(path: Option<&str>, name: &str, body: &str) {
    debug_log_line_to(path, &format!("function: {name} -> {body}"));
}

fn debug_log_source(path: Option<&str>, target: &str) {
    debug_log_line_to(path, &format!("source: {target}"));
}

fn main() {
    let args: Vec<String> = env::args().collect();
    reset_signal_handlers();

    if args.len() > 1 && args[1] == "--ctl" {
        std::process::exit(ctl::run_ctl_client(&args[2..]));
    }
    if args.len() > 1 && args[1] == "--foreach-worker" {
        if let Err(err) = run_foreach_worker(&args[2..]) {
            eprintln!("unshell: {err}");
            std::process::exit(1);
        }
        return;
    }
    if args.len() > 1 && args[1] == "--function-worker" {
        match run_function_worker(&args[2..]) {
            Ok(code) => std::process::exit(code),
            Err(err) => {
                eprintln!("unshell: {err}");
                std::process::exit(1);
            }
        }
    }
    if args.len() > 1 && args[1] == "--block-worker" {
        match run_block_worker(&args[2..]) {
            Ok(code) => std::process::exit(code),
            Err(err) => {
                eprintln!("unshell: {err}");
                std::process::exit(1);
            }
        }
    }
    if args.len() > 1 && args[1] == "--capture-worker" {
        if let Err(err) = run_capture_worker(&args[2..]) {
            eprintln!("unshell: {err}");
            std::process::exit(1);
        }
        return;
    }
    if args.len() > 1 && args[1] == "--builtin-worker" {
        match run_builtin_worker(&args[2..]) {
            Ok(code) => std::process::exit(code),
            Err(err) => {
                eprintln!("unshell: {err}");
                std::process::exit(1);
            }
        }
    }

    let (startup, script, script_args) = match parse_startup_args(&args[1..]) {
        Ok(value) => value,
        Err(err) => {
            eprintln!("unshell: {err}");
            std::process::exit(1);
        }
    };

    if let Some(path) = startup.restore_path.as_deref() {
        if script.is_some() {
            eprintln!("unshell: --restore is only supported in repl mode");
            std::process::exit(1);
        }
        let state = match read_shell_state_file(Path::new(path)) {
            Ok(state) => state,
            Err(err) => {
                eprintln!("unshell: failed to read restore state: {err}");
                std::process::exit(1);
            }
        };
        let _ = std::fs::remove_file(path);
        run_repl_with_state(&startup, state);
        return;
    }

    if let Some(script) = script {
        let mut state = ShellState::new();
        init_shell_state(&mut state, "script");
        state.positional = script_args;
        match load_startup(&mut state, &startup) {
            Ok(FlowControl::None) => {}
            Ok(FlowControl::Exit) => std::process::exit(state.last_status),
            Ok(FlowControl::Return(_)) => {
                eprintln!("unshell: return not allowed in startup");
                std::process::exit(1);
            }
            Ok(FlowControl::Break) => {
                eprintln!("unshell: break not allowed in startup");
                std::process::exit(1);
            }
            Ok(FlowControl::Continue) => {
                eprintln!("unshell: continue not allowed in startup");
                std::process::exit(1);
            }
            Err(err) => eprintln!("unshell: failed to load startup: {err}"),
        }
        match script {
            StartupScript::File(path) => {
                if let Err(err) = run_script_with_state(&path, state) {
                    eprintln!("unshell: failed to run script '{}': {err}", path);
                    std::process::exit(1);
                }
            }
            StartupScript::Command(command) => {
                if let Err(err) = run_command_with_state(&command, state) {
                    eprintln!("unshell: failed to run command: {err}");
                    std::process::exit(1);
                }
            }
        }
        return;
    }

    run_repl(&startup);
}

fn reset_signal_handlers() {
    unsafe {
        let _ = libc::signal(libc::SIGINT, libc::SIG_DFL);
        let _ = libc::signal(libc::SIGQUIT, libc::SIG_DFL);
        let _ = libc::signal(libc::SIGTSTP, libc::SIG_DFL);
    }
}

fn report_exec_error(cmd: &str, err: &io::Error) {
    eprintln!("unshell: failed to execute '{cmd}': {err}");
    if err.kind() != io::ErrorKind::NotFound {
        return;
    }
    let Some(path) = resolve_command_path(cmd) else {
        return;
    };
    let Ok(line) = read_shebang_line(&path) else {
        return;
    };
    let Some(interpreter) = parse_shebang_interpreter(&line) else {
        return;
    };
    if !Path::new(&interpreter).exists() {
        eprintln!(
            "unshell: '{}' uses '{interpreter}', but the interpreter was not found",
            path.display()
        );
    }
}

fn resolve_command_path(cmd: &str) -> Option<PathBuf> {
    if cmd.contains('/') {
        let path = PathBuf::from(cmd);
        return if is_executable_file(&path) {
            Some(path)
        } else {
            None
        };
    }
    let path_var = env::var("PATH").ok()?;
    for dir in path_var.split(':') {
        if dir.is_empty() {
            continue;
        }
        let candidate = Path::new(dir).join(cmd);
        if is_executable_file(&candidate) {
            return Some(candidate);
        }
    }
    None
}

fn is_executable_file(path: &Path) -> bool {
    let Ok(meta) = std::fs::metadata(path) else {
        return false;
    };
    if !meta.is_file() {
        return false;
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        meta.permissions().mode() & 0o111 != 0
    }
    #[cfg(not(unix))]
    {
        true
    }
}

fn read_shebang_line(path: &Path) -> io::Result<String> {
    let file = File::open(path)?;
    let mut reader = BufReader::new(file);
    let mut line = String::new();
    let _ = reader.read_line(&mut line)?;
    Ok(line)
}

fn parse_shebang_interpreter(line: &str) -> Option<String> {
    let trimmed = line.trim_end();
    let rest = trimmed.strip_prefix("#!")?;
    let rest = rest.trim_start();
    let mut parts = rest.split_whitespace();
    let first = parts.next()?;
    Some(first.to_string())
}

#[cfg(feature = "repl")]
fn run_repl(startup: &StartupConfig) {
    run_repl_with_state(startup, ShellState::new());
}

#[cfg(feature = "repl")]
fn run_repl_with_state(startup: &StartupConfig, mut state: ShellState) {
    init_shell_state(&mut state, "repl");
    match load_startup(&mut state, startup) {
        Ok(FlowControl::None) => {}
        Ok(FlowControl::Exit) => return,
        Ok(FlowControl::Return(_)) => {
            eprintln!("unshell: return not allowed in startup");
        }
        Ok(FlowControl::Break) => {
            eprintln!("unshell: break not allowed in startup");
        }
        Ok(FlowControl::Continue) => {
            eprintln!("unshell: continue not allowed in startup");
        }
        Err(err) => eprintln!("unshell: failed to load startup: {err}"),
    }
    maybe_print_refresh_notice(&mut state);
    repl::run_repl(&mut state);
}

#[cfg(not(feature = "repl"))]
fn run_repl(startup: &StartupConfig) {
    run_repl_with_state(startup, ShellState::new());
}

#[cfg(not(feature = "repl"))]
fn run_repl_with_state(startup: &StartupConfig, mut state: ShellState) {
    let stdin = io::stdin();
    let mut stdout = io::stdout();

    init_shell_state(&mut state, "repl");
    match load_startup(&mut state, startup) {
        Ok(FlowControl::None) => {}
        Ok(FlowControl::Exit) => return,
        Ok(FlowControl::Return(_)) => {
            eprintln!("unshell: return not allowed in startup");
        }
        Ok(FlowControl::Break) => {
            eprintln!("unshell: break not allowed in startup");
        }
        Ok(FlowControl::Continue) => {
            eprintln!("unshell: continue not allowed in startup");
        }
        Err(err) => eprintln!("unshell: failed to load startup: {err}"),
    }
    maybe_print_refresh_notice(&mut state);
    println!(
        "unshell: compiled without rustyline repl; using minimal input (no line editing or completion)"
    );

    loop {
        maybe_print_incomplete_marker(&mut stdout, &mut state);
        if print_prompt(&mut stdout).is_err() {
            break;
        }

        let mut line = String::new();
        match stdin.read_line(&mut line) {
            Ok(0) => break, // EOF
            Ok(_) => {
                if !process_line(&line, &mut state) {
                    break;
                }
            }
            Err(err) => {
                eprintln!("unshell: failed to read line: {err}");
                break;
            }
        }
    }
}

#[cfg(not(feature = "repl"))]
fn maybe_print_incomplete_marker(stdout: &mut io::Stdout, state: &mut ShellState) {
    if state.needs_cursor_check {
        let _ = print_prompt_spacer(stdout);
        state.needs_cursor_check = false;
        return;
    }
    if !state.last_output_newline {
        let _ = print_prompt_spacer(stdout);
        state.last_output_newline = true;
    }
}

#[derive(Default)]
struct StartupConfig {
    no_rc: bool,
    rc_path: Option<String>,
    restore_path: Option<String>,
}

enum StartupScript {
    File(String),
    Command(String),
}

fn parse_startup_args(
    args: &[String],
) -> Result<(StartupConfig, Option<StartupScript>, Vec<String>), String> {
    let mut config = StartupConfig::default();
    let mut idx = 0;
    let mut script = None;
    let mut script_args = Vec::new();

    while idx < args.len() {
        let arg = &args[idx];
        if arg == "--norc" {
            config.no_rc = true;
            idx += 1;
            continue;
        }
        if arg == "--restore" {
            let value = args.get(idx + 1).ok_or("--restore requires a path")?;
            config.restore_path = Some(value.clone());
            config.no_rc = true;
            idx += 2;
            continue;
        }
        if arg == "--rc" {
            let value = args.get(idx + 1).ok_or("--rc requires a path")?;
            config.rc_path = Some(value.clone());
            idx += 2;
            continue;
        }
        if arg == "-c" {
            let value = args.get(idx + 1).ok_or("-c requires a command")?;
            script = Some(StartupScript::Command(value.clone()));
            script_args = args[idx + 2..].to_vec();
            break;
        }
        if arg.starts_with('-') {
            return Err(format!("unknown option '{arg}'"));
        }
        script = Some(StartupScript::File(arg.clone()));
        script_args = args[idx + 1..].to_vec();
        break;
    }

    Ok((config, script, script_args))
}

fn init_shell_state(state: &mut ShellState, mode: &str) {
    let shell = "ush";
    unsafe {
        std::env::set_var("SHELL", shell);
        std::env::set_var("USH_MODE", mode);
    }
    state.set_var("SHELL", shell.to_string());
    state.set_var("USH_MODE", mode.to_string());
    state.interactive = mode == "repl";
    state.last_output_newline = true;
    state.needs_cursor_check = false;
}

fn maybe_print_refresh_notice(state: &mut ShellState) {
    let notice = match env::var(REFRESH_NOTICE_ENV) {
        Ok(value) => value,
        Err(_) => return,
    };
    unsafe {
        env::remove_var(REFRESH_NOTICE_ENV);
    }
    if notice.trim().is_empty() {
        return;
    }
    println!("unshell: {notice}");
    state.last_output_newline = true;
}

fn run_script_with_state(path: &str, mut state: ShellState) -> io::Result<()> {
    let file = File::open(path)?;
    let reader = BufReader::new(file);
    let lines: Vec<String> = reader.lines().collect::<Result<_, _>>()?;

    let mut ctx = ScriptContext {
        lines,
        state: &mut state,
    };
    match ctx
        .execute_with_exit()
        .map_err(|err| io::Error::new(io::ErrorKind::Other, err))?
    {
        FlowControl::Exit => {
            std::process::exit(state.last_status);
        }
        FlowControl::Return(_) => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "return not allowed outside functions",
            ));
        }
        FlowControl::Break => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "break not allowed outside loops",
            ));
        }
        FlowControl::Continue => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "continue not allowed outside loops",
            ));
        }
        FlowControl::None => {}
    }

    Ok(())
}

fn run_command_with_state(command: &str, mut state: ShellState) -> io::Result<()> {
    let lines: Vec<String> = command.lines().map(|line| line.to_string()).collect();
    let mut ctx = ScriptContext {
        lines,
        state: &mut state,
    };
    match ctx
        .execute_with_exit()
        .map_err(|err| io::Error::new(io::ErrorKind::Other, err))?
    {
        FlowControl::Exit => {
            std::process::exit(state.last_status);
        }
        FlowControl::Return(_) => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "return not allowed outside functions",
            ));
        }
        FlowControl::Break => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "break not allowed outside loops",
            ));
        }
        FlowControl::Continue => {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "continue not allowed outside loops",
            ));
        }
        FlowControl::None => {}
    }
    Ok(())
}

fn source_file(path: &Path, state: &mut ShellState) -> Result<FlowControl, String> {
    debug_log_source(
        state.options.debug_log_path.as_deref(),
        &path.display().to_string(),
    );
    let file = File::open(path).map_err(|err| err.to_string())?;
    let reader = BufReader::new(file);
    let lines: Vec<String> = reader
        .lines()
        .collect::<Result<_, _>>()
        .map_err(|err| err.to_string())?;
    let mut ctx = ScriptContext { lines, state };
    ctx.execute_with_exit()
}

fn load_startup(state: &mut ShellState, startup: &StartupConfig) -> Result<FlowControl, String> {
    if startup.no_rc {
        return Ok(FlowControl::None);
    }
    if let Some(path) = startup.rc_path.as_deref() {
        return source_file(Path::new(path), state);
    }
    let mut candidates = Vec::new();
    candidates.push(PathBuf::from("/etc/unshell/init"));
    if let Ok(xdg) = env::var("XDG_CONFIG_HOME") {
        if !xdg.trim().is_empty() {
            candidates.push(Path::new(&xdg).join("unshell").join("init"));
        }
    }
    if let Ok(home) = env::var("HOME") {
        candidates.push(
            Path::new(&home)
                .join(".config")
                .join("unshell")
                .join("init"),
        );
        candidates.push(Path::new(&home).join(".unshell").join("init"));
    }

    for path in candidates {
        if path.exists() {
            return source_file(&path, state);
        }
    }

    Ok(FlowControl::None)
}

#[cfg(feature = "repl")]
pub(crate) fn build_prompt(state: &mut ShellState) -> String {
    let command = state.repl.prompt_command.clone();
    match command.as_deref() {
        None => DEFAULT_PROMPT.to_string(),
        Some(command) => match prompt_command_output(command, state) {
            Ok(prompt) => prompt,
            Err(err) => {
                eprintln!("unshell: prompt: {err}");
                DEFAULT_PROMPT.to_string()
            }
        },
    }
}

#[cfg(feature = "repl")]
pub(crate) fn maybe_auto_refresh_repl(state: &mut ShellState) -> Result<(), String> {
    if !state.interactive {
        return Ok(());
    }
    if !self_exe_missing() {
        return Ok(());
    }
    refresh_repl_inner(state, "new binary detected; refreshed repl")
}

#[cfg(feature = "repl")]
fn refresh_repl_inner(state: &mut ShellState, notice: &str) -> Result<(), String> {
    let (state_path, _guard) = write_shell_state_file(state)
        .map_err(|err| format!("failed to write refresh state: {err}"))?;
    let mut cmd = build_self_command();
    if !notice.trim().is_empty() {
        unsafe {
            env::set_var(REFRESH_NOTICE_ENV, notice);
        }
    }
    cmd.arg("--restore").arg(&state_path);
    let err = cmd.exec();
    Err(format!("failed to exec refreshed repl: {err}"))
}

#[cfg(feature = "repl")]
fn self_exe_missing() -> bool {
    match env::current_exe() {
        Ok(path) => {
            if !path.exists() {
                return true;
            }
            let text = path.to_string_lossy();
            text.ends_with(" (deleted)")
        }
        Err(_) => true,
    }
}

pub(crate) fn build_self_command() -> Command {
    if let Ok(path) = env::var("USH_REEXEC_EXE") {
        if !path.trim().is_empty() {
            return Command::new(path);
        }
    }
    if let Some(arg0) = env::args().next() {
        if arg0.contains('/') {
            let path = Path::new(&arg0);
            if path.exists() {
                return Command::new(path);
            }
        }
    }
    if let Ok(path) = env::current_exe() {
        if path.exists() && !path.to_string_lossy().ends_with(" (deleted)") {
            return Command::new(path);
        }
    }
    Command::new("ush")
}

#[cfg(feature = "repl")]
fn prompt_command_output(command: &str, state: &mut ShellState) -> Result<String, String> {
    let (mut read, write) = create_pipe()?;
    let saved_stdout = dup_fd(libc::STDOUT_FILENO)?;
    dup2_fd(write.as_raw_fd(), libc::STDOUT_FILENO)?;
    drop(write);

    let saved_last_status = state.last_status;
    let saved_output_newline = state.last_output_newline;
    let saved_cursor_check = state.needs_cursor_check;

    let flow = process_line_raw(command, state);

    let _ = unsafe { libc::dup2(saved_stdout, libc::STDOUT_FILENO) };
    let _ = unsafe { libc::close(saved_stdout) };

    let mut output = String::new();
    read.read_to_string(&mut output)
        .map_err(|err| format!("failed to read prompt output: {err}"))?;

    state.last_status = saved_last_status;
    state.last_output_newline = saved_output_newline;
    state.needs_cursor_check = saved_cursor_check;

    match flow {
        FlowControl::Exit => Err("exit not allowed in prompt".into()),
        FlowControl::Return(_) => Err("return not allowed in prompt".into()),
        FlowControl::Break => Err("break not allowed in prompt".into()),
        FlowControl::Continue => Err("continue not allowed in prompt".into()),
        FlowControl::None => {
            trim_trailing_newline(&mut output);
            Ok(output)
        }
    }
}

pub(crate) fn process_line(line: &str, state: &mut ShellState) -> bool {
    let mut ctx = ScriptContext {
        lines: vec![line.to_string()],
        state,
    };
    match ctx.execute_with_exit() {
        Ok(FlowControl::Exit) => false,
        Ok(FlowControl::Return(_)) => {
            eprintln!("unshell: return not allowed outside functions");
            true
        }
        Ok(FlowControl::Break) => {
            eprintln!("unshell: break not allowed outside loops");
            true
        }
        Ok(FlowControl::Continue) => {
            eprintln!("unshell: continue not allowed outside loops");
            true
        }
        Ok(FlowControl::None) => true,
        Err(err) => {
            eprintln!("unshell: {err}");
            true
        }
    }
}

fn exit_on_error(state: &ShellState) -> bool {
    state.options.exit_on_error && state.error_check_depth == 0 && state.last_status != 0
}

// A tested command suppresses error exits throughout functions, source, and eval.
fn checked_segment(
    state: &mut ShellState,
    tested: bool,
    run: impl FnOnce(&mut ShellState) -> Result<FlowControl, String>,
) -> FlowControl {
    if tested {
        state.error_check_depth += 1;
    }
    let result = run(state);
    if tested {
        state.error_check_depth -= 1;
    }
    let flow = match result {
        Ok(flow) => flow,
        Err(err) => {
            eprintln!("unshell: {err}");
            state.last_status = 1;
            FlowControl::None
        }
    };
    if flow == FlowControl::None && !tested && exit_on_error(state) {
        FlowControl::Exit
    } else {
        flow
    }
}

fn process_line_raw(line: &str, state: &mut ShellState) -> FlowControl {
    let trimmed = line.trim();
    if trimmed.is_empty() || trimmed.starts_with('#') {
        return FlowControl::None;
    }
    let tokens = match raw_line_tokens(trimmed, state) {
        Ok(tokens) => tokens,
        Err(err) => {
            eprintln!("unshell: {err}");
            state.last_status = 1;
            return if exit_on_error(state) {
                FlowControl::Exit
            } else {
                FlowControl::None
            };
        }
    };
    execute_token_chains(&tokens, state, true)
}

fn run_expanded_tokens(tokens: &[OpToken], state: &mut ShellState) -> Result<FlowControl, String> {
    Ok(execute_token_chains(tokens, state, false))
}

fn execute_token_chains(tokens: &[OpToken], state: &mut ShellState, expand: bool) -> FlowControl {
    for sequence in split_tokens_on_semicolons(tokens) {
        if sequence.is_empty() {
            continue;
        }
        let chain = match split_tokens_on_and_or(&sequence) {
            Ok(chain) => chain,
            Err(err) => {
                let flow = checked_segment(state, false, |_| Err(err));
                if flow != FlowControl::None {
                    return flow;
                }
                continue;
            }
        };
        let chain_len = chain.len();
        let mut last_success = true;
        for (index, (op, segment)) in chain.into_iter().enumerate() {
            if segment.is_empty() {
                continue;
            }
            match op {
                LogicOp::And if !last_success => continue,
                LogicOp::Or if last_success => continue,
                _ => {}
            }
            let flow = checked_segment(state, index + 1 < chain_len, |state| {
                if expand {
                    let expanded = expand_op_tokens(&segment, state)?;
                    run_expanded_tokens(&expanded, state)
                } else {
                    match run_pipeline_tokens(&segment, state)? {
                        RunResult::Exit => Ok(FlowControl::Exit),
                        RunResult::Return(code) => Ok(FlowControl::Return(code)),
                        RunResult::Break => Ok(FlowControl::Break),
                        RunResult::Continue => Ok(FlowControl::Continue),
                        RunResult::Success(_) => Ok(FlowControl::None),
                    }
                }
            });
            if flow != FlowControl::None {
                return flow;
            }
            last_success = state.last_status == 0;
        }
    }
    FlowControl::None
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Operator {
    Pipe,
    And,
    Or,
    Semi,
}

#[derive(Clone, Debug)]
struct WordToken {
    value: String,
    protected: bool,
}

#[derive(Clone, Debug)]
enum OpToken {
    Word(WordToken),
    Op(Operator),
}

#[derive(Clone, Debug)]
enum OutputTarget {
    File(String),
    Stdout,
    Stderr,
    Null,
}

#[derive(Clone, Debug)]
struct OutputRedir {
    target: OutputTarget,
    append: bool,
}

#[derive(Clone, Debug, Default)]
struct Redirections {
    stdin: Option<String>,
    stdout: Option<OutputRedir>,
    stderr: Option<OutputRedir>,
}

#[derive(Clone, Debug)]
struct CommandSpec {
    args: Vec<String>,
    redirs: Redirections,
    env_overrides: Vec<(String, String)>,
}

#[derive(Clone, Debug)]
struct FunctionCall {
    name: String,
    args: Vec<String>,
    redirs: Redirections,
}

#[derive(Clone, Debug)]
struct InlineBlock {
    block: String,
    redirs: Redirections,
}

fn raw_line_tokens(line: &str, state: &ShellState) -> Result<Vec<OpToken>, String> {
    let args = parse_args(line)?;
    let mut tokens = Vec::new();
    push_tokens_as_ops(args, &mut tokens)?;
    expand_aliases_in_tokens(tokens, state)
}

fn push_tokens_as_ops(tokens: Vec<String>, out: &mut Vec<OpToken>) -> Result<(), String> {
    for token in tokens {
        let parts = split_token_on_operators(&token, false);
        out.extend(parts);
    }
    Ok(())
}

fn expand_aliases_in_tokens(
    tokens: Vec<OpToken>,
    state: &ShellState,
) -> Result<Vec<OpToken>, String> {
    let mut out = Vec::new();
    let mut current = Vec::new();

    for token in tokens {
        match token {
            OpToken::Op(op) => {
                if !current.is_empty() {
                    let expanded = apply_alias(current, state)?;
                    push_tokens_as_ops(expanded, &mut out)?;
                    current = Vec::new();
                }
                out.push(OpToken::Op(op));
            }
            OpToken::Word(word) => current.push(word.value),
        }
    }

    if !current.is_empty() {
        let expanded = apply_alias(current, state)?;
        push_tokens_as_ops(expanded, &mut out)?;
    }

    Ok(out)
}

fn is_inline_block_token(token: &str) -> bool {
    matches!(
        parse_brace_block(token),
        BraceParse::Inline { head, tail: None, .. } if head.trim().is_empty()
    )
}

fn expand_op_tokens(tokens: &[OpToken], state: &ShellState) -> Result<Vec<OpToken>, String> {
    let mut out = Vec::new();
    for token in tokens {
        match token {
            OpToken::Op(op) => out.push(OpToken::Op(op.clone())),
            OpToken::Word(word) => {
                if is_inline_block_token(&word.value) {
                    out.push(OpToken::Word(WordToken {
                        value: word.value.clone(),
                        protected: true,
                    }));
                    continue;
                }
                let expanded = expand_tokens_with_meta(vec![word.value.clone()], state)?;
                let mut parts = split_expanded_tokens(expanded)?;
                out.append(&mut parts);
            }
        }
    }
    Ok(out)
}

fn split_expanded_tokens(tokens: Vec<ExpandedToken>) -> Result<Vec<OpToken>, String> {
    let mut out = Vec::new();
    for token in tokens {
        let mut parts = split_token_ops(&token)?;
        out.append(&mut parts);
    }
    Ok(out)
}

fn split_token_ops(token: &ExpandedToken) -> Result<Vec<OpToken>, String> {
    if token.protected || !token.allow_split {
        return Ok(vec![OpToken::Word(WordToken {
            value: token.value.clone(),
            protected: token.protected,
        })]);
    }
    if token.value.is_empty() {
        return Ok(vec![OpToken::Word(WordToken {
            value: String::new(),
            protected: token.protected,
        })]);
    }

    Ok(split_token_on_operators(&token.value, token.protected))
}

fn split_token_on_operators(token: &str, protected: bool) -> Vec<OpToken> {
    let mut parts = Vec::new();
    let mut current = String::new();
    let chars: Vec<char> = token.chars().collect();
    let mut bracket_depth = 0;
    let mut paren_depth = 0;
    let mut brace_depth = 0;
    let mut in_double = false;
    let mut in_single = false;
    let mut idx = 0;

    while idx < chars.len() {
        let ch = chars[idx];

        if in_double && ch == '\\' && paren_depth == 0 {
            current.push(ch);
            if idx + 1 < chars.len() {
                current.push(chars[idx + 1]);
            }
            idx += 2;
            continue;
        }

        match ch {
            '\'' if !in_double && bracket_depth == 0 && paren_depth == 0 => {
                in_single = !in_single;
                current.push(ch);
                idx += 1;
                continue;
            }
            '"' if !in_single && bracket_depth == 0 && paren_depth == 0 => {
                in_double = !in_double;
                current.push(ch);
                idx += 1;
                continue;
            }
            _ => {}
        }

        if ch == '$' && bracket_depth == 0 && paren_depth == 0 {
            if idx + 1 < chars.len() && chars[idx + 1] == '(' {
                paren_depth = 1;
                current.push(ch);
                current.push('(');
                idx += 2;
                continue;
            }
        }

        if ch == '[' && paren_depth == 0 {
            if bracket_depth == 0 {
                if idx + 1 < chars.len() && chars[idx + 1].is_whitespace() {
                    current.push(ch);
                    idx += 1;
                    continue;
                }
                bracket_depth = 1;
            } else {
                bracket_depth += 1;
            }
            current.push(ch);
            idx += 1;
            continue;
        }

        if ch == ']' && bracket_depth > 0 {
            bracket_depth -= 1;
            current.push(ch);
            idx += 1;
            continue;
        }

        if ch == '(' && paren_depth > 0 {
            paren_depth += 1;
            current.push(ch);
            idx += 1;
            continue;
        }

        if ch == ')' && paren_depth > 0 {
            paren_depth -= 1;
            current.push(ch);
            idx += 1;
            continue;
        }

        if bracket_depth == 0 && paren_depth == 0 && !in_double && !in_single {
            if ch == '{' {
                brace_depth += 1;
                current.push(ch);
                idx += 1;
                continue;
            }
            if ch == '}' && brace_depth > 0 {
                brace_depth -= 1;
                current.push(ch);
                idx += 1;
                continue;
            }
        }

        if bracket_depth == 0 && paren_depth == 0 && brace_depth == 0 && !in_double && !in_single {
            if ch == ';' {
                if !current.is_empty() {
                    parts.push(OpToken::Word(WordToken {
                        value: current.clone(),
                        protected,
                    }));
                    current.clear();
                }
                parts.push(OpToken::Op(Operator::Semi));
                idx += 1;
                continue;
            }
            if ch == '|' {
                if !current.is_empty() {
                    parts.push(OpToken::Word(WordToken {
                        value: current.clone(),
                        protected,
                    }));
                    current.clear();
                }
                if idx + 1 < chars.len() && chars[idx + 1] == '|' {
                    parts.push(OpToken::Op(Operator::Or));
                    idx += 2;
                } else {
                    parts.push(OpToken::Op(Operator::Pipe));
                    idx += 1;
                }
                continue;
            }
            if ch == '&' && idx + 1 < chars.len() && chars[idx + 1] == '&' {
                if !current.is_empty() {
                    parts.push(OpToken::Word(WordToken {
                        value: current.clone(),
                        protected,
                    }));
                    current.clear();
                }
                parts.push(OpToken::Op(Operator::And));
                idx += 2;
                continue;
            }
        }

        current.push(ch);
        idx += 1;
    }

    if !current.is_empty() {
        parts.push(OpToken::Word(WordToken {
            value: current,
            protected,
        }));
    }

    if parts.is_empty() {
        parts.push(OpToken::Word(WordToken {
            value: token.to_string(),
            protected,
        }));
    }

    parts
}

fn split_tokens_on_semicolons(tokens: &[OpToken]) -> Vec<Vec<OpToken>> {
    let mut parts = Vec::new();
    let mut current = Vec::new();

    for token in tokens {
        if matches!(token, OpToken::Op(Operator::Semi)) {
            if !current.is_empty() {
                parts.push(current);
                current = Vec::new();
            }
            continue;
        }
        current.push(token.clone());
    }

    if !current.is_empty() {
        parts.push(current);
    }

    parts
}

fn split_tokens_on_and_or(tokens: &[OpToken]) -> Result<Vec<(LogicOp, Vec<OpToken>)>, String> {
    let mut parts = Vec::new();
    let mut current = Vec::new();
    let mut next_op = LogicOp::None;

    for token in tokens {
        match token {
            OpToken::Op(Operator::And) => {
                if current.is_empty() {
                    return Err("empty command in chain".into());
                }
                parts.push((next_op, current));
                current = Vec::new();
                next_op = LogicOp::And;
            }
            OpToken::Op(Operator::Or) => {
                if current.is_empty() {
                    return Err("empty command in chain".into());
                }
                parts.push((next_op, current));
                current = Vec::new();
                next_op = LogicOp::Or;
            }
            _ => current.push(token.clone()),
        }
    }

    if current.is_empty() {
        if parts.is_empty() {
            return Ok(Vec::new());
        }
        return Err("empty command in chain".into());
    }

    parts.push((next_op, current));
    Ok(parts)
}

fn split_tokens_on_pipes(tokens: &[OpToken]) -> Result<Vec<Vec<WordToken>>, String> {
    let mut commands = Vec::new();
    let mut current = Vec::new();

    for token in tokens {
        match token {
            OpToken::Word(word) => current.push(word.clone()),
            OpToken::Op(Operator::Pipe) => {
                if current.is_empty() {
                    return Err("empty command in pipeline".into());
                }
                commands.push(current);
                current = Vec::new();
            }
            OpToken::Op(Operator::And)
            | OpToken::Op(Operator::Or)
            | OpToken::Op(Operator::Semi) => {
                return Err("unexpected operator in pipeline".into());
            }
        }
    }

    if current.is_empty() {
        return Err("empty command in pipeline".into());
    }
    commands.push(current);

    Ok(commands)
}

fn parse_redirections(tokens: Vec<WordToken>) -> Result<(Vec<String>, Redirections), String> {
    let mut args = Vec::new();
    let mut redirs = Redirections::default();
    let mut idx = 0;

    while idx < tokens.len() {
        let token = &tokens[idx];
        if token.protected {
            args.push(token.value.clone());
            idx += 1;
            continue;
        }

        if let Some(hint) =
            posix_redirection_hint(&token.value, tokens.get(idx + 1), redirs.stdout.as_ref())
        {
            return Err(hint);
        }

        if let Some((out_redir, consumed)) = parse_output_redirection(&tokens, idx)? {
            apply_output_redirection(&mut redirs, out_redir);
            idx += consumed;
            continue;
        }

        if let Some((input_path, consumed)) = parse_input_redirection(&tokens, idx)? {
            redirs.stdin = Some(input_path);
            idx += consumed;
            continue;
        }

        if token.value.contains('>') || token.value.contains('<') {
            return Err("redirection operators must be separated by whitespace".into());
        }

        args.push(token.value.clone());
        idx += 1;
    }

    Ok((args, redirs))
}

/// Detects bash/POSIX fd-style redirections (`2>&1`, `>&2`, `2>`, `&>`, ...) and
/// returns an error pointing at the unshell equivalent.
fn posix_redirection_hint(
    value: &str,
    next: Option<&WordToken>,
    stdout: Option<&OutputRedir>,
) -> Option<String> {
    let digits = value.bytes().take_while(u8::is_ascii_digit).count();
    let (fd, rest) = value.split_at(digits);
    let (both, rest) = match rest.strip_prefix('&') {
        Some(rest) if digits == 0 => (true, rest),
        _ => (false, rest),
    };
    let (op, rest) = if let Some(rest) = rest.strip_prefix(">>") {
        (">>", rest)
    } else if let Some(rest) = rest.strip_prefix('>') {
        (">", rest)
    } else if let Some(rest) = rest.strip_prefix('<') {
        ("<", rest)
    } else {
        return None;
    };
    let (dup, rest) = match rest.strip_prefix('&') {
        Some(rest) => (true, rest),
        None => (false, rest),
    };
    if digits == 0 && !both && !dup {
        return None;
    }

    let both = both
        || (dup
            && fd.is_empty()
            && !rest.is_empty()
            && !rest.bytes().all(|b| b.is_ascii_digit() || b == b'-'));
    let stream = match (both, fd) {
        (true, _) => "out+err",
        (false, "" | "1") if op != "<" => "out",
        (false, "2") => "err",
        _ => "",
    };
    let next_path = next
        .filter(|_| rest.is_empty() && !dup)
        .map(|t| t.value.as_str());
    let target = match (dup, rest, next_path) {
        (true, "1", _) if !both => "out".to_string(),
        (true, "2", _) if !both => "err".to_string(),
        (_, "/dev/null", _) | (false, "", Some("/dev/null")) => "null".to_string(),
        (_, "", Some(path)) => format!(" {path}"),
        (_, "", None) => " FILE".to_string(),
        (_, path, _) if !path.bytes().all(|b| b.is_ascii_digit() || b == b'-') => {
            format!(" {path}")
        }
        _ => String::new(),
    };

    let mut message =
        format!("'{value}' is bash/POSIX redirection syntax, which unshell doesn't use");
    // `> FILE 2>&1` sends both streams to FILE, but `err>out` targets the
    // original stdout, so suggest merging both streams instead.
    let merged = match stdout {
        Some(redir) if stream == "err" && dup && rest == "1" => match &redir.target {
            OutputTarget::File(path) if path != "/dev/null" => Some(format!(" {path}")),
            OutputTarget::File(_) | OutputTarget::Null => Some("null".to_string()),
            _ => None,
        }
        .map(|target| format!("out+err{}{target}", if redir.append { ">>" } else { ">" })),
        _ => None,
    };
    if let Some(merged) = merged {
        message.push_str(&format!(
            "; replace the stdout redirection and this with {merged}"
        ));
    } else if op == "<" && matches!(fd, "" | "0") && !dup && !target.is_empty() {
        message.push_str(&format!(
            "; try <{}",
            if target == "null" {
                " /dev/null".to_string()
            } else {
                target
            }
        ));
    } else if !stream.is_empty() && !target.is_empty() {
        message.push_str(&format!("; try {stream}{op}{target}"));
    } else {
        message.push_str("; use e.g. err>out, out>err, err>null, out+err> FILE");
    }
    Some(message)
}

fn parse_input_redirection(
    tokens: &[WordToken],
    idx: usize,
) -> Result<Option<(String, usize)>, String> {
    let token = &tokens[idx];
    if token.value != "<" {
        return Ok(None);
    }
    let target = tokens
        .get(idx + 1)
        .ok_or_else(|| "redirection missing destination".to_string())?;
    if !target.protected && (target.value.contains('>') || target.value.contains('<')) {
        return Err("redirection operators must be separated by whitespace".into());
    }
    Ok(Some((target.value.clone(), 2)))
}

fn parse_output_redirection(
    tokens: &[WordToken],
    idx: usize,
) -> Result<Option<(OutputSpec, usize)>, String> {
    let token = &tokens[idx];
    let value = token.value.as_str();

    if let Some((spec, consumed)) = parse_output_with_inline_target(value)? {
        return Ok(Some((spec, consumed)));
    }

    let (stream, append) = match value {
        ">" => (OutputStream::Stdout, false),
        ">>" => (OutputStream::Stdout, true),
        "out>" | "o>" => (OutputStream::Stdout, false),
        "out>>" | "o>>" => (OutputStream::Stdout, true),
        "err>" | "e>" => (OutputStream::Stderr, false),
        "err>>" | "e>>" => (OutputStream::Stderr, true),
        "out+err>" | "err+out>" | "o+e>" | "e+o>" => (OutputStream::Both, false),
        "out+err>>" | "err+out>>" | "o+e>>" | "e+o>>" => (OutputStream::Both, true),
        _ => return Ok(None),
    };

    let target = tokens
        .get(idx + 1)
        .ok_or_else(|| "redirection missing destination".to_string())?;
    if !target.protected && (target.value.contains('>') || target.value.contains('<')) {
        return Err("redirection operators must be separated by whitespace".into());
    }
    let output = OutputRedir {
        target: OutputTarget::File(target.value.clone()),
        append,
    };
    let consumed = 2;
    Ok(Some((
        OutputSpec {
            stream,
            redir: output,
        },
        consumed,
    )))
}

fn parse_output_with_inline_target(value: &str) -> Result<Option<(OutputSpec, usize)>, String> {
    let prefixes = [
        ("out+err>>", OutputStream::Both, true),
        ("out+err>", OutputStream::Both, false),
        ("err+out>>", OutputStream::Both, true),
        ("err+out>", OutputStream::Both, false),
        ("o+e>>", OutputStream::Both, true),
        ("o+e>", OutputStream::Both, false),
        ("e+o>>", OutputStream::Both, true),
        ("e+o>", OutputStream::Both, false),
        ("out>>", OutputStream::Stdout, true),
        ("out>", OutputStream::Stdout, false),
        ("o>>", OutputStream::Stdout, true),
        ("o>", OutputStream::Stdout, false),
        ("err>>", OutputStream::Stderr, true),
        ("err>", OutputStream::Stderr, false),
        ("e>>", OutputStream::Stderr, true),
        ("e>", OutputStream::Stderr, false),
    ];

    for (prefix, stream, append) in prefixes {
        if let Some(suffix) = value.strip_prefix(prefix) {
            if suffix.is_empty() {
                return Ok(None);
            }
            let target = match suffix {
                "out" | "o" => OutputTarget::Stdout,
                "err" | "e" => OutputTarget::Stderr,
                "null" | "n" => OutputTarget::Null,
                _ => {
                    return Err("redirection destination must be separated by whitespace".into());
                }
            };
            let output = OutputRedir { target, append };
            return Ok(Some((
                OutputSpec {
                    stream,
                    redir: output,
                },
                1,
            )));
        }
    }

    if (value.starts_with('>') || value.starts_with('<')) && !matches!(value, ">" | ">>" | "<") {
        return Err("redirection operators must be separated by whitespace".into());
    }

    Ok(None)
}

#[derive(Clone, Copy)]
enum OutputStream {
    Stdout,
    Stderr,
    Both,
}

struct OutputSpec {
    stream: OutputStream,
    redir: OutputRedir,
}

fn apply_output_redirection(redirs: &mut Redirections, spec: OutputSpec) {
    match spec.stream {
        OutputStream::Stdout => {
            redirs.stdout = Some(spec.redir);
        }
        OutputStream::Stderr => {
            redirs.stderr = Some(spec.redir);
        }
        OutputStream::Both => {
            redirs.stdout = Some(spec.redir.clone());
            redirs.stderr = Some(spec.redir);
        }
    }
}

fn split_assignments(tokens: &[String]) -> (Vec<(String, String)>, &[String]) {
    let mut assignments = Vec::new();
    let mut idx = 0;

    while idx < tokens.len() {
        if let Some((name, value)) = parse_assignment(&tokens[idx]) {
            assignments.push((name, value));
            idx += 1;
        } else {
            break;
        }
    }

    (assignments, &tokens[idx..])
}

fn is_valid_alias_name(name: &str) -> bool {
    let mut chars = name.chars();
    let first = match chars.next() {
        Some(ch) => ch,
        None => return false,
    };

    if !(first.is_ascii_alphabetic() || first == '_') {
        return false;
    }

    for ch in chars {
        if !(ch.is_ascii_alphanumeric() || ch == '_' || ch == '-') {
            return false;
        }
    }

    true
}

fn is_quoted_token(token: &str) -> bool {
    (token.starts_with('\'') && token.ends_with('\'') && token.len() >= 2)
        || (token.starts_with('"') && token.ends_with('"') && token.len() >= 2)
}

fn command_alias_index(tokens: &[String]) -> Option<usize> {
    for (idx, token) in tokens.iter().enumerate() {
        if is_quoted_token(token) {
            return Some(idx);
        }
        if parse_assignment(token).is_some() {
            continue;
        }
        return Some(idx);
    }
    None
}

fn apply_alias(tokens: Vec<String>, state: &ShellState) -> Result<Vec<String>, String> {
    if tokens.is_empty() {
        return Ok(tokens);
    }

    let log_path = state.options.debug_log_path.clone();
    let mut current = tokens;
    let recursive = state.options.aliases_recursive;
    let mut depth = 0;
    loop {
        let mut changed = false;
        let mut next = Vec::new();
        let command_idx = command_alias_index(&current);

        for (idx, token) in current.iter().enumerate() {
            if is_quoted_token(token) {
                next.push(token.clone());
                continue;
            }

            if Some(idx) == command_idx {
                if let Some(alias) = state.aliases.get(token) {
                    debug_log_alias(log_path.as_deref(), token, &alias.value, false);
                    let alias_tokens = parse_args(&alias.value)?;
                    next.extend(alias_tokens);
                    changed = true;
                    continue;
                }
            }

            if let Some(alias) = state.aliases.get(token) {
                if alias.global {
                    debug_log_alias(log_path.as_deref(), token, &alias.value, true);
                    let alias_tokens = parse_args(&alias.value)?;
                    next.extend(alias_tokens);
                    changed = true;
                    continue;
                }
            }

            next.push(token.clone());
        }

        if !changed {
            return Ok(current);
        }

        if !recursive {
            return Ok(next);
        }

        depth += 1;
        if depth > 32 {
            return Err("alias expansion exceeded recursion limit".into());
        }

        current = next;
    }
}

fn parse_assignment(token: &str) -> Option<(String, String)> {
    let mut parts = token.splitn(2, '=');
    let name = parts.next()?;
    let value = parts.next()?;

    if !is_valid_var_name(name) {
        return None;
    }

    Some((name.to_string(), value.to_string()))
}

fn is_valid_var_name(name: &str) -> bool {
    let mut chars = name.chars();
    let first = match chars.next() {
        Some(ch) => ch,
        None => return false,
    };

    if !is_var_start(first) {
        return false;
    }

    for ch in chars {
        if !is_var_char(ch) {
            return false;
        }
    }

    true
}

pub(crate) enum RunResult {
    Success(bool),
    Exit,
    Return(i32),
    Break,
    Continue,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FlowControl {
    None,
    Exit,
    Return(i32),
    Break,
    Continue,
}

fn run_pipeline_tokens(tokens: &[OpToken], state: &mut ShellState) -> Result<RunResult, String> {
    let commands = split_tokens_on_pipes(tokens)?;
    if commands.is_empty() {
        return Ok(RunResult::Success(true));
    }

    if commands.len() == 1 {
        let args = &commands[0];
        let raw_args: Vec<String> = args.iter().map(|t| t.value.clone()).collect();
        let (assignments, remaining) = split_assignments(&raw_args);
        let assignments_len = assignments.len();
        if remaining.is_empty() {
            for (name, value) in assignments {
                state.set_var(&name, value);
            }
            state.last_status = 0;
            return Ok(RunResult::Success(true));
        }
        let remaining_tokens: Vec<WordToken> = args.iter().skip(assignments_len).cloned().collect();
        let (remaining_args, redirs) = parse_redirections(remaining_tokens)?;
        if remaining_args.is_empty() {
            return Err("empty command in pipeline".into());
        }

        if let Some(func) = state.functions.get(&remaining_args[0]).cloned() {
            for (name, value) in assignments {
                state.set_var(&name, value);
            }
            return with_redirections(&redirs, || run_function(&remaining_args, func, state));
        }
        if is_builtin(&remaining_args[0]) {
            for (name, value) in assignments {
                state.set_var(&name, value);
            }
            return with_redirections(&redirs, || {
                run_builtin(&remaining_args, state)?
                    .ok_or_else(|| "builtin dispatch failed".to_string())
            });
        }
        let result = run_pipeline(
            vec![CommandSpec {
                args: remaining_args,
                redirs,
                env_overrides: assignments,
            }],
            state,
        )?;
        let stdin_is_terminal = io::stdin().is_terminal();
        if should_exit_for_signal(
            state,
            result.last_signal,
            state.last_status,
            stdin_is_terminal,
        ) {
            return Ok(RunResult::Exit);
        }
        return Ok(RunResult::Success(result.success));
    }

    let stages = build_pipeline_stages_from_word_segments(commands, state)?;
    let result = run_pipeline_stages(stages, state)?;
    let stdin_is_terminal = io::stdin().is_terminal();
    if should_exit_for_signal(
        state,
        result.last_signal,
        state.last_status,
        stdin_is_terminal,
    ) {
        return Ok(RunResult::Exit);
    }
    Ok(RunResult::Success(result.success))
}

fn should_exit_for_signal(
    state: &ShellState,
    signal: Option<i32>,
    last_status: i32,
    stdin_is_terminal: bool,
) -> bool {
    if state.interactive || !stdin_is_terminal {
        return false;
    }
    if matches!(signal, Some(libc::SIGINT | libc::SIGQUIT)) {
        return true;
    }
    last_status == 128 + libc::SIGINT || last_status == 128 + libc::SIGQUIT
}

fn build_pipeline_stages_from_word_segments(
    segments: Vec<Vec<WordToken>>,
    state: &mut ShellState,
) -> Result<Vec<PipelineStage>, String> {
    let mut stages = Vec::new();

    for segment in segments {
        if segment.is_empty() {
            return Err("empty command in pipeline".into());
        }

        let segment_line = segment
            .iter()
            .map(|token| token.value.as_str())
            .collect::<Vec<_>>()
            .join(" ");
        let brace = parse_brace_block(&segment_line);
        match brace {
            BraceParse::Inline { head, body, tail } if head.trim().is_empty() => {
                if let Some(tail) = tail {
                    return Err(format!("unexpected trailing text after block: {tail}"));
                }
                stages.push(PipelineStage::Block(InlineBlock {
                    block: body,
                    redirs: Redirections::default(),
                }));
                continue;
            }
            BraceParse::Open { head, .. } if head.trim().is_empty() => {
                return Err("inline block missing '}' in pipeline".into());
            }
            _ => {}
        }
        if let Some(stage) = foreach_stage_from_line(&segment_line)? {
            stages.push(stage);
            continue;
        }

        let raw: Vec<String> = segment.iter().map(|t| t.value.clone()).collect();
        let (assignments, remaining) = split_assignments(&raw);
        let assignments_len = assignments.len();
        if remaining.is_empty() {
            return Err("empty command in pipeline".into());
        }
        let remaining_tokens: Vec<WordToken> = segment.into_iter().skip(assignments_len).collect();
        let (args, redirs) = parse_redirections(remaining_tokens)?;
        if args.is_empty() {
            return Err("empty command in pipeline".into());
        }
        if is_builtin(&args[0]) {
            if matches!(args[0].as_str(), "break" | "continue") {
                return Err(format!("{} not allowed in pipeline", args[0]));
            }
            stages.push(PipelineStage::Builtin {
                args,
                redirs,
                assignments,
            });
            continue;
        }
        if state.functions.contains_key(&args[0]) {
            for (name, value) in assignments {
                state.set_var(&name, value);
            }
            stages.push(PipelineStage::Function(FunctionCall {
                name: args[0].clone(),
                args: args[1..].to_vec(),
                redirs,
            }));
            continue;
        }
        stages.push(PipelineStage::External(CommandSpec {
            args,
            redirs,
            env_overrides: assignments,
        }));
    }

    Ok(stages)
}

fn run_function(
    args: &[String],
    func: FunctionDef,
    state: &mut ShellState,
) -> Result<RunResult, String> {
    if state.locals_stack.len() >= FUNCTION_MAX_DEPTH {
        return Err("function call depth exceeded".into());
    }
    let log_path = state.options.debug_log_path.clone();
    let cmd_text = format_command(args);
    debug_log_run(log_path.as_deref(), &cmd_text);
    debug_log_function(
        log_path.as_deref(),
        &args[0],
        &format_function_body(&func.body),
    );
    state.positional_stack.push(state.positional.clone());
    state.positional = args[1..].to_vec();
    state.locals_stack.push(HashMap::new());
    state.last_status = 0;

    let result = match func.body {
        FunctionBody::Inline(body) => execute_inline_block(&body, state),
        FunctionBody::Block(lines) => {
            let mut ctx = ScriptContext { lines, state };
            ctx.execute_with_exit()
        }
    };

    let flow = result;
    state.positional = state.positional_stack.pop().unwrap_or_default();
    state.locals_stack.pop();

    let result = match flow? {
        FlowControl::Exit => RunResult::Exit,
        FlowControl::Return(code) => RunResult::Success(code == 0),
        FlowControl::Break => RunResult::Break,
        FlowControl::Continue => RunResult::Continue,
        FlowControl::None => RunResult::Success(state.last_status == 0),
    };
    debug_log_exit(log_path.as_deref(), &cmd_text, state.last_status);
    Ok(result)
}

fn run_builtin_worker(args: &[String]) -> Result<i32, String> {
    let mut idx = 0;
    let mut locals_path: Option<PathBuf> = None;
    let mut assignments = Vec::new();
    let mut cmd_args: Vec<String> = Vec::new();

    while idx < args.len() {
        match args[idx].as_str() {
            "--locals" => {
                idx += 1;
                locals_path = args.get(idx).map(PathBuf::from);
            }
            "--assign" => {
                idx += 1;
                let value = args
                    .get(idx)
                    .ok_or_else(|| "builtin worker missing --assign value".to_string())?;
                let (name, value) = parse_assignment(value)
                    .ok_or_else(|| "builtin worker --assign expects NAME=VALUE".to_string())?;
                assignments.push((name, value));
            }
            "--args" => {
                idx += 1;
                if idx < args.len() {
                    cmd_args = args[idx..].to_vec();
                }
                break;
            }
            other => return Err(format!("unknown builtin worker flag '{other}'")),
        }
        idx += 1;
    }

    let locals_path = locals_path.ok_or_else(|| "builtin worker missing --locals".to_string())?;
    let mut state =
        read_locals_file(&locals_path).map_err(|err| format!("failed to load locals: {err}"))?;
    for (name, value) in assignments {
        state.set_var(&name, value);
    }
    if cmd_args.is_empty() {
        return Err("builtin worker missing args".into());
    }
    match run_builtin(&cmd_args, &mut state)? {
        Some(_) => Ok(state.last_status),
        None => Err("builtin worker missing builtin".into()),
    }
}

#[cfg(feature = "repl")]
pub(crate) fn run_named_function(
    name: &str,
    args: &[String],
    state: &mut ShellState,
) -> Result<Option<RunResult>, String> {
    let Some(func) = state.functions.get(name).cloned() else {
        return Ok(None);
    };
    let mut call_args = Vec::with_capacity(args.len() + 1);
    call_args.push(name.to_string());
    call_args.extend(args.iter().cloned());
    let result = run_function(&call_args, func, state)?;
    Ok(Some(result))
}

fn unindent_block_lines_by(lines: &[String], tabs: usize) -> Vec<String> {
    lines
        .iter()
        .map(|line| {
            let mut rest = line.as_str();
            for _ in 0..tabs {
                if let Some(next) = rest.strip_prefix('\t') {
                    rest = next;
                } else {
                    break;
                }
            }
            rest.to_string()
        })
        .collect()
}

fn is_builtin(name: &str) -> bool {
    matches!(
        name,
        "cd" | "alias"
            | "complete"
            | "unalias"
            | "set"
            | "export"
            | "unset"
            | "local"
            | "return"
            | "exit"
            | "builtin"
            | "source"
            | "eval"
            | "refresh-repl"
            | "break"
            | "continue"
    )
}

fn unset_var(state: &mut ShellState, name: &str) {
    for frame in state.locals_stack.iter_mut().rev() {
        if frame.remove(name).is_some() {
            return;
        }
    }
    state.vars.remove(name);
    unsafe {
        env::remove_var(name);
    }
}

fn run_builtin(args: &[String], state: &mut ShellState) -> Result<Option<RunResult>, String> {
    let log_path = state.options.debug_log_path.clone();
    let cmd_text = format_command(args);
    debug_log_run(log_path.as_deref(), &cmd_text);
    let result = run_builtin_inner(args, state);
    if let Ok(Some(result)) = &result {
        let status = match result {
            RunResult::Return(code) => *code,
            RunResult::Exit | RunResult::Success(_) | RunResult::Break | RunResult::Continue => {
                state.last_status
            }
        };
        debug_log_exit(log_path.as_deref(), &cmd_text, status);
    }
    result
}

fn run_builtin_inner(args: &[String], state: &mut ShellState) -> Result<Option<RunResult>, String> {
    let name = args.first().map(String::as_str).unwrap_or("");
    match name {
        "cd" => {
            if args.len() > 2 {
                return Err("cd: too many arguments".into());
            }
            let target = if args.len() == 1 {
                env::var("HOME").map_err(|_| "cd: HOME not set".to_string())?
            } else {
                args[1].clone()
            };
            env::set_current_dir(&target)
                .map_err(|err| format!("cd: failed to change directory to '{target}': {err}"))?;
            let cwd = env::current_dir()
                .map_err(|err| format!("cd: failed to read current directory: {err}"))?;
            let _ = cwd;
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "export" => {
            if args.len() == 1 {
                return Err("export: missing arguments".into());
            }
            for item in &args[1..] {
                if let Some((name, value)) = parse_assignment(item) {
                    state.set_var(&name, value.clone());
                    unsafe {
                        env::set_var(&name, value);
                    }
                    continue;
                }
                if !is_valid_var_name(item) {
                    return Err(format!("export: invalid name '{item}'"));
                }
                let value = lookup_var(state, item);
                state.set_var(item, value.clone());
                unsafe {
                    env::set_var(item, value);
                }
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "unset" => {
            if args.len() == 1 {
                return Err("unset: missing arguments".into());
            }
            for item in &args[1..] {
                if !is_valid_var_name(item) {
                    return Err(format!("unset: invalid name '{item}'"));
                }
                unset_var(state, item);
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "exit" => {
            if args.len() > 2 {
                return Err("exit: too many arguments".into());
            }
            let code = if args.len() == 2 {
                args[1]
                    .parse::<i32>()
                    .map_err(|_| "exit: status must be an integer".to_string())?
            } else {
                state.last_status
            };
            state.last_status = code;
            Ok(Some(RunResult::Exit))
        }
        "break" => {
            if args.len() != 1 {
                return Err("break: too many arguments".into());
            }
            state.last_status = 0;
            Ok(Some(RunResult::Break))
        }
        "continue" => {
            if args.len() != 1 {
                return Err("continue: too many arguments".into());
            }
            state.last_status = 0;
            Ok(Some(RunResult::Continue))
        }
        "local" => {
            if args.len() != 2 {
                return Err("local: expected NAME or NAME=VALUE".into());
            }
            let item = &args[1];
            if let Some((name, value)) = parse_assignment(item) {
                state.set_local_var(&name, value)?;
            } else {
                if !is_valid_var_name(item) {
                    return Err(format!("local: invalid name '{item}'"));
                }
                state.set_local_var(item, String::new())?;
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "alias" => run_alias_builtin_expanded(args, state),
        "complete" => run_complete_builtin_expanded(args, state),
        "unalias" => {
            if args.len() != 2 {
                return Err("unalias: expected exactly one name".into());
            }
            let alias_name = &args[1];
            if !state.remove_alias(alias_name) {
                return Err(format!("unalias: no such alias '{alias_name}'"));
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "set" => {
            if args.len() < 3 {
                return Err("set: expected KEY VALUE".into());
            }
            let key = &args[1];
            match key.as_str() {
                "execution.exit_on_error" => {
                    if args.len() != 3 {
                        return Err("set: execution.exit_on_error expects a value".into());
                    }
                    state.options.exit_on_error = match args[2].as_str() {
                        "true" => true,
                        "false" => false,
                        _ => {
                            return Err(
                                "set: execution.exit_on_error expects 'true' or 'false'".into()
                            );
                        }
                    };
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "aliases.recursive" => {
                    if args.len() != 3 {
                        return Err("set: aliases.recursive expects a value".into());
                    }
                    let value = &args[2];
                    let enabled = match value.as_str() {
                        "true" => true,
                        "false" => false,
                        _ => return Err("set: aliases.recursive expects 'true' or 'false'".into()),
                    };
                    state.options.aliases_recursive = enabled;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "subshells.trim_newline" => {
                    if args.len() != 3 {
                        return Err("set: subshells.trim_newline expects a value".into());
                    }
                    let value = &args[2];
                    let enabled = match value.as_str() {
                        "true" => true,
                        "false" => false,
                        _ => {
                            return Err(
                                "set: subshells.trim_newline expects 'true' or 'false'".into()
                            );
                        }
                    };
                    state.options.subshells_trim_newline = enabled;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "expansions.characters" => {
                    if args.len() != 4 {
                        return Err("set: expansions.characters expects CHARS on|off".into());
                    }
                    let chars = &args[2];
                    let enabled = match args[3].as_str() {
                        "on" => true,
                        "off" => false,
                        _ => return Err("set: expansions.characters expects 'on' or 'off'".into()),
                    };
                    for ch in chars.chars() {
                        if enabled {
                            state.options.expansions_chars.insert(ch);
                        } else {
                            state.options.expansions_chars.remove(&ch);
                        }
                    }
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "expansions.handler" => {
                    if args.len() < 3 {
                        return Err("set: expansions.handler expects a command".into());
                    }
                    state.options.expansions_handler = args[2..].to_vec();
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "debug.log" => {
                    if args.len() != 3 {
                        return Err("set: debug.log expects PATH or 'off'".into());
                    }
                    let value = args[2].as_str();
                    if value == "off" {
                        state.options.debug_log_path = None;
                    } else {
                        state.options.debug_log_path = Some(value.to_string());
                    }
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.mode" => {
                    if args.len() != 3 {
                        return Err("set: repl.mode expects vi|emacs".into());
                    }
                    let mode = args[2].as_str();
                    match mode {
                        "vi" => {
                            state.repl.vi_mode = true;
                            state.repl.bracketed_paste = false;
                        }
                        "emacs" => {
                            state.repl.vi_mode = false;
                            state.repl.bracketed_paste = true;
                        }
                        _ => return Err("set: repl.mode expects vi|emacs".into()),
                    }
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.bracketed_paste" => {
                    if args.len() != 3 {
                        return Err("set: repl.bracketed_paste expects on|off".into());
                    }
                    let value = args[2].as_str();
                    match value {
                        "on" => state.repl.bracketed_paste = true,
                        "off" => state.repl.bracketed_paste = false,
                        _ => return Err("set: repl.bracketed_paste expects on|off".into()),
                    }
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.history.file" => {
                    if args.len() != 3 {
                        return Err("set: repl.history.file expects PATH or 'default'".into());
                    }
                    if args[2] == "default" {
                        state.repl.history_file = None;
                    } else {
                        state.repl.history_file = Some(args[2].clone());
                    }
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.completion.mode" => {
                    if args.len() != 3 {
                        return Err("set: repl.completion.mode expects fzf|list|off".into());
                    }
                    state.repl.completion_mode = match args[2].as_str() {
                        "fzf" => crate::state::ReplCompletionMode::Fzf,
                        "list" => crate::state::ReplCompletionMode::List,
                        "off" => crate::state::ReplCompletionMode::Off,
                        _ => return Err("set: repl.completion.mode expects fzf|list|off".into()),
                    };
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.prompt.command" => {
                    if args.len() < 3 {
                        return Err("set: repl.prompt.command expects a value".into());
                    }
                    if args.len() == 3 && args[2] == "off" {
                        state.repl.prompt_command = None;
                    } else {
                        state.repl.prompt_command = Some(args[2..].join(" "));
                    }
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                "repl.bind" => {
                    if args.len() < 4 {
                        return Err("set: repl.bind expects KEY ACTION".into());
                    }
                    let key = args[2].clone();
                    let action = args[3..].join(" ");
                    if action == "off" {
                        state.repl.bindings.retain(|binding| binding.key != key);
                    } else {
                        if let Some(existing) = state
                            .repl
                            .bindings
                            .iter_mut()
                            .find(|binding| binding.key == key)
                        {
                            existing.action = action;
                        } else {
                            state
                                .repl
                                .bindings
                                .push(crate::state::ReplBinding { key, action });
                        }
                    }
                    state.repl.generation += 1;
                    state.last_status = 0;
                    Ok(Some(RunResult::Success(true)))
                }
                _ => Err(format!("set: unknown option '{key}'")),
            }
        }
        "eval" => {
            if args.len() != 2 {
                return Err("eval: expected a single argument".into());
            }
            let mut ctx = ScriptContext {
                lines: vec![args[1].clone()],
                state,
            };
            match ctx.execute_with_exit()? {
                FlowControl::Exit => return Ok(Some(RunResult::Exit)),
                FlowControl::Return(code) => return Ok(Some(RunResult::Return(code))),
                FlowControl::Break => return Ok(Some(RunResult::Break)),
                FlowControl::Continue => return Ok(Some(RunResult::Continue)),
                FlowControl::None => {}
            }
            Ok(Some(RunResult::Success(true)))
        }
        "source" => {
            if args.len() < 2 {
                return Err("source: expected a path".into());
            }
            let path = &args[1];
            let saved_positional = state.positional.clone();
            state.positional = args[2..].to_vec();
            let result = source_file(Path::new(path), state);
            state.positional = saved_positional;
            match result {
                Ok(FlowControl::None) => Ok(Some(RunResult::Success(state.last_status == 0))),
                Ok(FlowControl::Exit) => Ok(Some(RunResult::Exit)),
                Ok(FlowControl::Return(code)) => Ok(Some(RunResult::Return(code))),
                Ok(FlowControl::Break) => Ok(Some(RunResult::Break)),
                Ok(FlowControl::Continue) => Ok(Some(RunResult::Continue)),
                Err(err) => Err(format!("source: failed to read '{path}': {err}")),
            }
        }
        "builtin" => {
            if args.len() < 2 {
                return Err("builtin: expected a command name".into());
            }
            let target = &args[1];
            if target == "builtin" {
                return Err("builtin: nested builtin is not allowed".into());
            }
            let mut inner = Vec::with_capacity(args.len() - 1);
            inner.push(target.clone());
            inner.extend_from_slice(&args[2..]);
            match run_builtin(&inner, state)? {
                Some(result) => Ok(Some(result)),
                None => Err(format!("builtin: unknown builtin '{target}'")),
            }
        }
        "refresh-repl" => {
            if !state.interactive {
                return Err("refresh-repl: only supported in repl".into());
            }
            #[cfg(feature = "repl")]
            {
                refresh_repl_inner(state, "refreshed repl")?;
                Ok(Some(RunResult::Success(true)))
            }
            #[cfg(not(feature = "repl"))]
            {
                Err("refresh-repl: repl support not available".into())
            }
        }
        "return" => {
            if state.locals_stack.is_empty() {
                return Err("return: not in function".into());
            }
            if args.len() > 2 {
                return Err("return: too many arguments".into());
            }
            let code = if args.len() == 2 {
                args[1]
                    .parse::<i32>()
                    .map_err(|_| "return: status must be an integer".to_string())?
            } else {
                state.last_status
            };
            state.last_status = code;
            Ok(Some(RunResult::Return(code)))
        }
        _ => Ok(None),
    }
}

fn run_alias_builtin_expanded(
    args: &[String],
    state: &mut ShellState,
) -> Result<Option<RunResult>, String> {
    if args.len() == 1 {
        for (name, value) in state.aliases.iter() {
            if value.global {
                println!("alias -g {name} {}", value.value);
            } else {
                println!("alias {name} {}", value.value);
            }
        }
        state.last_status = 0;
        return Ok(Some(RunResult::Success(true)));
    }
    let mut arg_idx = 1;
    let mut global = false;
    if args.get(arg_idx).map(String::as_str) == Some("-g") {
        global = true;
        arg_idx += 1;
    }
    if args.len() <= arg_idx {
        return Err("alias: missing name".into());
    }
    let alias_name = &args[arg_idx];
    if !is_valid_alias_name(alias_name) {
        return Err(format!("alias: invalid name '{alias_name}'"));
    }
    if args.len() == arg_idx + 1 {
        let alias = match state.aliases.get(alias_name) {
            Some(alias) => alias,
            None => return Err(format!("alias: no such alias '{alias_name}'")),
        };
        if global && !alias.global {
            return Err(format!("alias: no such alias '{alias_name}'"));
        }
        if alias.global {
            println!("alias -g {alias_name} {}", alias.value);
        } else {
            println!("alias {alias_name} {}", alias.value);
        }
        state.last_status = 0;
        return Ok(Some(RunResult::Success(true)));
    }
    if args.len() <= arg_idx + 1 {
        return Err("alias: missing value".into());
    }
    let value = args[arg_idx + 1..].join(" ");
    state.set_alias(alias_name, value, global);
    state.last_status = 0;
    Ok(Some(RunResult::Success(true)))
}

fn run_complete_builtin_expanded(
    args: &[String],
    state: &mut ShellState,
) -> Result<Option<RunResult>, String> {
    if args.len() < 2 {
        return Err("complete: expected add|list|remove".into());
    }

    match args[1].as_str() {
        "add" => {
            if args.len() < 5 {
                return Err("complete add: expected --exec PROGRAM MATCH...".into());
            }
            if args[2] != "--exec" {
                return Err("complete add: expected --exec PROGRAM MATCH...".into());
            }
            let program = args[3].clone();
            let match_args = args[4..].to_vec();
            if match_args.is_empty() {
                return Err("complete add: expected at least one MATCH argument".into());
            }

            let rule = CompletionRule {
                program,
                match_args,
            };
            if let Some(existing) = state
                .repl
                .completion_rules
                .iter_mut()
                .find(|existing| existing.match_args == rule.match_args)
            {
                *existing = rule;
            } else {
                state.repl.completion_rules.push(rule);
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "list" => {
            if args.len() != 2 {
                return Err("complete list: too many arguments".into());
            }
            for rule in state.repl.completion_rules.iter() {
                let mut command = vec![
                    "complete".to_string(),
                    "add".to_string(),
                    "--exec".to_string(),
                    rule.program.clone(),
                ];
                command.extend(rule.match_args.iter().cloned());
                println!("{}", format_command(&command));
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        "remove" => {
            if args.len() < 3 {
                return Err("complete remove: expected MATCH...".into());
            }
            let match_args = &args[2..];
            let len_before = state.repl.completion_rules.len();
            state
                .repl
                .completion_rules
                .retain(|rule| rule.match_args != match_args);
            if state.repl.completion_rules.len() == len_before {
                return Err(format!(
                    "complete remove: no completion rule for {}",
                    format_command(match_args)
                ));
            }
            state.last_status = 0;
            Ok(Some(RunResult::Success(true)))
        }
        other => Err(format!("complete: unknown subcommand '{other}'")),
    }
}

fn build_pipeline_stages_from_segments(
    segments: &[String],
    state: &mut ShellState,
) -> Result<Vec<PipelineStage>, String> {
    let mut stages = Vec::new();

    for segment in segments {
        let trimmed = segment.trim();
        if trimmed.is_empty() {
            return Err("empty command in pipeline".into());
        }

        let brace = parse_brace_block(trimmed);
        match brace {
            BraceParse::Inline { head, body, tail } if head.trim().is_empty() => {
                if let Some(tail) = tail {
                    return Err(format!("unexpected trailing text after block: {tail}"));
                }
                stages.push(PipelineStage::Block(InlineBlock {
                    block: body,
                    redirs: Redirections::default(),
                }));
                continue;
            }
            BraceParse::Open { head, .. } if head.trim().is_empty() => {
                return Err("inline block missing '}' in pipeline".into());
            }
            _ => {}
        }

        let tokens = parse_args(trimmed)?;
        let tokens = apply_alias(tokens, state)?;
        let segment_line = tokens.join(" ");
        if let Some(stage) = foreach_stage_from_line(&segment_line)? {
            stages.push(stage);
            continue;
        }

        let expanded = expand_tokens_with_meta(tokens, state)?;
        let words: Vec<WordToken> = expanded
            .into_iter()
            .map(|token| WordToken {
                value: token.value,
                protected: token.protected,
            })
            .collect();
        let expanded_line = words
            .iter()
            .map(|token| token.value.as_str())
            .collect::<Vec<_>>()
            .join(" ");
        if let Some(stage) = foreach_stage_from_line(&expanded_line)? {
            stages.push(stage);
            continue;
        }
        let raw_values: Vec<String> = words.iter().map(|t| t.value.clone()).collect();
        let (assignments, remaining) = split_assignments(&raw_values);
        let assignments_len = assignments.len();
        if remaining.is_empty() {
            return Err("empty command in pipeline".into());
        }
        let remaining_tokens: Vec<WordToken> = words.into_iter().skip(assignments_len).collect();
        let (args, redirs) = parse_redirections(remaining_tokens)?;
        if args.is_empty() {
            return Err("empty command in pipeline".into());
        }
        if is_builtin(&args[0]) {
            if matches!(args[0].as_str(), "break" | "continue") {
                return Err(format!("{} not allowed in pipeline", args[0]));
            }
            stages.push(PipelineStage::Builtin {
                args,
                redirs,
                assignments,
            });
            continue;
        }
        if state.functions.contains_key(&args[0]) {
            for (name, value) in assignments {
                state.set_var(&name, value);
            }
            stages.push(PipelineStage::Function(FunctionCall {
                name: args[0].clone(),
                args: args[1..].to_vec(),
                redirs,
            }));
            continue;
        }
        stages.push(PipelineStage::External(CommandSpec {
            args,
            redirs,
            env_overrides: assignments,
        }));
    }

    Ok(stages)
}

struct PipelineResult {
    success: bool,
    last_signal: Option<i32>,
}

fn run_pipeline(
    commands: Vec<CommandSpec>,
    state: &mut ShellState,
) -> Result<PipelineResult, String> {
    let mut children = Vec::new();
    let mut prev_read: Option<File> = None;
    let capture_output = capture_output_enabled(state);
    let mut capture_read: Option<File> = None;
    let mut pipeline_pgrp: Option<libc::pid_t> = None;
    let mut fg_guard: Option<ForegroundGuard> = None;
    let job_control = io::stdin().is_terminal();
    let log_path = state.options.debug_log_path.clone();

    let mut child_count = 0usize;
    for (idx, spec) in commands.iter().enumerate() {
        let is_last = idx + 1 == commands.len();
        let mut cmd = Command::new(&spec.args[0]);
        if spec.args.len() > 1 {
            cmd.args(&spec.args[1..]);
        }
        for (key, value) in spec.env_overrides.iter() {
            cmd.env(key, value);
        }
        let cmd_text = format_command(&spec.args);
        debug_log_run(log_path.as_deref(), &cmd_text);

        if let Some(input_path) = &spec.redirs.stdin {
            let file = open_input_file(input_path)?;
            cmd.stdin(Stdio::from(file));
            prev_read = None;
        } else if let Some(prev) = prev_read.take() {
            cmd.stdin(Stdio::from(prev));
        }

        let (next_read, stdout_write) = if !is_last {
            let (read, write) = create_pipe()?;
            (Some(read), Some(write))
        } else if capture_output {
            let (read, write) = create_pipe()?;
            capture_read = Some(read);
            (None, Some(write))
        } else {
            (None, None)
        };

        let stdout_target = spec.redirs.stdout.as_ref();
        let stderr_target = spec.redirs.stderr.as_ref();
        let stdout_uses_original = matches!(stdout_target, None)
            || matches!(stdout_target, Some(redir) if matches!(redir.target, OutputTarget::Stdout));
        let stderr_uses_original =
            matches!(stderr_target, Some(redir) if matches!(redir.target, OutputTarget::Stdout));

        let original_stdout = if stdout_uses_original || stderr_uses_original {
            stdout_write.as_ref()
        } else {
            None
        };

        let mut stdout_set = false;
        let mut stderr_set = false;

        if let (Some(stdout_redir), Some(stderr_redir)) = (stdout_target, stderr_target) {
            if let (OutputTarget::File(stdout_path), OutputTarget::File(stderr_path)) =
                (&stdout_redir.target, &stderr_redir.target)
            {
                if stdout_path == stderr_path && stdout_redir.append == stderr_redir.append {
                    let file = open_output_file(stdout_path, stdout_redir.append)?;
                    let err_file = file.try_clone().map_err(|err| {
                        format!("failed to clone output file '{stdout_path}': {err}")
                    })?;
                    cmd.stdout(Stdio::from(file));
                    cmd.stderr(Stdio::from(err_file));
                    stdout_set = true;
                    stderr_set = true;
                }
            }
        }

        if !stdout_set {
            if let Some(redir) = stdout_target {
                let stdio = build_output_stdio(&redir.target, redir.append, original_stdout)?;
                cmd.stdout(stdio);
            } else if let Some(file) = original_stdout {
                cmd.stdout(Stdio::from(
                    file.try_clone()
                        .map_err(|err| format!("failed to clone stdout pipe: {err}"))?,
                ));
            }
        }

        if !stderr_set {
            if let Some(redir) = stderr_target {
                let stdio = build_output_stdio(&redir.target, redir.append, original_stdout)?;
                cmd.stderr(stdio);
            }
        }

        configure_process_group(&mut cmd, pipeline_pgrp, job_control);
        let child = match cmd.spawn() {
            Ok(child) => Some(child),
            Err(err) => {
                report_exec_error(&spec.args[0], &err);
                prev_read = None;
                None
            }
        };

        drop(stdout_write);
        if let Some(read) = next_read {
            prev_read = Some(read);
        }

        if let Some(child) = child {
            let child_pid = child.id() as libc::pid_t;
            if job_control {
                let desired_pgrp = *pipeline_pgrp.get_or_insert(child_pid);
                let _ = unsafe { libc::setpgid(child_pid, desired_pgrp) };
                if fg_guard.is_none() {
                    fg_guard = ForegroundGuard::new(desired_pgrp);
                }
            }
            child_count += 1;
            children.push((cmd_text, child));
        }
    }

    if capture_output {
        let last_byte = if let Some(mut stdout) = capture_read {
            stream_reader_stdout(&mut stdout).map_err(|err| err.to_string())?
        } else {
            None
        };
        update_last_output(state, last_byte);
    } else if state.interactive {
        state.last_output_newline = true;
        state.needs_cursor_check = true;
    }

    let mut last_success = true;
    let mut last_status = if child_count == 0 { 127 } else { 0 };
    let mut last_signal = None;
    for (idx, (name, mut child)) in children.into_iter().enumerate() {
        let status = child
            .wait()
            .map_err(|err| format!("failed to wait for '{}': {err}", name))?;
        let code = exit_status_code(&status);
        debug_log_exit(log_path.as_deref(), &name, code);
        if idx + 1 == commands.len() {
            last_success = status.success();
            last_status = code;
            last_signal = status.signal();
        }
    }
    state.last_status = last_status;

    Ok(PipelineResult {
        success: last_success,
        last_signal,
    })
}

enum PipelineStage {
    External(CommandSpec),
    Function(FunctionCall),
    Block(InlineBlock),
    Builtin {
        args: Vec<String>,
        redirs: Redirections,
        assignments: Vec<(String, String)>,
    },
    Foreach {
        var: String,
        block: String,
        inline: bool,
    },
}

fn foreach_stage_from_line(segment_line: &str) -> Result<Option<PipelineStage>, String> {
    if !segment_line.starts_with("foreach ") {
        return Ok(None);
    }
    let brace = parse_brace_block(segment_line);
    let (head, brace_block, brace_open, brace_tail) = match brace {
        BraceParse::Inline { head, body, tail } => (head, Some(body), false, tail),
        BraceParse::Open { head, tail } => (head, None, true, Some(tail)),
        BraceParse::None { head } => (head, None, false, None),
    };
    let args = parse_args(&head)?;
    if args.len() != 2 || args[0] != "foreach" {
        return Ok(None);
    }
    if brace_open {
        return Err("foreach blocks in pipeline tails must use inline braces".into());
    }
    if let Some(tail) = brace_tail {
        return Err(format!(
            "unexpected trailing text after foreach block: {tail}"
        ));
    }
    let Some(block) = brace_block else {
        return Err("foreach block missing braces in pipeline tail".into());
    };
    Ok(Some(PipelineStage::Foreach {
        var: args[1].clone(),
        block,
        inline: true,
    }))
}

fn run_pipeline_stages(
    stages: Vec<PipelineStage>,
    state: &mut ShellState,
) -> Result<PipelineResult, String> {
    if stages.is_empty() {
        return Ok(PipelineResult {
            success: true,
            last_signal: None,
        });
    }

    let worker_needed = stages.iter().any(|stage| {
        matches!(
            stage,
            PipelineStage::Foreach { .. }
                | PipelineStage::Builtin { .. }
                | PipelineStage::Function(_)
                | PipelineStage::Block(_)
        )
    });
    let (locals_path, locals_guard) = if worker_needed {
        let (path, guard) =
            write_locals_file(state).map_err(|err| format!("failed to write locals: {err}"))?;
        (Some(path), Some(guard))
    } else {
        (None, None)
    };

    let mut block_guards = Vec::new();
    let mut children: Vec<(String, Option<String>, std::process::Child)> = Vec::new();
    let mut prev_read: Option<File> = None;
    let capture_output = capture_output_enabled(state);
    let mut capture_read: Option<File> = None;
    let mut pipeline_pgrp: Option<libc::pid_t> = None;
    let mut fg_guard: Option<ForegroundGuard> = None;
    let job_control = io::stdin().is_terminal();
    let log_path = state.options.debug_log_path.clone();

    for (idx, stage) in stages.iter().enumerate() {
        let is_last = idx + 1 == stages.len();
        let (mut cmd, redirs, name, log_name) = match stage {
            PipelineStage::External(spec) => {
                let mut cmd = Command::new(&spec.args[0]);
                if spec.args.len() > 1 {
                    cmd.args(&spec.args[1..]);
                }
                for (key, value) in spec.env_overrides.iter() {
                    cmd.env(key, value);
                }
                let cmd_text = format_command(&spec.args);
                debug_log_run(log_path.as_deref(), &cmd_text);
                (
                    cmd,
                    spec.redirs.clone(),
                    spec.args[0].clone(),
                    Some(cmd_text),
                )
            }
            PipelineStage::Builtin {
                args,
                redirs,
                assignments,
            } => {
                let locals = locals_path
                    .as_ref()
                    .ok_or_else(|| "missing locals path for builtin".to_string())?;
                let mut cmd = build_self_command();
                cmd.arg("--builtin-worker").arg("--locals").arg(locals);
                for (name, value) in assignments.iter() {
                    cmd.arg("--assign").arg(format!("{name}={value}"));
                }
                cmd.arg("--args").args(args);
                (cmd, redirs.clone(), args[0].clone(), None)
            }
            PipelineStage::Function(spec) => {
                let locals = locals_path
                    .as_ref()
                    .ok_or_else(|| "missing locals path for function".to_string())?;
                let mut cmd = build_self_command();
                cmd.arg("--function-worker")
                    .arg("--locals")
                    .arg(locals)
                    .arg("--name")
                    .arg(&spec.name)
                    .arg("--args")
                    .args(&spec.args);
                (cmd, spec.redirs.clone(), spec.name.clone(), None)
            }
            PipelineStage::Block(spec) => {
                let locals = locals_path
                    .as_ref()
                    .ok_or_else(|| "missing locals path for block".to_string())?;
                let (block_path, guard) = write_block_file(&spec.block)
                    .map_err(|err| format!("failed to write pipeline block: {err}"))?;
                block_guards.push(guard);
                let mut cmd = build_self_command();
                cmd.arg("--block-worker")
                    .arg("--block")
                    .arg(block_path)
                    .arg("--locals")
                    .arg(locals);
                (cmd, spec.redirs.clone(), "block".to_string(), None)
            }
            PipelineStage::Foreach { var, block, inline } => {
                let locals = locals_path
                    .as_ref()
                    .ok_or_else(|| "missing locals path for foreach".to_string())?;
                let (block_path, guard) = write_block_file(block)
                    .map_err(|err| format!("failed to write foreach block: {err}"))?;
                block_guards.push(guard);
                let mut cmd = build_self_command();
                cmd.arg("--foreach-worker")
                    .arg("--var")
                    .arg(var)
                    .arg("--block")
                    .arg(block_path)
                    .arg("--locals")
                    .arg(locals);
                if *inline {
                    cmd.arg("--inline");
                }
                (cmd, Redirections::default(), "foreach".to_string(), None)
            }
        };

        if let Some(input_path) = &redirs.stdin {
            let file = open_input_file(input_path)?;
            cmd.stdin(Stdio::from(file));
            prev_read = None;
        } else if let Some(prev) = prev_read.take() {
            cmd.stdin(Stdio::from(prev));
        }

        let (next_read, stdout_write) = if !is_last {
            let (read, write) = create_pipe()?;
            (Some(read), Some(write))
        } else if capture_output {
            let (read, write) = create_pipe()?;
            capture_read = Some(read);
            (None, Some(write))
        } else {
            (None, None)
        };

        let stdout_target = redirs.stdout.as_ref();
        let stderr_target = redirs.stderr.as_ref();
        let stdout_uses_original = matches!(stdout_target, None)
            || matches!(stdout_target, Some(redir) if matches!(redir.target, OutputTarget::Stdout));
        let stderr_uses_original =
            matches!(stderr_target, Some(redir) if matches!(redir.target, OutputTarget::Stdout));

        let original_stdout = if stdout_uses_original || stderr_uses_original {
            stdout_write.as_ref()
        } else {
            None
        };

        let mut stdout_set = false;
        let mut stderr_set = false;

        if let (Some(stdout_redir), Some(stderr_redir)) = (stdout_target, stderr_target) {
            if let (OutputTarget::File(stdout_path), OutputTarget::File(stderr_path)) =
                (&stdout_redir.target, &stderr_redir.target)
            {
                if stdout_path == stderr_path && stdout_redir.append == stderr_redir.append {
                    let file = open_output_file(stdout_path, stdout_redir.append)?;
                    let err_file = file.try_clone().map_err(|err| {
                        format!("failed to clone output file '{stdout_path}': {err}")
                    })?;
                    cmd.stdout(Stdio::from(file));
                    cmd.stderr(Stdio::from(err_file));
                    stdout_set = true;
                    stderr_set = true;
                }
            }
        }

        if !stdout_set {
            if let Some(redir) = stdout_target {
                let stdio = build_output_stdio(&redir.target, redir.append, original_stdout)?;
                cmd.stdout(stdio);
            } else if let Some(file) = original_stdout {
                cmd.stdout(Stdio::from(
                    file.try_clone()
                        .map_err(|err| format!("failed to clone stdout pipe: {err}"))?,
                ));
            }
        }

        if !stderr_set {
            if let Some(redir) = stderr_target {
                let stdio = build_output_stdio(&redir.target, redir.append, original_stdout)?;
                cmd.stderr(stdio);
            }
        }

        configure_process_group(&mut cmd, pipeline_pgrp, job_control);
        let child = match cmd.spawn() {
            Ok(child) => Some(child),
            Err(err) => {
                report_exec_error(&name, &err);
                prev_read = None;
                None
            }
        };

        drop(stdout_write);
        if let Some(read) = next_read {
            prev_read = Some(read);
        }

        if let Some(child) = child {
            let child_pid = child.id() as libc::pid_t;
            if job_control {
                let desired_pgrp = *pipeline_pgrp.get_or_insert(child_pid);
                let _ = unsafe { libc::setpgid(child_pid, desired_pgrp) };
                if fg_guard.is_none() {
                    fg_guard = ForegroundGuard::new(desired_pgrp);
                }
            }
            children.push((name, log_name, child));
        }
    }

    if capture_output {
        let last_byte = if let Some(mut stdout) = capture_read {
            stream_reader_stdout(&mut stdout).map_err(|err| err.to_string())?
        } else {
            None
        };
        update_last_output(state, last_byte);
    } else if state.interactive {
        state.last_output_newline = true;
        state.needs_cursor_check = true;
    }

    let mut last_success = true;
    let mut last_status = if children.is_empty() { 127 } else { 0 };
    let mut last_signal = None;
    for (idx, (name, log_name, mut child)) in children.into_iter().enumerate() {
        let status = child
            .wait()
            .map_err(|err| format!("failed to wait for '{}': {err}", name))?;
        if let Some(cmd_text) = log_name.as_ref() {
            let code = exit_status_code(&status);
            debug_log_exit(log_path.as_deref(), cmd_text, code);
        }
        if idx + 1 == stages.len() {
            last_success = status.success();
            last_status = exit_status_code(&status);
            last_signal = status.signal();
        }
    }

    drop(block_guards);
    drop(locals_guard);

    state.last_status = last_status;
    Ok(PipelineResult {
        success: last_success,
        last_signal,
    })
}

struct ForegroundGuard {
    tty_fd: i32,
    shell_pgrp: libc::pid_t,
}

impl ForegroundGuard {
    fn new(pgrp: libc::pid_t) -> Option<Self> {
        if pgrp <= 0 || !io::stdin().is_terminal() {
            return None;
        }
        let tty_fd = libc::STDIN_FILENO;
        let shell_pgrp = unsafe { libc::tcgetpgrp(tty_fd) };
        if shell_pgrp < 0 {
            return None;
        }
        let self_pgrp = unsafe { libc::getpgrp() };
        if self_pgrp != shell_pgrp {
            return None;
        }
        let _sig_guard = SignalGuard::ignore(libc::SIGTTOU)?;
        if unsafe { libc::tcsetpgrp(tty_fd, pgrp) } != 0 {
            return None;
        }
        Some(Self { tty_fd, shell_pgrp })
    }
}

impl Drop for ForegroundGuard {
    fn drop(&mut self) {
        let _sig_guard = SignalGuard::ignore(libc::SIGTTOU);
        let _ = unsafe { libc::tcsetpgrp(self.tty_fd, self.shell_pgrp) };
    }
}

struct SignalGuard {
    signal: i32,
    previous: libc::sighandler_t,
}

impl SignalGuard {
    fn ignore(signal: i32) -> Option<Self> {
        let previous = unsafe { libc::signal(signal, libc::SIG_IGN) };
        if previous == libc::SIG_ERR {
            return None;
        }
        Some(Self { signal, previous })
    }
}

impl Drop for SignalGuard {
    fn drop(&mut self) {
        let _ = unsafe { libc::signal(self.signal, self.previous) };
    }
}

fn configure_process_group(cmd: &mut Command, pgrp: Option<libc::pid_t>, job_control: bool) {
    if !job_control {
        return;
    }
    unsafe {
        cmd.pre_exec(move || {
            let target = pgrp.unwrap_or(0);
            let _ = libc::setpgid(0, target);
            reset_signal_handlers();
            Ok(())
        });
    }
}

fn with_redirections<T>(
    redirs: &Redirections,
    f: impl FnOnce() -> Result<T, String>,
) -> Result<T, String> {
    if redirs.stdin.is_none() && redirs.stdout.is_none() && redirs.stderr.is_none() {
        return f();
    }
    let _guard = RedirectionGuard::apply(redirs)?;
    f()
}

struct RedirectionGuard {
    stdin_fd: i32,
    stdout_fd: i32,
    stderr_fd: i32,
}

impl RedirectionGuard {
    fn apply(redirs: &Redirections) -> Result<Self, String> {
        let stdin_fd = dup_fd(libc::STDIN_FILENO)?;
        let stdout_fd = dup_fd(libc::STDOUT_FILENO)?;
        let stderr_fd = dup_fd(libc::STDERR_FILENO)?;

        if let Some(path) = &redirs.stdin {
            let file = open_input_file(path)?;
            dup2_fd(file.as_raw_fd(), libc::STDIN_FILENO)?;
        }

        if let Some(redir) = &redirs.stdout {
            apply_output_dup(redir, stdout_fd, stderr_fd, libc::STDOUT_FILENO)?;
        }

        if let Some(redir) = &redirs.stderr {
            apply_output_dup(redir, stdout_fd, stderr_fd, libc::STDERR_FILENO)?;
        }

        Ok(Self {
            stdin_fd,
            stdout_fd,
            stderr_fd,
        })
    }
}

impl Drop for RedirectionGuard {
    fn drop(&mut self) {
        let _ = unsafe { libc::dup2(self.stdin_fd, libc::STDIN_FILENO) };
        let _ = unsafe { libc::dup2(self.stdout_fd, libc::STDOUT_FILENO) };
        let _ = unsafe { libc::dup2(self.stderr_fd, libc::STDERR_FILENO) };
        let _ = unsafe { libc::close(self.stdin_fd) };
        let _ = unsafe { libc::close(self.stdout_fd) };
        let _ = unsafe { libc::close(self.stderr_fd) };
    }
}

fn apply_output_dup(
    redir: &OutputRedir,
    saved_stdout: i32,
    saved_stderr: i32,
    target_fd: i32,
) -> Result<(), String> {
    match &redir.target {
        OutputTarget::Stdout => dup2_fd(saved_stdout, target_fd),
        OutputTarget::Stderr => dup2_fd(saved_stderr, target_fd),
        OutputTarget::Null => {
            let file = open_output_file("/dev/null", redir.append)?;
            dup2_fd(file.as_raw_fd(), target_fd)
        }
        OutputTarget::File(path) => {
            let file = open_output_file(path, redir.append)?;
            dup2_fd(file.as_raw_fd(), target_fd)
        }
    }
}

fn build_output_stdio(
    target: &OutputTarget,
    append: bool,
    original_stdout: Option<&File>,
) -> Result<Stdio, String> {
    match target {
        OutputTarget::File(path) => Ok(Stdio::from(open_output_file(path, append)?)),
        OutputTarget::Null => Ok(Stdio::from(open_output_file("/dev/null", append)?)),
        OutputTarget::Stdout => {
            if let Some(file) = original_stdout {
                Ok(Stdio::from(file.try_clone().map_err(|err| {
                    format!("failed to clone stdout pipe: {err}")
                })?))
            } else {
                Ok(Stdio::from(file_from_fd(libc::STDOUT_FILENO)?))
            }
        }
        OutputTarget::Stderr => Ok(Stdio::from(file_from_fd(libc::STDERR_FILENO)?)),
    }
}

fn open_output_file(path: &str, append: bool) -> Result<File, String> {
    let mut opts = OpenOptions::new();
    opts.write(true).create(true);
    if append {
        opts.append(true);
    } else {
        opts.truncate(true);
    }
    opts.open(path)
        .map_err(|err| format!("failed to open '{path}': {err}"))
}

fn open_input_file(path: &str) -> Result<File, String> {
    File::open(path).map_err(|err| format!("failed to open '{path}': {err}"))
}

fn file_from_fd(fd: i32) -> Result<File, String> {
    let duped = dup_fd(fd)?;
    Ok(unsafe { File::from_raw_fd(duped) })
}

fn create_pipe() -> Result<(File, File), String> {
    let mut fds = [0; 2];
    let result = unsafe { libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) };
    if result != 0 {
        return Err(format!(
            "failed to create pipe: {}",
            io::Error::last_os_error()
        ));
    }
    let read = unsafe { File::from_raw_fd(fds[0]) };
    let write = unsafe { File::from_raw_fd(fds[1]) };
    Ok((read, write))
}

fn dup_fd(fd: i32) -> Result<i32, String> {
    let result = unsafe { libc::dup(fd) };
    if result < 0 {
        return Err(format!(
            "failed to dup fd {fd}: {}",
            io::Error::last_os_error()
        ));
    }
    Ok(result)
}

fn dup2_fd(src: i32, dst: i32) -> Result<(), String> {
    let result = unsafe { libc::dup2(src, dst) };
    if result < 0 {
        return Err(format!(
            "failed to dup2 fd {src} -> {dst}: {}",
            io::Error::last_os_error()
        ));
    }
    Ok(())
}

fn expand_aliases_in_line(line: &str, state: &ShellState) -> Result<String, String> {
    let tokens = match raw_line_tokens(line, state) {
        Ok(tokens) => tokens,
        Err(err) if err == "operators must be separated by whitespace" => {
            return Ok(line.to_string());
        }
        Err(err) => return Err(err),
    };
    let mut out = Vec::new();
    for token in tokens {
        match token {
            OpToken::Word(word) => out.push(word.value),
            OpToken::Op(op) => out.push(match op {
                Operator::Pipe => "|".to_string(),
                Operator::And => "&&".to_string(),
                Operator::Or => "||".to_string(),
                Operator::Semi => ";".to_string(),
            }),
        }
    }
    Ok(out.join(" "))
}

pub(crate) fn execute_inline_block(
    block: &str,
    state: &mut ShellState,
) -> Result<FlowControl, String> {
    let trimmed = block.trim();
    if trimmed.is_empty() {
        return Ok(FlowControl::None);
    }
    match process_line_raw(trimmed, state) {
        FlowControl::Exit if state.options.exit_on_error => Ok(FlowControl::Exit),
        FlowControl::Exit => Err("exit not allowed in inline block".into()),
        FlowControl::Return(code) => Ok(FlowControl::Return(code)),
        FlowControl::Break => Ok(FlowControl::Break),
        FlowControl::Continue => Ok(FlowControl::Continue),
        FlowControl::None => Ok(FlowControl::None),
    }
}

pub struct ScriptContext<'a> {
    pub lines: Vec<String>,
    pub state: &'a mut ShellState,
}

struct BlockResult {
    next: usize,
    flow: FlowControl,
}

impl<'a> ScriptContext<'a> {
    pub fn execute(&mut self) -> Result<(), String> {
        let _ = self.execute_with_exit()?;
        Ok(())
    }

    pub(crate) fn execute_with_exit(&mut self) -> Result<FlowControl, String> {
        let mut idx = 0;
        while idx < self.lines.len() {
            let result = self.execute_block(idx, 0, true)?;
            idx = result.next;
            if result.flow != FlowControl::None {
                return Ok(result.flow);
            }
        }
        Ok(FlowControl::None)
    }

    fn expand_aliases_with_context(
        &self,
        line: &str,
        line_no: usize,
        raw_line: &str,
    ) -> Result<String, String> {
        expand_aliases_in_line(line, self.state)
            .map_err(|err| self.format_line_error(&err, line_no, raw_line))
    }

    fn format_line_error(&self, err: &str, line_no: usize, line: &str) -> String {
        let line = line.trim_end();
        format!("{err} on line {line_no}: {line}")
    }

    fn execute_block(
        &mut self,
        mut idx: usize,
        indent_level: usize,
        should_execute: bool,
    ) -> Result<BlockResult, String> {
        while idx < self.lines.len() {
            let line = self.lines[idx].clone();
            let (indent, content) = split_indent(&line);
            let trimmed = content.trim().to_string();

            if trimmed.is_empty() || trimmed.starts_with('#') {
                idx += 1;
                continue;
            }

            if indent < indent_level {
                break;
            }

            if indent > indent_level {
                return Err(format!("unexpected indent on line {}", idx + 1));
            }

            if trimmed == "}" {
                return Err("unexpected '}'".into());
            }

            let expanded = self.expand_aliases_with_context(&trimmed, idx + 1, &line)?;
            let use_expanded = expanded.starts_with("if ")
                || expanded.starts_with("for ")
                || expanded.starts_with("while ")
                || expanded.starts_with("def ")
                || parse_foreach_line(&expanded).is_some();
            let trimmed = if use_expanded { expanded } else { trimmed };

            if let Some(rest) = trimmed.strip_prefix("if ") {
                let brace = parse_brace_block(rest);
                let (condition, brace_block, brace_open, brace_tail, brace_inline_tail) =
                    match brace {
                        BraceParse::Inline { head, body, tail } => {
                            (head, Some(body), false, None, tail)
                        }
                        BraceParse::Open { head, tail } => (head, None, true, Some(tail), None),
                        BraceParse::None { head } => (head, None, false, None, None),
                    };
                let brace_inline_tail = brace_inline_tail;
                let run_child = if should_execute {
                    match self
                        .evaluate_condition(condition.trim())
                        .map_err(|err| self.format_line_error(&err, idx + 1, &line))?
                    {
                        RunResult::Success(success) => success,
                        RunResult::Exit => {
                            return Ok(BlockResult {
                                next: idx + 1,
                                flow: FlowControl::Exit,
                            });
                        }
                        RunResult::Return(code) => {
                            return Ok(BlockResult {
                                next: idx + 1,
                                flow: FlowControl::Return(code),
                            });
                        }
                        RunResult::Break => {
                            return Ok(BlockResult {
                                next: idx + 1,
                                flow: FlowControl::Break,
                            });
                        }
                        RunResult::Continue => {
                            return Ok(BlockResult {
                                next: idx + 1,
                                flow: FlowControl::Continue,
                            });
                        }
                    }
                } else {
                    false
                };

                if let Some(block) = brace_block {
                    if run_child {
                        match execute_inline_block(&block, self.state)? {
                            FlowControl::Return(code) => {
                                return Ok(BlockResult {
                                    next: idx + 1,
                                    flow: FlowControl::Return(code),
                                });
                            }
                            FlowControl::Break => {
                                return Ok(BlockResult {
                                    next: idx + 1,
                                    flow: FlowControl::Break,
                                });
                            }
                            FlowControl::Continue => {
                                return Ok(BlockResult {
                                    next: idx + 1,
                                    flow: FlowControl::Continue,
                                });
                            }
                            FlowControl::None => {}
                            FlowControl::Exit => {
                                return Ok(BlockResult {
                                    next: idx + 1,
                                    flow: FlowControl::Exit,
                                });
                            }
                        }
                    }
                    let (exit, next_idx, handled) = self.handle_else_chain_tail(
                        brace_inline_tail,
                        idx + 1,
                        indent_level,
                        should_execute && !run_child,
                    )?;
                    idx = next_idx;
                    if exit != FlowControl::None {
                        return Ok(BlockResult {
                            next: idx,
                            flow: exit,
                        });
                    }
                    if handled {
                        continue;
                    }
                    continue;
                }

                if brace_open {
                    let (block_lines, end_idx, tail_line) =
                        collect_brace_block(&self.lines, idx + 1, brace_tail)?;
                    let (exit, next_idx, handled) = self.handle_else_chain_tail(
                        tail_line,
                        end_idx + 1,
                        indent_level,
                        should_execute && !run_child,
                    )?;
                    if run_child {
                        let mut ctx = ScriptContext {
                            lines: block_lines,
                            state: self.state,
                        };
                        match ctx.execute_with_exit()? {
                            FlowControl::Exit => {
                                return Ok(BlockResult {
                                    next: next_idx,
                                    flow: FlowControl::Exit,
                                });
                            }
                            FlowControl::Return(code) => {
                                return Ok(BlockResult {
                                    next: next_idx,
                                    flow: FlowControl::Return(code),
                                });
                            }
                            FlowControl::Break => {
                                return Ok(BlockResult {
                                    next: next_idx,
                                    flow: FlowControl::Break,
                                });
                            }
                            FlowControl::Continue => {
                                return Ok(BlockResult {
                                    next: next_idx,
                                    flow: FlowControl::Continue,
                                });
                            }
                            FlowControl::None => {}
                        }
                    } else if handled {
                        // else/elif chain executed instead
                    }
                    idx = next_idx;
                    if exit != FlowControl::None {
                        return Ok(BlockResult {
                            next: idx,
                            flow: exit,
                        });
                    }
                    continue;
                }

                idx += 1;
                let result =
                    self.execute_block(idx, indent_level + 1, should_execute && run_child)?;
                idx = result.next;

                if result.flow != FlowControl::None {
                    return Ok(result);
                }

                let (exit, next_idx, handled) =
                    self.handle_else_chain(idx, indent_level, should_execute && !run_child)?;
                idx = next_idx;
                if exit != FlowControl::None {
                    return Ok(BlockResult {
                        next: idx,
                        flow: exit,
                    });
                }
                if handled {
                    continue;
                }
                continue;
            }

            if let Some(rest) = trimmed.strip_prefix("def ") {
                let brace = parse_brace_block(rest);
                let (head, brace_block, brace_open, brace_tail) = match brace {
                    BraceParse::Inline { head, body, tail } => (head, Some(body), false, tail),
                    BraceParse::Open { head, tail } => (head, None, true, Some(tail)),
                    BraceParse::None { head } => (head, None, false, None),
                };
                let args = parse_args(&head)
                    .map_err(|err| self.format_line_error(&err, idx + 1, &line))?;
                if args.len() != 1 {
                    return Err(format!("def expects a single name on line {}", idx + 1));
                }
                let name = &args[0];
                if !is_valid_var_name(name) {
                    return Err(format!(
                        "invalid function name '{}' on line {}",
                        name,
                        idx + 1
                    ));
                }
                if let Some(tail) = brace_tail.as_deref() {
                    if !tail.trim().is_empty() {
                        return Err(format!("unexpected trailing text after def block: {tail}"));
                    }
                }
                if let Some(block) = brace_block {
                    if should_execute {
                        self.state.functions.insert(
                            name.to_string(),
                            FunctionDef {
                                body: FunctionBody::Inline(block),
                            },
                        );
                    }
                    idx += 1;
                    continue;
                }

                if brace_open {
                    let (block_lines, end_idx, tail_line) =
                        collect_brace_block(&self.lines, idx + 1, brace_tail)?;
                    if let Some(tail) = tail_line {
                        return Err(format!("unexpected trailing text after def block: {tail}"));
                    }
                    if should_execute {
                        self.state.functions.insert(
                            name.to_string(),
                            FunctionDef {
                                body: FunctionBody::Block(block_lines),
                            },
                        );
                    }
                    idx = end_idx + 1;
                    continue;
                }

                idx += 1;
                let block_start = idx;
                let block_end = self.find_block_end(block_start, indent_level + 1);
                if should_execute {
                    let raw_lines = self.lines[block_start..block_end].to_vec();
                    let block_lines = unindent_block_lines_by(&raw_lines, indent_level + 1);
                    self.state.functions.insert(
                        name.to_string(),
                        FunctionDef {
                            body: FunctionBody::Block(block_lines),
                        },
                    );
                }
                idx = block_end;
                continue;
            }

            let brace = parse_brace_block(&trimmed);
            match brace {
                BraceParse::Inline { head, body, tail } => {
                    if head.trim().is_empty() {
                        if should_execute {
                            if let Some(tail) = tail {
                                let mut stages = Vec::new();
                                stages.push(PipelineStage::Block(InlineBlock {
                                    block: body,
                                    redirs: Redirections::default(),
                                }));
                                let mut after = Vec::new();
                                append_pipeline_tail(&mut after, &tail)?;
                                let mut after_stages =
                                    build_pipeline_stages_from_segments(&after, self.state)?;
                                stages.append(&mut after_stages);
                                let result = run_pipeline_stages(stages, self.state)?;
                                if should_exit_for_signal(
                                    self.state,
                                    result.last_signal,
                                    self.state.last_status,
                                    io::stdin().is_terminal(),
                                ) || exit_on_error(self.state)
                                {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                            } else {
                                match execute_inline_block(&body, self.state)? {
                                    FlowControl::Return(code) => {
                                        return Ok(BlockResult {
                                            next: idx + 1,
                                            flow: FlowControl::Return(code),
                                        });
                                    }
                                    FlowControl::Break => {
                                        return Ok(BlockResult {
                                            next: idx + 1,
                                            flow: FlowControl::Break,
                                        });
                                    }
                                    FlowControl::Continue => {
                                        return Ok(BlockResult {
                                            next: idx + 1,
                                            flow: FlowControl::Continue,
                                        });
                                    }
                                    FlowControl::None => {}
                                    FlowControl::Exit => {
                                        return Ok(BlockResult {
                                            next: idx + 1,
                                            flow: FlowControl::Exit,
                                        });
                                    }
                                }
                            }
                        }
                        idx += 1;
                        continue;
                    }
                }
                BraceParse::Open { head, tail } => {
                    let head_trim = head.trim_end();
                    if head_trim.is_empty() || head_trim.ends_with('|') {
                        let (block_lines, end_idx, tail_line) =
                            collect_brace_block(&self.lines, idx + 1, Some(tail))?;
                        let block = block_lines.join("\n");
                        let mut after = Vec::new();
                        if let Some(tail_line) = tail_line.as_deref() {
                            append_pipeline_tail(&mut after, tail_line)?;
                        }
                        if should_execute {
                            if head_trim.is_empty() && after.is_empty() {
                                let mut ctx = ScriptContext {
                                    lines: block_lines,
                                    state: self.state,
                                };
                                match ctx.execute_with_exit()? {
                                    FlowControl::Exit => {
                                        return Ok(BlockResult {
                                            next: end_idx + 1,
                                            flow: FlowControl::Exit,
                                        });
                                    }
                                    FlowControl::Return(code) => {
                                        return Ok(BlockResult {
                                            next: end_idx + 1,
                                            flow: FlowControl::Return(code),
                                        });
                                    }
                                    FlowControl::Break => {
                                        return Ok(BlockResult {
                                            next: end_idx + 1,
                                            flow: FlowControl::Break,
                                        });
                                    }
                                    FlowControl::Continue => {
                                        return Ok(BlockResult {
                                            next: end_idx + 1,
                                            flow: FlowControl::Continue,
                                        });
                                    }
                                    FlowControl::None => {}
                                }
                            } else {
                                let mut stages = Vec::new();
                                let head_before =
                                    head_trim.strip_suffix('|').unwrap_or(head_trim).trim_end();
                                if !head_before.is_empty() {
                                    let before_segments = split_on_pipes(head_before)
                                        .into_iter()
                                        .map(|seg| seg.trim().to_string())
                                        .filter(|seg| !seg.is_empty())
                                        .collect::<Vec<_>>();
                                    let mut before_stages = build_pipeline_stages_from_segments(
                                        &before_segments,
                                        self.state,
                                    )?;
                                    stages.append(&mut before_stages);
                                }
                                stages.push(PipelineStage::Block(InlineBlock {
                                    block,
                                    redirs: Redirections::default(),
                                }));
                                let mut after_stages =
                                    build_pipeline_stages_from_segments(&after, self.state)?;
                                stages.append(&mut after_stages);
                                let result = run_pipeline_stages(stages, self.state)?;
                                if should_exit_for_signal(
                                    self.state,
                                    result.last_signal,
                                    self.state.last_status,
                                    io::stdin().is_terminal(),
                                ) || exit_on_error(self.state)
                                {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                            }
                        }
                        idx = end_idx + 1;
                        continue;
                    }
                }
                BraceParse::None { .. } => {}
            }

            if let Some((var_name, before, after, brace_block, brace_open, brace_tail)) =
                parse_foreach_line(&trimmed)
            {
                if !is_valid_var_name(&var_name) {
                    return Err(format!(
                        "invalid foreach variable '{}' on line {}",
                        var_name,
                        idx + 1
                    ));
                }

                let mut after = after;

                if let Some(block) = brace_block {
                    if should_execute {
                        let mut stages = Vec::new();
                        let mut before_stages =
                            build_pipeline_stages_from_segments(&before, self.state)?;
                        stages.append(&mut before_stages);
                        stages.push(PipelineStage::Foreach {
                            var: var_name.clone(),
                            block,
                            inline: true,
                        });
                        let after_stages = build_pipeline_stages_from_segments(&after, self.state)?;
                        stages.extend(after_stages);
                        let result = run_pipeline_stages(stages, self.state)?;
                        if should_exit_for_signal(
                            self.state,
                            result.last_signal,
                            self.state.last_status,
                            io::stdin().is_terminal(),
                        ) || exit_on_error(self.state)
                        {
                            return Ok(BlockResult {
                                next: idx + 1,
                                flow: FlowControl::Exit,
                            });
                        }
                    }
                    idx += 1;
                    continue;
                }

                if brace_open {
                    let (block_lines, end_idx, tail_line) =
                        collect_brace_block(&self.lines, idx + 1, brace_tail)?;
                    if let Some(tail) = tail_line.as_deref() {
                        append_pipeline_tail(&mut after, tail)?;
                    }
                    if should_execute {
                        let mut stages = Vec::new();
                        let mut before_stages =
                            build_pipeline_stages_from_segments(&before, self.state)?;
                        stages.append(&mut before_stages);
                        stages.push(PipelineStage::Foreach {
                            var: var_name.clone(),
                            block: block_lines.join("\n"),
                            inline: false,
                        });
                        let after_stages = build_pipeline_stages_from_segments(&after, self.state)?;
                        stages.extend(after_stages);
                        let result = run_pipeline_stages(stages, self.state)?;
                        if should_exit_for_signal(
                            self.state,
                            result.last_signal,
                            self.state.last_status,
                            io::stdin().is_terminal(),
                        ) || exit_on_error(self.state)
                        {
                            return Ok(BlockResult {
                                next: end_idx + 1,
                                flow: FlowControl::Exit,
                            });
                        }
                    }
                    idx = end_idx + 1;
                    continue;
                }

                idx += 1;
                let block_start = idx;
                let block_end = self.find_block_end(block_start, indent_level + 1);
                if !after.is_empty() {
                    return Err("foreach blocks without braces cannot be piped onward".into());
                }

                if should_execute {
                    let mut stages = Vec::new();
                    let mut before_stages =
                        build_pipeline_stages_from_segments(&before, self.state)?;
                    stages.append(&mut before_stages);
                    let raw_lines = self.lines[block_start..block_end].to_vec();
                    let block_lines = unindent_block_lines(&raw_lines);
                    stages.push(PipelineStage::Foreach {
                        var: var_name.clone(),
                        block: block_lines.join("\n"),
                        inline: false,
                    });
                    let result = run_pipeline_stages(stages, self.state)?;
                    if should_exit_for_signal(
                        self.state,
                        result.last_signal,
                        self.state.last_status,
                        io::stdin().is_terminal(),
                    ) || exit_on_error(self.state)
                    {
                        return Ok(BlockResult {
                            next: block_end,
                            flow: FlowControl::Exit,
                        });
                    }
                }

                idx = block_end;
                continue;
            }

            if let Some(rest) = trimmed.strip_prefix("while ") {
                let brace = parse_brace_block(rest);
                let (condition, brace_block, brace_open, brace_tail) = match brace {
                    BraceParse::Inline {
                        head,
                        body,
                        tail: _,
                    } => (head, Some(body), false, None),
                    BraceParse::Open { head, tail } => (head, None, true, Some(tail)),
                    BraceParse::None { head } => (head, None, false, None),
                };
                let condition = condition.trim();

                if let Some(block) = brace_block {
                    if should_execute {
                        loop {
                            let run_body = match self
                                .evaluate_condition(condition)
                                .map_err(|err| self.format_line_error(&err, idx + 1, &line))?
                            {
                                RunResult::Success(success) => success,
                                RunResult::Exit => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                                RunResult::Return(code) => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                RunResult::Break => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Break,
                                    });
                                }
                                RunResult::Continue => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Continue,
                                    });
                                }
                            };
                            if !run_body {
                                break;
                            }
                            match execute_inline_block(&block, self.state)? {
                                FlowControl::Return(code) => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                FlowControl::Break => break,
                                FlowControl::Continue => continue,
                                FlowControl::None => {}
                                FlowControl::Exit => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                            }
                        }
                    }
                    idx += 1;
                    continue;
                }

                if brace_open {
                    let (block_lines, end_idx, tail_line) =
                        collect_brace_block(&self.lines, idx + 1, brace_tail)?;
                    if should_execute {
                        loop {
                            let run_body = match self
                                .evaluate_condition(condition)
                                .map_err(|err| self.format_line_error(&err, idx + 1, &line))?
                            {
                                RunResult::Success(success) => success,
                                RunResult::Exit => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                                RunResult::Return(code) => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                RunResult::Break => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Break,
                                    });
                                }
                                RunResult::Continue => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Continue,
                                    });
                                }
                            };
                            if !run_body {
                                break;
                            }
                            let mut ctx = ScriptContext {
                                lines: block_lines.clone(),
                                state: self.state,
                            };
                            match ctx.execute_with_exit()? {
                                FlowControl::Exit => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                                FlowControl::Return(code) => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                FlowControl::Break => break,
                                FlowControl::Continue => continue,
                                FlowControl::None => {}
                            }
                        }
                    }
                    if let Some(tail) = tail_line {
                        return Err(format!(
                            "unexpected trailing text after while block: {tail}"
                        ));
                    }
                    idx = end_idx + 1;
                    continue;
                }

                let while_line_no = idx + 1;
                idx += 1;
                let block_start = idx;
                let block_end = self.find_block_end(block_start, indent_level + 1);

                if should_execute {
                    loop {
                        let run_body = match self
                            .evaluate_condition(condition)
                            .map_err(|err| self.format_line_error(&err, while_line_no, &line))?
                        {
                            RunResult::Success(success) => success,
                            RunResult::Exit => {
                                return Ok(BlockResult {
                                    next: block_end,
                                    flow: FlowControl::Exit,
                                });
                            }
                            RunResult::Return(code) => {
                                return Ok(BlockResult {
                                    next: block_end,
                                    flow: FlowControl::Return(code),
                                });
                            }
                            RunResult::Break => {
                                return Ok(BlockResult {
                                    next: block_end,
                                    flow: FlowControl::Break,
                                });
                            }
                            RunResult::Continue => {
                                return Ok(BlockResult {
                                    next: block_end,
                                    flow: FlowControl::Continue,
                                });
                            }
                        };
                        if !run_body {
                            break;
                        }
                        let result = self.execute_block(block_start, indent_level + 1, true)?;
                        match result.flow {
                            FlowControl::None => {}
                            FlowControl::Break => break,
                            FlowControl::Continue => continue,
                            _ => return Ok(result),
                        }
                    }
                }

                idx = block_end;
                continue;
            }

            if let Some(rest) = trimmed.strip_prefix("for ") {
                let brace = parse_brace_block(rest);
                let (body, brace_block, brace_open, brace_tail) = match brace {
                    BraceParse::Inline {
                        head,
                        body,
                        tail: _,
                    } => (head, Some(body), false, None),
                    BraceParse::Open { head, tail } => (head, None, true, Some(tail)),
                    BraceParse::None { head } => (head, None, false, None),
                };
                let args = parse_args(&body)
                    .map_err(|err| self.format_line_error(&err, idx + 1, &line))?;
                if args.len() < 3 || args[1] != "in" {
                    return Err(format!("invalid for syntax on line {}", idx + 1));
                }

                let var_name = &args[0];
                if !is_valid_var_name(var_name) {
                    return Err(format!(
                        "invalid for variable '{}' on line {}",
                        var_name,
                        idx + 1
                    ));
                }

                let list = expand_tokens(args[2..].to_vec(), &self.state)?;

                if let Some(block) = brace_block {
                    if should_execute {
                        for value in list {
                            self.state.set_var(var_name, value);
                            match execute_inline_block(&block, self.state)? {
                                FlowControl::Return(code) => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                FlowControl::Break => break,
                                FlowControl::Continue => continue,
                                FlowControl::None => {}
                                FlowControl::Exit => {
                                    return Ok(BlockResult {
                                        next: idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                            }
                        }
                    }
                    idx += 1;
                    continue;
                }

                if brace_open {
                    let (block_lines, end_idx, tail_line) =
                        collect_brace_block(&self.lines, idx + 1, brace_tail)?;
                    if should_execute {
                        for value in list {
                            self.state.set_var(var_name, value);
                            let mut ctx = ScriptContext {
                                lines: block_lines.clone(),
                                state: self.state,
                            };
                            match ctx.execute_with_exit()? {
                                FlowControl::Exit => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Exit,
                                    });
                                }
                                FlowControl::Return(code) => {
                                    return Ok(BlockResult {
                                        next: end_idx + 1,
                                        flow: FlowControl::Return(code),
                                    });
                                }
                                FlowControl::Break => break,
                                FlowControl::Continue => continue,
                                FlowControl::None => {}
                            }
                        }
                    }
                    if let Some(tail) = tail_line {
                        return Err(format!("unexpected trailing text after for block: {tail}"));
                    }
                    idx = end_idx + 1;
                    continue;
                }

                idx += 1;
                let block_start = idx;
                let block_end = self.find_block_end(block_start, indent_level + 1);

                if should_execute {
                    for value in list {
                        self.state.set_var(var_name, value);
                        let result = self.execute_block(block_start, indent_level + 1, true)?;
                        match result.flow {
                            FlowControl::None => {}
                            FlowControl::Break => break,
                            FlowControl::Continue => continue,
                            _ => return Ok(result),
                        }
                    }
                }

                idx = block_end;
                continue;
            }

            if should_execute {
                match process_line_raw(&trimmed, &mut self.state) {
                    FlowControl::Exit => {
                        return Ok(BlockResult {
                            next: idx + 1,
                            flow: FlowControl::Exit,
                        });
                    }
                    FlowControl::Return(code) => {
                        return Ok(BlockResult {
                            next: idx + 1,
                            flow: FlowControl::Return(code),
                        });
                    }
                    FlowControl::Break => {
                        return Ok(BlockResult {
                            next: idx + 1,
                            flow: FlowControl::Break,
                        });
                    }
                    FlowControl::Continue => {
                        return Ok(BlockResult {
                            next: idx + 1,
                            flow: FlowControl::Continue,
                        });
                    }
                    FlowControl::None => {}
                }
            }

            idx += 1;
        }

        Ok(BlockResult {
            next: idx,
            flow: FlowControl::None,
        })
    }

    fn handle_else_chain(
        &mut self,
        mut idx: usize,
        indent_level: usize,
        should_execute: bool,
    ) -> Result<(FlowControl, usize, bool), String> {
        let mut handled = false;
        while idx < self.lines.len() {
            let line = self.lines[idx].clone();
            let (indent, content) = split_indent(&line);
            let trimmed = content.trim().to_string();

            if trimmed.is_empty() || trimmed.starts_with('#') {
                idx += 1;
                continue;
            }

            if indent < indent_level {
                break;
            }

            if indent > indent_level {
                return Err(format!("unexpected indent on line {}", idx + 1));
            }

            let trimmed = self.expand_aliases_with_context(&trimmed, idx + 1, &line)?;

            if let Some(rest) = trimmed.strip_prefix("elif ") {
                handled = true;
                let (exit, next_idx, done) =
                    self.handle_else_line(rest, idx + 1, indent_level, should_execute, true)?;
                if done {
                    return Ok((exit, next_idx, true));
                }
                idx = next_idx;
                continue;
            }

            if trimmed == "else" || trimmed.starts_with("else ") {
                handled = true;
                let tail = if trimmed == "else" {
                    ""
                } else {
                    trimmed.strip_prefix("else ").unwrap_or("")
                };
                let (exit, next_idx, done) =
                    self.handle_else_line(tail, idx + 1, indent_level, should_execute, false)?;
                if done {
                    return Ok((exit, next_idx, true));
                }
                idx = next_idx;
                continue;
            }

            break;
        }

        Ok((FlowControl::None, idx, handled))
    }

    fn handle_else_chain_tail(
        &mut self,
        tail_line: Option<String>,
        idx: usize,
        indent_level: usize,
        should_execute: bool,
    ) -> Result<(FlowControl, usize, bool), String> {
        if let Some(tail) = tail_line {
            let trimmed = self.expand_aliases_with_context(tail.trim(), idx + 1, &tail)?;
            if trimmed.starts_with("elif ") {
                let rest = trimmed.strip_prefix("elif ").unwrap_or("").trim();
                return self.handle_else_line(rest, idx, indent_level, should_execute, true);
            }
            if trimmed.starts_with("else") {
                let rest = trimmed.strip_prefix("else").unwrap_or("").trim();
                return self.handle_else_line(rest, idx, indent_level, should_execute, false);
            }
            return Err("unexpected trailing text after '}'".into());
        }

        self.handle_else_chain(idx, indent_level, should_execute)
    }

    fn handle_else_line(
        &mut self,
        rest: &str,
        block_start: usize,
        indent_level: usize,
        should_execute: bool,
        is_elif: bool,
    ) -> Result<(FlowControl, usize, bool), String> {
        let brace = parse_brace_block(rest);
        let (condition, brace_block, brace_open, brace_tail, brace_inline_tail) = match brace {
            BraceParse::Inline { head, body, tail } => (head, Some(body), false, None, tail),
            BraceParse::Open { head, tail } => (head, None, true, Some(tail), None),
            BraceParse::None { head } => (head, None, false, None, None),
        };

        let run_child = if is_elif {
            if should_execute {
                match self.evaluate_condition(condition.trim()).map_err(|err| {
                    self.format_line_error(&err, block_start, &format!("if {condition}"))
                })? {
                    RunResult::Success(success) => success,
                    RunResult::Exit => {
                        return Ok((FlowControl::Exit, block_start + 1, true));
                    }
                    RunResult::Return(code) => {
                        return Ok((FlowControl::Return(code), block_start + 1, true));
                    }
                    RunResult::Break => {
                        return Ok((FlowControl::Break, block_start + 1, true));
                    }
                    RunResult::Continue => {
                        return Ok((FlowControl::Continue, block_start + 1, true));
                    }
                }
            } else {
                false
            }
        } else {
            should_execute
        };

        if let Some(block) = brace_block {
            if run_child {
                match execute_inline_block(&block, self.state)? {
                    FlowControl::Return(code) => {
                        return Ok((FlowControl::Return(code), block_start + 1, true));
                    }
                    FlowControl::Break => {
                        return Ok((FlowControl::Break, block_start + 1, true));
                    }
                    FlowControl::Continue => {
                        return Ok((FlowControl::Continue, block_start + 1, true));
                    }
                    FlowControl::None => {}
                    FlowControl::Exit => return Ok((FlowControl::Exit, block_start + 1, true)),
                }
                if let Some(tail) = brace_inline_tail {
                    let (exit, next_idx, _) =
                        self.handle_else_chain_tail(Some(tail), block_start, indent_level, false)?;
                    return Ok((exit, next_idx, true));
                }
                let (exit, next_idx, _) =
                    self.handle_else_chain(block_start, indent_level, false)?;
                return Ok((exit, next_idx, true));
            }
            if let Some(tail) = brace_inline_tail {
                return self.handle_else_chain_tail(
                    Some(tail),
                    block_start,
                    indent_level,
                    should_execute && !run_child,
                );
            }
            return self.handle_else_chain(block_start, indent_level, should_execute && !run_child);
        }

        if brace_open {
            let (block_lines, end_idx, tail_line) =
                collect_brace_block(&self.lines, block_start, brace_tail)?;
            if run_child {
                let mut ctx = ScriptContext {
                    lines: block_lines,
                    state: self.state,
                };
                match ctx.execute_with_exit()? {
                    FlowControl::Exit => return Ok((FlowControl::Exit, end_idx + 1, true)),
                    FlowControl::Return(code) => {
                        return Ok((FlowControl::Return(code), end_idx + 1, true));
                    }
                    FlowControl::Break => return Ok((FlowControl::Break, end_idx + 1, true)),
                    FlowControl::Continue => return Ok((FlowControl::Continue, end_idx + 1, true)),
                    FlowControl::None => {}
                }
                if let Some(tail) = tail_line {
                    let (exit, next_idx, _) =
                        self.handle_else_chain_tail(Some(tail), end_idx + 1, indent_level, false)?;
                    return Ok((exit, next_idx, true));
                }
                let (exit, next_idx, _) =
                    self.handle_else_chain(end_idx + 1, indent_level, false)?;
                return Ok((exit, next_idx, true));
            }
            if let Some(tail) = tail_line {
                return self.handle_else_chain_tail(
                    Some(tail),
                    end_idx + 1,
                    indent_level,
                    should_execute && !run_child,
                );
            }
            return self.handle_else_chain(end_idx + 1, indent_level, should_execute && !run_child);
        }

        let result = self.execute_block(block_start, indent_level + 1, run_child)?;
        if result.flow == FlowControl::Exit {
            return Ok((FlowControl::Exit, result.next, true));
        }
        if let FlowControl::Return(code) = result.flow {
            return Ok((FlowControl::Return(code), result.next, true));
        }
        if result.flow == FlowControl::Break {
            return Ok((FlowControl::Break, result.next, true));
        }
        if result.flow == FlowControl::Continue {
            return Ok((FlowControl::Continue, result.next, true));
        }
        if run_child {
            let (exit, next_idx, _) = self.handle_else_chain(result.next, indent_level, false)?;
            return Ok((exit, next_idx, true));
        }
        self.handle_else_chain(result.next, indent_level, should_execute && !run_child)
    }

    fn evaluate_condition(&mut self, command: &str) -> Result<RunResult, String> {
        self.state.error_check_depth += 1;
        let result = self.evaluate_condition_inner(command);
        self.state.error_check_depth -= 1;
        result
    }

    fn evaluate_condition_inner(&mut self, command: &str) -> Result<RunResult, String> {
        if command.trim().is_empty() {
            return Ok(RunResult::Success(false));
        }
        let tokens = raw_line_tokens(command, &self.state)?;
        if tokens.is_empty() {
            return Ok(RunResult::Success(false));
        }
        let expanded = expand_op_tokens(&tokens, &self.state)?;
        match run_expanded_tokens(&expanded, &mut self.state)? {
            FlowControl::Exit => Ok(RunResult::Exit),
            FlowControl::Return(code) => Ok(RunResult::Return(code)),
            FlowControl::Break => Ok(RunResult::Break),
            FlowControl::Continue => Ok(RunResult::Continue),
            FlowControl::None => Ok(RunResult::Success(self.state.last_status == 0)),
        }
    }

    fn find_block_end(&self, mut idx: usize, indent_level: usize) -> usize {
        while idx < self.lines.len() {
            let raw = &self.lines[idx];
            let (indent, content) = split_indent(raw);
            let trimmed = content.trim();

            if trimmed.is_empty() || trimmed.starts_with('#') {
                idx += 1;
                continue;
            }

            if indent < indent_level {
                break;
            }

            idx += 1;
        }

        idx
    }
}

#[cfg(not(feature = "repl"))]
fn print_prompt(stdout: &mut io::Stdout) -> io::Result<()> {
    stdout.write_all(DEFAULT_PROMPT.as_bytes())?;
    stdout.flush()
}

fn stream_reader_stdout<R: Read>(stdout: &mut R) -> io::Result<Option<u8>> {
    let mut buf = [0u8; 8192];
    let mut last = None;
    let mut out = io::stdout();
    loop {
        let count = stdout.read(&mut buf)?;
        if count == 0 {
            break;
        }
        out.write_all(&buf[..count])?;
        last = Some(buf[count - 1]);
    }
    out.flush()?;
    Ok(last)
}

fn update_last_output(state: &mut ShellState, last_byte: Option<u8>) {
    if let Some(byte) = last_byte {
        state.last_output_newline = byte == b'\n';
    } else {
        state.last_output_newline = true;
    }
}

fn capture_output_enabled(state: &ShellState) -> bool {
    state.interactive && !io::stdout().is_terminal()
}

fn exit_status_code(status: &ExitStatus) -> i32 {
    status
        .code()
        .or_else(|| status.signal().map(|signal| 128 + signal))
        .unwrap_or(1)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sigint_exit_only_when_tty() {
        let mut state = ShellState::new();
        state.interactive = false;
        assert!(
            should_exit_for_signal(&state, None, 128 + libc::SIGINT, true),
            "should exit on SIGINT status when stdin is a tty"
        );
        assert!(
            !should_exit_for_signal(&state, None, 128 + libc::SIGINT, false),
            "should not exit when stdin is not a tty"
        );
    }
}
