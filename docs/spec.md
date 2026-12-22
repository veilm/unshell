# unshell Specification

## Guiding Principles
- Minimal core implementation in Rust; everything that can live in user space (string helpers, globbing, fancy UX) does.
- Arguments are atomic unless the user explicitly re-parses data.
- Composability beats magic syntax: every transformation should look like ordinary command plumbing.

## Features

### Execution & Pipes
- Commands run left-to-right using standard fork/exec and POSIX-style pipes.
- `;` sequences commands unconditionally; `&&`/`||` short-circuit on success/failure.
- No special syntax beyond `cmd arg | next_cmd`, `;`, `&&`, and `||`; parentheses handle precedence without default subshell semantics.
- Pipeline segments may be functions or brace blocks (inline or multi-line); these run in a subprocess and do not mutate parent shell state.
- When stdin is a terminal, external pipelines run in their own process group and the shell temporarily hands off the controlling terminal while the pipeline runs.
- When stdin is not a terminal, external commands stay in the same process group.
- In non-interactive shells with a terminal on stdin, a foreground command that ends with `SIGINT` or `SIGQUIT` stops the script and sets `$?` to `128+signal`.
- Child processes reset `SIGINT`, `SIGQUIT`, and `SIGTSTP` handlers to defaults so interrupts reach external commands even if the shell uses custom handlers.
- Non-zero exit codes only update `$?` and do not emit warnings by default.
- Short-circuit operators (`&&`/`||`) only evaluate the executed branch; expansions and captures in skipped branches are not evaluated.
- Missing commands in a pipeline report an error but do not abort the rest of the pipeline.
```bash
ls /var/log | grep error | tail -n 20
echo first ; echo second
true && echo ok
false || echo ok
def list_c { ls }
list_c | grep c
{ echo test ; ls } | grep test
```
- Operators (`|`, `;`, `&&`, `||`) are recognized without surrounding whitespace (e.g., `ls|rg foo`, `echo hi;echo bye`).
- Redirection operators still require whitespace-separated tokens to avoid ambiguity.

### Redirection
- Redirection uses explicit operator tokens and applies to the current pipeline segment only (e.g., `ls | rg foo out> log.txt` redirects `rg` output, not `ls`).
- Operators are recognized only in unquoted tokens.

#### Output and Error Streams
- `>` and `>>` redirect stdout to a file (overwrite vs. append). The operator must be a separate token: `echo hi > out.log` is valid, `echo hi >out.log` is a parse error.
- `out>`, `err>`, `o>`, `e>` redirect stdout/stderr to a destination. `out+err>` / `err+out>` and `o+e>` / `e+o>` merge stdout and stderr. The order around `+` does not matter, including with `>>` for append mode.
- Stream destinations are written without whitespace and are reserved keywords:
  - `out>err`, `err>out`, `out+err>out`, `out+err>err`, `err+out>out`, `err+out>err`
  - `o>e`, `e>o`, `o+e>o`, `o+e>e`, `e+o>o`, `e+o>e`
- `null` or `n` as an attached destination sends output to `/dev/null` (e.g., `out>null`, `e>n`).
- If whitespace separates the destination, it is treated as a literal path (e.g., `out> err` writes to a file named `err`).
- Bash/POSIX fd-style redirections (`2>&1`, `>&2`, `2>`, `2>/dev/null`, `&>`, `0<`, ...) are not supported. They are a parse error whose message names the unshell equivalent (e.g., `2>&1` suggests `err>out`; `> FILE 2>&1` suggests `out+err> FILE`).

- Multiple redirections are allowed.
- If the same stream is redirected more than once, the last redirection wins.
- Redirects to other streams always use the original stdout/stderr for the command (order does not change which underlying stream is targeted).

#### Input
`<` redirects stdin from a file. Like `>`/`>>`, it must be a separate token: `cat < input.log` is valid, `cat <input.log` is a parse error.

#### Examples
```bash
cat unknown.txt out> out.log err> err.log
cat unknown.txt out+err> log.log
cat unknown.txt out+err>> log.log
cat unknown.txt o> out.log e> err.log
cat unknown.txt o+e> log.log
echo hi out> err err> /dev/null
echo hi > out.log
cat < input.log
```

### Comments
Full-line comments begin with `#`. Inline comments are recognized when `#` appears in an unquoted token and is preceded by whitespace; everything after the `#` is ignored.
```bash
echo hello # inline comment
echo "literal # inside quotes"
```

### Atomic Variables & Assignment
- `$var` always expands to exactly one argument, preserving embedded spaces and newlines.
- `name=value` mutates shell-local state while `export name=value` promotes it to the environment of child processes.
- No implicit splitting or globbing happens during expansion.
- **Current implementation:**
  - Leading `name=value` tokens set shell-local variables (no command runs if only assignments are present).
  - When a command is external, those leading assignments are passed as environment overrides and do not persist in the shell.
  - `$var` expands in unquoted tokens (including inline), and lookup checks shell-local variables before falling back to the process environment.
```bash
path="My Projects/unshell"
cd $path          # treated as one argument
export EDITOR=vim # propagated to children
```

### Spread Operator `...`
- `...` re-tokenizes a string using the shell's own parser.
- `...$var` or `...[cmd]` behaves like `eval` in place: quotes, escapes, and whitespace in the source are honored so the caller controls splitting.
- This is how legacy behaviors (space splitting, inline scripts) are opt-in.
- **Current implementation:**
  - Unquoted tokens starting with `...` re-tokenize their suffix after expanding captures/variables.
  - Operator tokens from the spread (`|`, `;`, `&&`, `||`) are treated as normal separators.
  - Inline capture concatenation (`a[pwd]`) stays a single argument unless you explicitly use `...`.
```bash
files="-la ./bin \"./my file.txt\""
ls ...$files
```

### Line Spread Operator `..`
- `..[cmd]`, `..$(cmd)`, and `..$var` split expanded output on newlines and splice the lines into the argument list.
- Each line is an atomic argument: spaces, quotes, variables, captures, and command operators in it are not interpreted again.
- Empty output produces no arguments. Empty lines between non-empty lines produce empty arguments, while a trailing line ending does not produce an extra argument.
- Only `..` followed by `[` or `$` invokes line spreading, so relative paths such as `../src` remain ordinary arguments.
```bash
mv ..[fd report] targetdir/
```

### Command Substitution with Square Brackets
Tokens that start with `[` and contain more than one character run as captures:
- `[cmd args]` executes `cmd`, captures stdout, trims a single trailing newline (configurable), and injects the result as one argument.
- A lone `[` continues to execute `/usr/bin/[` just like any other binary in `$PATH`.
- Capture recognition only triggers when `[` is immediately followed by a non-whitespace character, so `[ test -f foo ]` continues to invoke `/usr/bin/[` and `[ ]` stays literal.
- Unquoted tokens can concatenate captures with surrounding text (e.g., `foo-[echo bar]`), and captures may nest (e.g., `[echo [pwd]]`).
- `$()` substitutions are also grouped as a single token even when they include spaces (e.g., `$(echo a b)`), and their output is inserted as one argument unless spread with `...`.
- To avoid conflicts in strings (e.g., `echo "[module 7]"`), capture recognition only occurs for unquoted tokens; inside quotes the brackets are literal.
- Classic `$()` is still accepted everywhere (including inside strings), and `$[]` is treated the same as `[]` for callers that prefer explicit sigils mid-line.
- **Current implementation:** captures run in a subshell using the same parser/executor as scripts (aliases, builtins, control flow, and pipelines). Changes inside the capture do not mutate the parent shell. Capture stderr streams to the terminal, and interactive captures keep job-control handoff so TUIs can access the tty.
```bash
cp [which python3] ./bin/python-system
hash="sha256:[sha256sum Cargo.lock]"
```

### Double-Quoted Strings & Capture Interpolation
- Double quotes group tokens without splitting.
- `\"` escapes inside double quotes; all other backslashes remain literal.
- Inline captures (`$[]`, `$()`) and `$var` interpolation work inside double quotes.
- Anything else (including bare `[]`) remains literal inside strings.
- The shell evaluates captures, trims the trailing newline, and splices the result directly into the string without introducing extra splitting.
- `$var` expands to its full value without trimming.
- **Single quotes** are fully literal: no `$var`, `$()`, or `$[]` expansion happens inside them.
- Adjacent quoted spans concatenate into one argument, for example `'it'"'"'s a \\path'` preserves the apostrophe and backslashes literally. A double quote inside a single-quoted span is also literal.
```bash
echo "hello $[echo world]" "$[pwd]"
```

### Configurable Trailing-Newline Trimming
- Because many programs emit terminal newlines, captures strip exactly one trailing `\n` by default.
- A shell option toggles the behavior at runtime for workflows that need raw output.
- Proposed syntax: `set subshells.trim_newline false` (and `true` to re-enable).
```bash
set subshells.trim_newline false
printf "[cat banner.bin]"
```
**Current implementation:** `set subshells.trim_newline true|false` controls whether capture output removes a single trailing newline.

### Explicit `eval` Command
- `eval` takes a single argument, runs it through the parser, and executes the resulting command sequence.
- This makes dynamic dispatch possible even when the callee is indirect.
```bash
cmd=eval
payload='touch "generated file.txt"'
$cmd $payload
```
**Current implementation:** `eval` runs in the parent shell (not a subshell) and can mutate shell state.

### `source` Command
- `source` executes a script in the current shell process and can mutate variables, aliases, and the working directory.
- It accepts an optional list of positional args that are visible inside the sourced script.
```bash
source ./env.ush prod
```
**Current implementation:** `source PATH [ARGS...]` runs in the parent shell and restores the caller’s positional args afterward. `exit` inside a sourced file exits the current shell (including startup scripts), and `$?` reflects the last status from the sourced commands.

### Grouping with Parentheses
- Parentheses group pipelines without invoking capture semantics.
- This lets users control precedence or isolate redirections without new processes unless the OS requires them.
```bash
(cat foo && cat bar) | grep TODO
```

### Control Flow Blocks
- Blocks are introduced by keywords (`if`, `else`, `elif`, `for`, `foreach`, `while`) followed by either:
  - a newline with indentation **using hard tabs only** (Python-style but without spaces), or
  - a brace-delimited block (inline or multi-line).
- Authors can mix styles per block, but indentation inside braces is still recommended for clarity.
- `if`/`elif` conditions accept full command chains, including pipes and `&&`/`||`/`;` logic, and the block runs if the final status is zero.
- **Current implementation:** tab-indented and brace-delimited `if`/`else`/`elif`/`for`/`foreach`/`while` blocks within scripts, with full command-line evaluation for conditions.
```bash
if test -f config.toml
	echo "config exists"
else
    echo "missing config"

if test -f config.toml {
    echo "config exists"
}
if true && false || true { echo "short-circuit ok" }
if echo hi | grep h { echo "pipeline ok" }
```

### Functions: `def`
- `def name` defines a function using either a tab-indented block or brace-delimited block.
- Functions run in the parent shell (no subshell), so they can mutate variables and the working directory.
- `return STATUS_HERE` ends the current function and sets `$?` to the given status (defaults to the last command status).
- `local name=value` creates a function-scoped variable; normal assignments remain global.
- To prevent runaway recursion, function calls are capped at a small fixed depth.
```bash
def greeting
	echo "hello $1"

def maybe
	local name=$1
	if [ $name = ok ]
		return 0
	return 2
```

### Positional Arguments
- Scripts and functions expose positional args as `$1`, `$2`, ... .
- `$#` is the count.
- `$*` expands to the list (unquoted yields multiple args, quoted joins with spaces).
- `$?` is the last status.
- There is therefore no need for `$@`.
```bash
echo "args=$#"           # count
printf "%s|" $*          # each arg
printf "%s|" "$*"        # joined into one string
```

### Argument Loops: `for … in`
- `for name in arglist` iterates over a fully realized list of arguments (typically produced with `...`).
- Each iteration binds `name` without exporting it.
- `break` exits the loop and `continue` skips to the next item.
```bash
for server in ...[cat servers.list | quote]
	ssh $server uptime
```
**Current implementation:** tab-indented `for name in ...` blocks inside scripts, reusing the existing tab-indented block execution model.

### Conditional Loops: `while`
- `while cmd` evaluates `cmd` and repeats the block while the final status is zero.
- `break` exits the current loop and `continue` skips to the next iteration.
- Loops run in the parent shell, so mutations persist after the loop completes.
```bash
count=0
while [ $count -lt 3 ]
    echo $count
    count=[expr $count + 1]
```
**Current implementation:** tab-indented or brace-delimited `while` blocks execute in the parent shell and honor `break`/`continue`.

### Stream Loops: `foreach`
- `cmd | foreach name` treats stdin as a stream of records (newline-delimited), assigning each trimmed line to `name` and executing the block for each row.
- The block **does not** implicitly forward the original line; authors must `echo` (or otherwise emit) data if downstream stages should receive anything.
- The loop owns its input stream on a private descriptor. Commands in the body
  receive `/dev/null` as their default stdin, so tools that read stdin (including
  downloaders) cannot consume subsequent records. Explicit pipes and `< PATH`
  redirections still supply input normally; pipe `printf '%s\n' $name` into a
  tool to pass the current record on stdin. Use `< /dev/tty` for terminal input.
- `break` stops consuming input and exits the `foreach`; `continue` skips to the next input line.
- `foreach` composes naturally inside pipelines, albeit in a child process, meaning mutations do not leak to the parent shell.
- Tab-indented blocks are only allowed when `foreach` is the final pipeline stage; use braces to continue piping.
```bash
ls -1 | foreach file
	cp $file ../backup/
    echo $file
| grep ".txt"
```
**Current implementation:** brace or tab-indented `cmd | foreach name` blocks execute in a child process and can appear mid-pipeline; each line of upstream stdout is bound to `name`. If a line uses the spread operator (`...`) and expands to `foreach`, it must use inline braces.

### External Expansion Handlers
- Globs, brace expansion, or other sigils are delegated to a single user-space helper configured via `set`.
- Callers enable the characters that should trigger expansion (`set expansions.characters "@" on`, `set expansions.characters "{" on`, etc.).
- The handler binary and its fixed leading arguments are configured with `set expansions.handler foo bar baz`.
- When the parser sees any unescaped, unquoted token containing a registered character, it invokes the handler as `foo bar baz <token>` and expects a JSON array of replacement arguments.
- The helper is responsible for parsing mixed syntax (e.g., both `@` and `{}` inside one token) and deciding how to expand it.
- This keeps the core small while letting users swap expansion strategies without recompiling the shell.
```bash
# Example configuration
set expansions.characters "@" on
set expansions.characters "{" on
set expansions.handler ush-expand --mode glob

# Example handler invocation
echo foo@bar{.txt,.log}
# -> shell calls: ush-expand --mode glob "foo@bar{.txt,.log}"
# -> handler prints JSON array such as ["foo@bar.txt","foo@bar.log"]
```
**Current implementation:** `set expansions.characters CHARS on|off` controls which characters trigger expansion; `set expansions.handler ...` sets the handler command and arguments. The handler must return a JSON array of UTF-8 strings to splice into the argument list (`\\u` escapes are supported); handler failures or invalid JSON abort the command.

### External String & Quoting Utilities
- Utilities such as `s` (string transforms), `quote` (turn newline-separated input into properly quoted shell tokens), and `tmpf` (write stdin to a temp file and print the path) ship as standalone binaries or scripts.
- `quote`'s contract: read stdin, treat each line as a record, emit a space-separated list where each record is wrapped in quotes and internal quotes/backslashes are escaped so `...` can safely re-tokenize the output.
- `tmpf`'s contract: read stdin as bytes, write it to a newly-created temp file, and emit the filename with a trailing newline so captures can pass the file to commands that require path arguments.
- Additional helpers (like a configurable-delimiter `split`) can exist in user space, but the shell core remains agnostic.
```bash
title=$(s $raw_title trim)
ls ...[ls | quote]
for path in ...[cat files.list | quote]
	rm $path
grep -v -f [seq 10 | tmpf] foo.py
```

### Minimal Built-ins & Aliases
- The shell ships only what it must: `cd`, `alias`, `unalias`, `set`, `export`, `unset`, `local`, `return`, `exit`, `break`, `continue`, `builtin`, `eval`, `source`, and the control keywords.
- Everything else is expected to be an external binary or script so users can curate their environment and keep the core auditable.
```bash
alias ll="ls -la"
unalias ll
cd /srv/www
```
- **Current implementation:**
  - `cd` defaults to `$HOME` and treats `-` as a literal path (no `OLDPWD` shortcut).
  - `export` sets both shell-local and process environment variables.
  - `unset NAME...` removes the nearest local binding if present, otherwise clears the shell-local and environment variable.
  - Alias values are expanded at definition time using normal quoting rules (use single quotes or escapes to preserve `$var`).
  - Aliases expand at command start plus optional global aliases for any token (`alias -g`).

### `builtin` Dispatch
- `builtin NAME ...` forces a built-in lookup for `NAME`, bypassing functions.
- Normal and global aliases still apply before the command is parsed, so a global alias can rewrite the builtin invocation itself.
```bash
def cd
	echo "shadowed $*"

alias -g cd "echo alias"

cd /tmp          # -> "alias /tmp"
builtin cd /tmp  # -> "alias /tmp" (global alias rewrites the token)
```

### Alias Semantics
- Aliases are parsed like normal commands: argument parsing and expansions happen before the builtin receives values.
- Global aliases (`alias -g`) can match any unquoted token, while normal aliases only match the first non-assignment token of a command or pipeline segment.
```bash
alias greet "echo $name"
alias -g today "[date +%F]"

greet      # expands to: echo <value-of-$name-at-definition-time>
echo today # expands to: echo [date +%F]
```
- **Current implementation:**
  - Alias definitions run through the same expansion rules as other commands; single quotes keep `$var` literal, double quotes expand.
  - Alias expansion repeats while `aliases.recursive` is true.
  - Quoted tokens never trigger global alias replacement.
  - Leading `name=value` assignments are ignored when deciding which token is eligible for normal alias expansion.
  - Alias expansion happens before control keywords are parsed.
  - `alias NAME` with no value prints the current alias (or errors if it does not exist).

### Shell Settings
- Settings are toggled with `set KEY VALUE` and apply to the running shell.
- The initial configuration is intentionally small.
```bash
set aliases.recursive false
set aliases.recursive true
```
- Debug logging writes trace output to a file when enabled:
```bash
set debug.log /tmp/ush-debug.log
```
- **Current implementation:**
  - `aliases.recursive` controls whether alias expansion repeats until it stabilizes.
  - `debug.log PATH` enables debug logging to the given file; `debug.log off` disables it.
  - Logs include command start/exit, alias expansion, function bodies, and `source` activity.

### Exit on Error

`set execution.exit_on_error true` enables exit-on-error; `false` disables it.
The default is `false`. This follows the existing dotted `set KEY VALUE`
convention rather than adding POSIX `set -e` syntax.

- An unhandled nonzero command status stops the current shell with that status,
  including inside functions, `source`, `eval`, and inline or multiline blocks.
  Expansion and builtin errors stop execution with status 1.
- `if`/`elif` and `while` conditions, and every non-final command in an `&&`/`||`
  chain, suppress error exits throughout the tested command (including function
  bodies). A skipped final command does not cause an exit. The executed final
  command remains subject to exit-on-error.
- Pipelines use the final stage's status; this setting does not enable `pipefail`.
  Pipeline workers inherit the setting and stop their own execution on failure.
- Captures inherit the setting. A failed capture aborts the containing command
  with a diagnostic and status 1; its output is not used. A condition or tested
  command still suppresses the parent shell's exit.
- The setting survives REPL refresh and applies in interactive shells too.
  Enable it inside scripts when failures should not close an interactive shell.

```bash
set execution.exit_on_error true
cp input.txt backup.txt       # failure stops here
optional_command || echo "optional command failed"
set execution.exit_on_error false
```

### REPL (Optional)
- The interactive prompt is provided by Rustyline when built with the default `repl` feature.
- Vi mode is the default editing mode.
- When running interactively, the shell prints a prompt spacer marker (inverse `$`) to keep prompts aligned even if the previous command did not end with a newline.
- History is persisted based on `USH_HISTFILE`/`HISTFILE`/`XDG_DATA_HOME`/`$HOME` (see `docs/repl.md`).
- Completion uses `fzf` when available with a list-completion fallback.
- REPL completion rules can be extended with external handlers for exact argument contexts.
- Basic highlighting colors strings and built-ins/control keywords.
- REPL-only settings are configured via `set`:
```bash
set repl.mode vi
set repl.mode emacs
set repl.completion.mode fzf
set repl.completion.mode list
set repl.completion.mode off
set repl.history.file default
set repl.history.file /tmp/ush-history
set repl.bind ctrl-e end-of-line
set repl.bind alt-f forward-word
set repl.bind btab complete

complete add --exec my-unshell-complete git diff
complete add --exec my-unshell-complete cargo test
complete add --exec my-unshell-complete npm run
complete list
complete remove git diff
```
- `complete add --exec PROGRAM MATCH...` registers a custom REPL completion rule.
- `PROGRAM` is a single executable path/name in v1; handler arguments are not configured separately.
- `MATCH...` is the exact argv prefix before the word being completed, using normal shell quoting rules.
- `complete remove MATCH...` removes the rule for that exact match.
- `complete list` prints registered rules in a reusable shell form.
- Custom completion rules are REPL-only state and persist across `refresh-repl` the same way other REPL settings do.
- A matched custom rule replaces default file/directory completion for that context in v1.
- Variable completion (`$NAME`) and command-name completion in command position still use the built-in logic; custom rules apply to argument contexts.
- Matching is exact in v1: a rule for `git diff` applies to `git diff <cursor>` but not `git diff --cached <cursor>` or `git diff HEAD <cursor>`.
- When a rule matches, the shell executes `PROGRAM MATCH...` and expects a JSON array of UTF-8 strings on stdout.
- The handler also receives context in env:
  - `USH_COMP_LINE`: the full current input line as typed in the REPL.
  - `USH_COMP_POINT`: the cursor position as a byte offset into `USH_COMP_LINE`.
  - `USH_COMP_WORD`: the current word fragment being completed, without surrounding quote delimiters.
  - `USH_COMP_CWORD`: the zero-based word index within the current pipeline segment.
- The shell feeds helper results through the existing list/fzf UI, quoting, and multi-select behavior, using `USH_COMP_WORD` as the query.
- If the handler exits non-zero or emits invalid JSON, completion fails for that keypress and the shell reports the error instead of silently falling back to file completion.
- The shell parses the current pipeline segment with normal shell tokenization when deciding whether a rule matches, so quoted arguments are matched as single argv elements when needed.
- Rule matching ignores aliases in v1; it uses the literal argv typed for the current pipeline segment after normal tokenization.
- Concrete example:
```bash
complete add --exec my-unshell-complete git diff

# REPL input before pressing Tab
git diff sr

# handler invocation
my-unshell-complete git diff

# handler env
USH_COMP_LINE=git diff sr
USH_COMP_POINT=11
USH_COMP_WORD=sr
USH_COMP_CWORD=2
```
- If that handler prints `["src/main.rs","src/repl.rs","tests/integration.rs"]`, unshell filters by the `sr` fragment and shows the remaining matches in the usual completion UI.
- **V1 exclusions:** handler-specific fixed args, shell-function completers, static in-config candidate lists, fallback/merge modes with file completion, alias-aware matching, and prefix/longest-prefix rule resolution.
- If a function named `unshell_after_command_input` is defined, the REPL invokes it after history is updated and before the command executes, passing the raw line as `$1`.
- `refresh-repl` re-execs into a new `ush` binary, preserving shell state (vars, aliases, functions, repl settings, in-memory history) without re-sourcing startup files.
- If the running executable has been replaced/removed (e.g., after `install.sh`), the REPL auto-refreshes before rendering the next prompt and prints a one-line notice.
- If a command is submitted while the old executable is waiting for input, capture and pipeline workers use the replacement executable so the command can finish before the REPL refreshes.

- **Control socket.** Each interactive REPL (stdin is a terminal) listens on `$XDG_RUNTIME_DIR/ush/PID.sock` (fallback `/run/user/UID/ush/`; the directory must be private). Other programs drive its prompt without faking key presses:
```bash
ush --ctl 4242 set-line 'git status'   # replace the line being edited, cursor at end (vi insert mode)
ush --ctl 4242 run 'git status'        # replace it and submit it as if Enter was pressed
```
  - Wire format: the client sends `VERB\n` then the text and closes its write side; the shell replies `ok` or `error: MESSAGE`. Only peers with the shell's uid are accepted.
  - Requests are refused (exit status 1, `shell is busy`) unless the shell is waiting at its prompt; they are never queued, so text cannot reach a running program or a later prompt.
  - `run` lines go through the normal accept path (history, `unshell_after_command_input`).
  - The socket is removed when the REPL exits; sockets of dead shells are removed when another REPL starts. `refresh-repl` rebinds the same path.
  - Implemented with a small patch to the vendored Rustyline (`ExternalPrinter::set_line`, delivered through the external-printer pipe).
- **tmux desktop-variable refresh.** When the REPL runs with `$TMUX` set, accepting a line first syncs `DISPLAY`, `WAYLAND_DISPLAY`, `HYPRLAND_INSTANCE_SIGNATURE`, `XDG_RUNTIME_DIR`, `DBUS_SESSION_BUS_ADDRESS`, `XDG_SESSION_ID`, `XDG_SESSION_TYPE`, and `XDG_CURRENT_DESKTOP` from tmux, so long-lived shells recover after a compositor restart.
  - Values are what a new pane would get: `tmux show-environment -g` overlaid with the pane's session environment (session values win, `-NAME` removes).
  - Only non-empty tmux values that differ are applied (process environment, plus the shell variable if one is set). Variables tmux lacks or has empty are left alone, never unset.
  - At most one query per second, one tmux call (~3ms) on a helper thread; if tmux does not answer within 200ms the command runs without it. Without `$TMUX` nothing happens.

- **Current implementation:**
  - `repl.mode`, `repl.bracketed_paste`, `repl.completion.mode`, `repl.prompt.command`, `repl.history.file`, and `repl.bind` update the Rustyline session.
  - `repl.completion.mode` accepts `fzf`, `list`, or `off`.
  - `repl.bind` maps keys to a small set of editing actions (move, kill-line, accept-line, history search, complete, insert text, comment-accept).
  - `btab` completion starts fzf on the last match.
  - fzf completion runs with multi-select; `ctrl-m` / `alt-m` toggle selection, `tab` / `btab` move, `ctrl-y` / `alt-y` select-all+accept.
  - `ctrl-a` / `alt-a` accept selections and insert a `PREFIX*` wildcard when multiple entries share a prefix; `ctrl-s` / `alt-s` do the same for suffixes (`*SUFFIX`).
  - Completion covers files/directories, `$VAR` names, and command names (builtins, functions, aliases, `$PATH` entries).
  - Filesystem completion pre-expands the current unquoted fragment with the configured expansion handler when it contains an enabled expansion character and the handler returns exactly one string; this lets `~/<tab>` complete as the expanded home path without hardcoding `~` in the REPL.
  - `complete add --exec PROGRAM MATCH...`, `complete list`, and `complete remove MATCH...` manage exact-match custom completion rules.
  - Custom rules run external handlers with `USH_COMP_LINE`, `USH_COMP_POINT`, `USH_COMP_WORD`, and `USH_COMP_CWORD`, then feed the handler's JSON string array through the normal completion UI.
  - `fzf` exit status 1 (no matches with `--exit-0`) is treated as a cancelled completion to avoid falling back to list mode.

### Startup Sourcing
- Before sourcing any startup files, the shell sets `SHELL=ush` and `USH_MODE` (`repl` or `script`).

The shell sources the first existing init file from this list:

1. `/etc/unshell/init`
2. `$XDG_CONFIG_HOME/unshell/init`
3. `$HOME/.config/unshell/init`
4. `$HOME/.unshell/init`

`./install.sh` will install `util/unshell_init` into `/etc/unshell/init` if it does not already exist.
The default init aliases installed helper commands such as `ush-quote` and `ush-tmpf` to their short names.
The default init registers `/usr/local/bin/ush-completion-handler` for `rmdir` when the handler exists, so `rmdir` completion lists directories rather than regular files.

Flags:
```bash
ush --norc          # skip all startup files
ush --rc /path/to/init  # only source this file
ush -c "cmd" [args...]  # run a command string
ush --restore /tmp/ush-state  # internal: restore repl state without sourcing rc
```

## Ambiguities / Open Questions
- **Else/loop semantics:** What syntax/behavior should `else`, `elif`, `for`, and `foreach` follow (indentation vs braces priorities, variable scoping, etc.)?
- **Control socket scope:** should `--ctl` grow more verbs (read the current line, insert at cursor, query busy/idle state), and should requests be allowed while a command runs (e.g. queued for the next prompt)?
- **tmux refresh list:** the mirrored variable list is fixed; should it be configurable (e.g. `set repl.tmux_env ...`), and should a variable tmux has explicitly removed be unset in the shell?
- **REPL completion testing:** Do we want a harness for automated REPL completion behavior (fzf/list modes), or accept unit-level coverage only?
