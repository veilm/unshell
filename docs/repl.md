# unshell REPL

- The REPL is powered by Rustyline (default build).
- It starts in vi mode and provides history, file completion, and lightweight highlighting.

- When output is captured (non-tty stdout), the REPL inserts an inverted `$` marker if the previous command did not end with a newline.
- When stdout is a tty, the REPL preserves tty semantics for interactive apps and does not capture output.

## Build Modes

- default build includes the REPL
- `./install.sh --no-repl` builds a minimal stdin loop

## History

Resolution order:

1. `USH_HISTFILE`
2. `HISTFILE`
3. `XDG_DATA_HOME/unshell/histfile`
4. `$HOME/.local/share/histfile`

- The REPL appends new entries to the history file so multiple sessions can share the same file without clobbering each other's updates.
- A REPL refresh carries its in-memory history into the new process. If the history file has been removed (for example, by temporary-file cleanup), the refreshed session can still navigate its earlier commands.

## Control Socket

- Each interactive REPL listens on `$XDG_RUNTIME_DIR/ush/PID.sock`.
- `ush --ctl PID set-line TEXT` replaces the line being edited; `ush --ctl PID run TEXT` also submits it.
- Requests fail with `shell is busy` unless that shell is at its prompt. See `docs/spec.md`.

## tmux Environment Refresh

- Inside tmux, accepting a line first refreshes the desktop session variables (`WAYLAND_DISPLAY`, `HYPRLAND_INSTANCE_SIGNATURE`, ...) from tmux's environment, at most once per second. See `docs/spec.md`.

## Startup Sourcing

- Startup sourcing applies to both REPL and script runs.
- See `docs/spec.md` for the order and flags.

- The default installer will drop a starter init at `/etc/unshell/init` if missing.
- It only prints a message when `USH_MODE=repl`.

## Completion

- default: `fzf` if present, list completion otherwise
- list completion: `set repl.completion.mode list`
- disable completion: `set repl.completion.mode off`
- use fzf: `set repl.completion.mode fzf`
- prompt command: `set repl.prompt.command 'echo "unshell> "'` (runs once per line)

- The REPL passes file, command, or variable candidates to `fzf` on stdin.
- It expects the same output shape as `fzf --print-query --expect=...` (key line, query line, then selected lines).
- fzf runs with multi-select enabled; toggle selections with `ctrl-m` / `alt-m`.
- `tab` / `btab` move the cursor down/up without toggling selection.
- `ctrl-y` / `alt-y` select all current matches and accept.
- `ctrl-a` / `alt-a` accept selections and insert a `PREFIX*` wildcard when multiple entries share a prefix.
- `ctrl-s` / `alt-s` accept selections and insert a `*SUFFIX` wildcard when multiple entries share a suffix.
- List mode uses prefix matching and auto-completes when there is a single candidate.
- If `fzf` exits with status 1 (no matches with `--exit-0`), completion is treated as cancelled and does not fall back to list mode.
- Shift-Tab (`btab`) triggers completion with the fzf cursor starting on the last match.
- Hidden entries (names starting with `.`) are excluded unless the completion fragment includes a `.` segment (for example `./`, `../`, or `.config`).
- Before filesystem completion lists entries, it may pass the current unquoted fragment through the configured expansion handler. If the handler returns exactly one string, completion uses that string as the filesystem base. For example, with the default `~` expansion enabled, `~/<tab>` completes inside the expanded home directory and inserts expanded paths.
- When completing inside quotes, the quoted fragment is used as the completion input.
- Completions inserted outside quotes preserve literal backslashes, dollar signs, and quotes in filenames. Names needing literal quoting use single-quoted spans, with embedded apostrophes in double-quoted spans.
- If the quote is still open, file completions close the quote and add a trailing space; directory completions keep the quote open.
- Variable completion triggers when the fragment starts with `$`, using the current shell/environment variable names.
- Command completion triggers in command position (first word of a pipeline segment) and looks at builtins, functions, aliases, and `$PATH`.
- Exact custom completion rules can be registered with `complete add --exec PROGRAM MATCH...`.
- A custom rule applies only when the words before the current fragment exactly match `MATCH...`.
- When a custom rule matches, unshell runs `PROGRAM MATCH...`, expects a JSON array of strings on stdout, and sends those candidates through the normal list/fzf flow using the current fragment as the query.
- The default installed init registers `/usr/local/bin/ush-completion-handler` for `rmdir`, so when that handler is installed, `rmdir <tab>` offers only directories.

Example:

```bash
complete add --exec my-unshell-complete git diff
```

If the REPL line is:

```bash
git diff sr
```

and the cursor is at the end when `tab` is pressed, unshell runs:

```bash
my-unshell-complete git diff
```

with:

```text
USH_COMP_LINE=git diff sr
USH_COMP_POINT=11
USH_COMP_WORD=sr
USH_COMP_CWORD=2
```

If the handler prints:

```json
["src/main.rs", "src/repl.rs", "tests/integration.rs"]
```

then the REPL offers the `src/...` matches for selection.

## Highlighting

- strings (`'...'` / `"..."`)
- built-ins and control keywords (`if`, `for`, `foreach`, `set`, etc.)
- comments starting with `#` when preceded by whitespace

## Settings (REPL-only)

```bash
set repl.mode vi
set repl.mode emacs

set repl.completion.mode fzf
set repl.completion.mode list
set repl.completion.mode off

set repl.history.file default
set repl.history.file /tmp/ush-history

set repl.prompt.command 'echo "unshell> "'
set repl.prompt.command off

set repl.bracketed_paste on
set repl.bracketed_paste off

set repl.bind ctrl-e end-of-line
set repl.bind alt-f forward-word
set repl.bind tab complete
set repl.bind btab complete
set repl.bind left backward-word
set repl.bind right forward-word
set repl.bind ctrl-k kill-line
set repl.bind ctrl-a beginning-of-line
set repl.bind ctrl-e end-of-line
set repl.bind esc accept-line

complete add --exec my-unshell-complete git diff
complete list
complete remove git diff
```

- In vi mode, `#` defaults to `comment-accept` unless overridden by a custom binding.

- `set repl.history.file default` recomputes the history path using the resolution order above, even if it was already using the default path.

## Hooks

- If a function named `unshell_after_command_input` is defined, the REPL calls it after history is updated and before the command executes.
- The raw input line is passed as `$1`.

## Key Names

- letters with modifiers: `ctrl-a`, `alt-f`
- arrows: `left`, `right`, `up`, `down`
- `tab`, `btab`, `enter`, `esc`, `backspace`

## Binding Actions

- `backward-word`
- `forward-word`
- `beginning-of-line`
- `end-of-line`
- `kill-line`
- `accept-line`
- `history-search-backward`
- `history-search-forward`
- `complete`
- `comment-accept` (submit line with `# ` prepended when in vi normal mode)
- `insert:TEXT` or `insert TEXT`

To remove a binding:

```bash
set repl.bind ctrl-e off
```

Bracketed paste defaults to off in vi mode and on in emacs mode; use `set repl.bracketed_paste on|off` to override.
