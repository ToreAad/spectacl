# spectacl

`spectacl` is a stateless Common Lisp CLI for querying and updating a running
Slynk image from the shell.

## Current Commands

The current first-pass command surface is:

- `quickstart`
- `ping`
- `image-info`
- `capabilities`
- `signature <symbol>`
- `doc <symbol>`
- `describe <symbol>`
- `apropos <term>`
- `find-definition <symbol>`
- `find-refs <symbol>`
- `find-source <form>`
- `eval [--stdin] <form>`
- `list-symbols <file>`
- `symbol-info <symbol>`
- `list-package-symbols [--all] <package>`
- `methods <symbol>`
- `class-info <symbol>`
- `class-of <form>`
- `slots <form>`
- `subclasses <class>`
- `macroexpand [--all] <form>`
- `find-variable-refs <symbol> [--mode refs|sets|binds|all]`
- `list-packages`
- `loaded-systems`
- `file-definitions <file>`
- `system-files <system>`
- `replace-symbol [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] [--stdin] <symbol> [<new-form-file>]`
- `insert-before [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] [--stdin] <symbol> [<new-form-file>]`
- `insert-after [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] [--stdin] <symbol> [<new-form-file>]`
- `recompile <symbol>`
- `recompile-file <file>`

All symbol-accepting commands support `package:symbol`, `package::symbol`, or
bare names resolved through `--package` (default `CL-USER`).

`system-files <system>` lists the system definition file (`.asd`, from
`asdf:system-source-file`) followed by the component files, so an agent that
adds a file to a system finds the `.asd` to edit.

## Connection Target

The target image and default package come from, in increasing precedence:

1. built-in defaults: `localhost`, `4005`, `CL-USER`
2. environment variables: `SPECTACL_HOST`, `SPECTACL_PORT`, `SPECTACL_PACKAGE`
3. command-line flags: `--host`, `--port`, `--package`

The same precedence applies to `SPECTACL_TIMEOUT_MS` (`--timeout-ms`) and
`SPECTACL_MAX_OUTPUT` (`--max-output`).

Empty variables are ignored; an invalid `SPECTACL_PORT` is a usage error that
names the variable. A process that launches an agent can export
`SPECTACL_PORT=4101` once, so the agent runs plain `spectacl eval ...` (useful
when its permission checker refuses commands containing `$VARIABLES`).
`quickstart` prints the resolved target and where each part came from, and
connection and timeout errors name the host and port they tried.

Edit commands also support preview-only safety flags:

- `--dry-run` reports what would change without writing
- `--diff` is a preview-only unified diff
- `--rollback-on-compile-failure` is opt-in and only valid with `--recompile`.
  Slynk loads a form even when its compilation failed, so after restoring the
  file `replace-symbol` also recompiles the original form; a failed
  `insert-before`/`insert-after` form stays loaded in the image
- `--recompile` compiles the form in the package of the file's preceding
  `(in-package ...)` and records its real position, so `find-definition`
  keeps pointing at it
- `--stdin` reads exactly one top-level form from standard input for `eval` and edit commands

## Finding The Source Of A Function Value

`find-source <form>` evaluates the form in the image and, when the value is a
function (named, anonymous or a closure), reports where it was defined, with
the same source-location shape as `find-definition`. That reaches handlers,
renderers and callbacks kept in tables, which have no name to look up:

```shell
spectacl find-source '(gethash "/tab/kanban/add" my-app::*routes*)'
spectacl --format json find-source '(my-app::route-function (my-app::find-route :post "/x"))'
```

A value that is not a function gives status `not-found` (reason
`not-a-function`, exit 0); a function without recorded source (typed at a
REPL, built with `compile nil`) gives `no-source` (exit 0). An error while
evaluating the form gives `eval-error` and a form that does not read gives
`read-error` (exit 1). The location comes from Slynk's
`find-source-location`, i.e. SBCL's recorded debug source.

## Read-Only Mode

`--read-only` (or `SPECTACL_READ_ONLY=1`; `0`, `false`, `no`, `off` and empty
mean off) lets an agent inspect an image without running code through
spectacl. No flag turns it off once the variable is set. These commands are
refused with status `refused` (reason `read-only`) and exit code 1, before
anything is sent to the image:

- `eval`: evaluates arbitrary code
- `class-of`, `slots`, `find-source`: evaluate their form argument
- `macroexpand`: runs macro functions, which can execute arbitrary code
- `recompile`, `recompile-file`: compile and load code
- `replace-symbol`, `insert-before`, `insert-after`: edit source files

Everything else stays available: `quickstart`, `ping`, `image-info`,
`capabilities`, `signature`, `doc`, `describe`, `apropos`,
`find-definition`, `find-refs`, `symbol-info`, `list-package-symbols`,
`methods`, `class-info`, `subclasses`, `find-variable-refs`,
`list-packages`, `loaded-systems`, `file-definitions`, `system-files`,
`list-symbols` and the debugger inspection commands (`debugger-attach`,
`backtrace`, `frame-locals`, `frame-source`, `restarts`, `condition-info`).
These pass names as strings and never read user text with the Lisp reader in
the image, though printing results can still run `print-object` methods.

Read-only mode guards against agent and operator mistakes and lets a
permission allowlist grant introspection without `eval`. It is not a security
boundary: anyone who can reach the Slynk port can run any code directly.

## Output Formats

`text` remains the default for shell use. Core query, introspection,
recompile, and edit commands also support:

- `--format lisp`
- `--format json`

Machine-readable output uses one shared envelope:

```lisp
(:ok t
 :command "symbol-info"
 :status :ok
 :result (:symbol "SPECTACL:MAIN"
          :source (:file "src/main.lisp" :offset 1 :line 1 :column 1)))
```

```json
{"ok":true,"command":"symbol-info","status":"ok","result":{"symbol":"SPECTACL:MAIN","source":{"file":"src/main.lisp","offset":1,"line":1,"column":1}}}
```

The normalized status set is:

- `ok`
- `not-found`
- `no-source`
- `stale-source`
- `unsupported`
- `read-error`
- `eval-error`
- `debugger`
- `refused`
- `compile-failed`
- `load-failed`
- `transport-failed`

Machine-readable coverage in this pass includes:

- `eval`
- `ping`, `image-info`, `capabilities`
- `find-definition`, `find-refs`, `find-source`
- `symbol-info`, `list-package-symbols`, `methods`, `class-info`
- `class-of`, `slots`, `subclasses`
- `macroexpand`, `find-variable-refs`, `list-packages`, `loaded-systems`
- `file-definitions`, `system-files`
- `recompile`, `recompile-file`
- `replace-symbol`, `insert-before`, `insert-after`

Commands outside that set keep their existing text behavior and return an
explicit `unsupported` envelope under `--format lisp|json`.

`value` in `symbol-info` and `slots` is the value's printed text (a string),
as in `eval`: `"100"`, `"1/3"`, `"#S(POINT :X 1 :Y 2)"`. Text that a query
prints in the image is dropped; only `eval` reports output.

### eval envelope

Under `--format lisp|json`, `eval` reads one form in the image (in
`--package`), evaluates it, and reports each value printed with `prin1` (a
list, so multiple values stay separate) and everything the form wrote to
`*standard-output*` and `*error-output*` as `output`:

```json
{"ok":true,"command":"eval","status":"ok","result":{"values":["3"],"output":""}}
```

`(values)` gives `"values":[]`. An error the form does not handle stops the
evaluation and is reported with status `eval-error` and exit code 1, with the
condition's type, message and the restarts that were available when it was
signalled; output printed before the error is kept:

```json
{"ok":false,"command":"eval","status":"eval-error","reason":"error-signalled","message":"boom",
 "result":{"values":[],"output":"","condition":{"type":"COMMON-LISP:SIMPLE-ERROR","message":"boom",
 "restarts":[{"name":"SLYNK::RETRY","description":"Retry SLY evaluation request."}, ...]}}}
```

A form that cannot be read in the image (unknown package, unbalanced
parentheses) gives status `read-error` with the same `condition` shape. When
`--max-output` cuts the output or a value, the result also has
`"truncated":true`.

The text format uses the same wrapper: it prints the output, then each value
(printed with `prin1`, one per line, `; No value` for none), so text, Lisp and
JSON agree on the values and `--max-output` is the only cut (Slynk's own echo,
which elides strings longer than 200 characters, is not used). The one
difference is errors: text `eval` does not catch them, so an unhandled error
enters the debugger and is reported as described below.

### Debugger stops and timeouts

If a request makes the image enter the debugger (an unhandled error in text
`eval`, `break`, `invoke-debugger`, or any other command's remote form),
spectacl does not wait for a human. It reports the condition, the available
restarts and the top backtrace frames, invokes the request's abort restart so
no debugger is left waiting in the image, and exits 1. Under
`--format lisp|json` this is status `debugger` (reason `debugger-entered`) with
`condition` (`message`, `type`), `restarts`, `frames` and `"aborted":true`.

Every remote call has a default timeout of 5 minutes (`--timeout-ms <ms>`,
`SPECTACL_TIMEOUT_MS`; `none` disables it). A timeout ends the command with a
`transport-failed` / `timeout` result; the evaluation itself may still be
running in the image.

### Files edited since they were loaded

The image remembers where a definition was when its file was loaded. After
the file is edited without loading it again, that place can hold a different
form. `recompile`, `replace-symbol`, `insert-before` and `insert-after`
therefore check that the form there names the symbol; if it does not, they
use the one top-level `def...` form in the file that does. `find-definition`
and `symbol-info` report that form's location too.

When neither works (a definition made by a form that does not name it, such
as a `defstruct` accessor, in a file that changed after it was loaded), the
command changes nothing and exits 1 with status `stale-source` (reason
`definition-not-confirmed`). `recompile-file <file>` brings the image and the
file back in step.

### Output limits

`eval` (output and each value, separately) and `describe` cut long text to 200
lines and 20,000 characters by default, keeping the head and the tail around a
note such as `[... 9800 lines cut; use --max-output all to see everything ...]`.
`--max-output <n>` sets the limit to `n` lines and `100*n` characters;
`--max-output all` (or `SPECTACL_MAX_OUTPUT=all`) turns it off. Because output
and value are cut separately, a long compile log cannot hide the value.

## Usage Log

Set `SPECTACL_USAGE_LOG=<path>` to append one JSON line per invocation, for
example from the process that launches an agent:

```json
{"time":"2026-11-20T21:04:05Z","command":"eval","status":"ok","exit":0,"duration-ms":412,"format":"text"}
```

`status` is the result's status when the command produced one (also in text
mode), otherwise `ok`, `usage-error`, `transport-failed`, `debugger` or
`error`; `command` is `null` when the command line did not parse. Arguments
are never logged. Nothing is written when the variable is unset or empty, and
a log that cannot be written never fails the command. The log exists to see
which commands agents and people actually use before growing the command
surface (backlog 018).

## Capability Detection

`capabilities` reports both local and image-scoped discovery support.

- `file-discovery` covers `file-definitions`
- `identity` covers `ping` and `image-info`
- `system-discovery` covers `loaded-systems` and `system-files`
- `source-locations` covers `find-definition`, `symbol-info` and `find-source`
- `class-introspection` covers `methods`, `class-info`, `class-of`, `slots`, and `subclasses`
- `variable-xref` covers `find-variable-refs`
- `debugger` covers `debugger-attach`, `backtrace`, `frame-locals`, `frame-source`, `restarts`, and `condition-info`

Unavailable image capabilities are reported explicitly with reasons such as
missing ASDF, missing MOP support, or missing Slynk debugger/xref support.

## Layout

- `src/package.lisp`: package definition and exported entrypoints
- `src/main.lisp`: CLI entrypoint
- `src/source.lisp`: local source scanning and file helpers
- `src/query.lisp`: query command handlers and symbol-resolution helpers
- `src/eval.lisp`: `eval`, including the structured eval wrapper
- `src/structured.lisp`: structured introspection and discovery command handlers
- `src/recompile.lisp`: recompilation command handlers
- `src/edit.lisp`: local source editing command handlers
- `src/transport.lisp`: low-level Slynk transport
- `spectacl.asd`: ASDF system definition
- `dev.lisp`: development entrypoint that starts Slynk on `localhost:4005`
- `run.lisp`: SBCL wrapper for `spectacl:main`
- `build.lisp`: standalone executable builder
- `test.lisp`: FiveAM unit-test entrypoint
- `tests/`: unit tests
- `tests/fixtures/risky-live-image/`: ASDF fixture project used by unit and smoke coverage
- `skills/spectacl/`: Claude Code skill that teaches agents to use spectacl
- `tools/smoketest.ps1`: Windows live smoke harness
- `tools/smoketest.sh`: Linux live smoke harness (Qlot)
- `tools/smoketest-local.sh`: smoke harness with the `sbcl` on `PATH`, used by Nix
- `tools/smoketest-client.lisp`: smoke client executed against a live image

## Claude Code Skill

`skills/spectacl/SKILL.md` tells Claude Code when and how to use spectacl.
Register it for all your projects by linking it, from the repository root:

```shell
ln -s "$PWD/skills/spectacl" ~/.claude/skills/spectacl
```

The skill needs `spectacl` on `PATH` (or Nix, to run it from a checkout). It
does not pre-approve any commands: allowing `spectacl` in an agent's
permissions also allows `eval`, unless `SPECTACL_READ_ONLY=1` is set.

## Prerequisites

- `sbcl`
- Quicklisp
- Qlot
- `go-task`
- PowerShell on Windows
- Bash and `timeout` on Linux

On Windows, load the Qlot helper in your current PowerShell session:

```powershell
. .\tools\qlot.ps1
```

On Linux, use the `qlot` command available on `PATH`.

Install project-local dependencies:

```shell
qlot install
```

## Nix

On Linux and macOS, Nix replaces Quicklisp, Qlot and the PowerShell helpers:
dependencies come from nixpkgs.

```shell
nix build                 # ./result/bin/spectacl
nix run . -- --help       # run without installing
nix develop               # sbcl with fiveam and slynk, plus go-task
nix flake check           # builds the executable, runs the unit tests and the smoke test
nix run .#smoketest       # live smoke test against dev.lisp on a free port
```

Inside `nix develop`, the Lisp entry points work without Qlot:
`sbcl --load dev.lisp`, `sbcl --load test.lisp`, `sbcl --load build.lisp`,
and `bash tools/smoketest-local.sh` (the smoke test the flake app and check
run). `dev.lisp` listens on `SPECTACL_PORT` (default 4005; `0` picks a free
port and prints it).

Other flakes can use `packages.<system>.default` or `overlays.default`.

## Development Workflow

Print the CLI quickstart guide with:

```shell
task run -- quickstart
```

Or through the built executable:

```powershell
.\spectacl.exe quickstart
```

```shell
./spectacl quickstart
```

Start the development image with:

```shell
task dev
```

That runs `qlot exec sbcl --load dev.lisp`, loads the system, starts a Slynk
server on `localhost:4005`, and keeps the image alive.

Run the CLI wrapper with:

```shell
task run -- --help
```

That now expands to:

```shell
qlot exec sbcl --load run.lisp --end-toplevel-options --help
```

The `--end-toplevel-options` marker is required so SBCL passes the remaining
arguments through to `spectacl:main`.

For direct CLI execution without Task, use the same marker:

```shell
qlot exec sbcl --load run.lisp --end-toplevel-options signature spectacl:main
```

Useful first checks against a live image:

```shell
qlot exec sbcl --load run.lisp --end-toplevel-options ping
qlot exec sbcl --load run.lisp --end-toplevel-options image-info
qlot exec sbcl --load run.lisp --end-toplevel-options capabilities
qlot exec sbcl --load run.lisp --end-toplevel-options system-files spectacl
qlot exec sbcl --load run.lisp --end-toplevel-options file-definitions src/main.lisp
qlot exec sbcl --load run.lisp --end-toplevel-options class-of "(make-instance 'my-app:job)"
qlot exec sbcl --load run.lisp --end-toplevel-options slots "(make-instance 'my-app:job)"
```

## Build And Verification

Build the standalone executable with:

```shell
task build
```

Run the unit suite with:

```shell
task test
```

The unit suite includes fixture-backed checks against
`tests/fixtures/risky-live-image/`, a small ASDF project that covers macros,
macro-generated functions, generic functions and methods, special variables,
classes, slots, package boundaries, and multi-file load order. It also verifies
structured JSON and Lisp envelopes for deterministic failure paths including
missing symbols, missing source locations, source read errors, compile failures,
load failures, and transport failures.

Run the live smoke test against a temporary local Slynk server with:

```shell
task smoketest
```

The smoke test runs in groups (`SPECTACL_SMOKETEST_ONLY=debugger,foreign-features`
selects some; see `*smoke-groups*` in `tools/smoketest-client.lisp`). It
pushes a feature from a package spectacl does not have onto `*features*` and
then runs `ping` and `eval`s that change `*features*` (the CFFI-FEATURES
regression), checks `eval --format json` values, output and errors, that
text `eval` prints a 400-character string in full, `--max-output`, and that an `eval` entering the debugger fails within seconds
and leaves no worker thread waiting. It loads the fixture ASDF system into the
temporary Slynk image and covers `ping`, `image-info`, `capabilities`,
`system-files`, `symbol-info`,
`methods`, `class-info`, `class-of`, `slots`, `subclasses`, `macroexpand`,
`find-variable-refs`, `find-source`, `eval`, `signature`, `find-definition`,
`recompile-file`, `recompile`, and `replace-symbol` including stdin-based
replacement and rollback-on-compile-failure. With `task smoketest`, if port
`4005` is already occupied the smoke harness stops rather than reusing the
existing listener; the Nix smoke test (`nix run .#smoketest`, `nix flake
check`) starts its image on a free port instead.

Debugger and low-level transport coverage is intentionally split. Deterministic
debugger states such as no active debugger, missing sessions, frame source
without source, and structured debugger envelopes are unit-tested. Transport
malformed headers, partial responses, protocol parse failures, timeout behavior,
and machine-readable transport envelopes are also unit-tested. Manual live
debugger checks are still useful for interactive stops with real restarts,
locals, frame source, and condition data because those states are brittle to
create repeatably in the smoke harness.

## Standalone Executable

After `task build`, the generated executable is:

```text
spectacl.exe
```

Example:

```powershell
.\spectacl.exe --package spectacl signature main
```

On Linux, `task build` generates:

```text
spectacl
```

Example:

```shell
./spectacl --package spectacl signature main
```

## Licence

MIT; see `LICENSE`.
