# spectacl

`spectacl` is a stateless Common Lisp CLI for querying and updating a running
Slynk image from the shell.

## Current Commands

The current first-pass command surface is:

- `quickstart`
- `signature <symbol>`
- `doc <symbol>`
- `describe <symbol>`
- `apropos <term>`
- `find-definition <symbol>`
- `find-refs <symbol>`
- `eval <form>`
- `list-symbols <file>`
- `symbol-info <symbol>`
- `list-package-symbols [--all] <package>`
- `methods <symbol>`
- `class-info <symbol>`
- `macroexpand [--all] <form>`
- `find-variable-refs <symbol> [--mode refs|sets|binds|all]`
- `list-packages`
- `loaded-systems`
- `replace-symbol [--recompile] <symbol> <new-form-file>`
- `insert-before [--recompile] <symbol> <new-form-file>`
- `insert-after [--recompile] <symbol> <new-form-file>`
- `recompile <symbol>`
- `recompile-file <file>`

All symbol-accepting commands support `package:symbol`, `package::symbol`, or
bare names resolved through `--package` (default `CL-USER`).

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
- `unsupported`
- `read-error`
- `compile-failed`
- `load-failed`
- `transport-failed`

Machine-readable coverage in this pass includes:

- `find-definition`, `find-refs`
- `symbol-info`, `list-package-symbols`, `methods`, `class-info`
- `macroexpand`, `find-variable-refs`, `list-packages`, `loaded-systems`
- `recompile`, `recompile-file`
- `replace-symbol`, `insert-before`, `insert-after`

Commands outside that set keep their existing text behavior and return an
explicit `unsupported` envelope under `--format lisp|json`.

## Layout

- `src/package.lisp`: package definition and exported entrypoints
- `src/main.lisp`: CLI entrypoint
- `src/source.lisp`: local source scanning and file helpers
- `src/query.lisp`: query command handlers and symbol-resolution helpers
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
- `tools/smoketest.ps1`: live smoke harness
- `tools/smoketest-client.lisp`: smoke client executed against a live image

## Prerequisites

- `sbcl`
- Quicklisp
- Qlot
- `go-task`
- PowerShell

Load the Qlot helper in your current PowerShell session:

```powershell
. .\tools\qlot.ps1
```

Then install project-local dependencies:

```powershell
qlot install
```

## Development Workflow

Print the CLI quickstart guide with:

```powershell
task run -- quickstart
```

Or through the built executable:

```powershell
.\spectacl.exe quickstart
```

Start the development image with:

```powershell
task dev
```

That runs `qlot exec sbcl --load dev.lisp`, loads the system, starts a Slynk
server on `localhost:4005`, and keeps the image alive.

Run the CLI wrapper with:

```powershell
task run -- --help
```

That now expands to:

```powershell
qlot exec sbcl --load run.lisp --end-toplevel-options --help
```

The `--end-toplevel-options` marker is required so SBCL passes the remaining
arguments through to `spectacl:main`.

For direct CLI execution without Task, use the same marker:

```powershell
qlot exec sbcl --load run.lisp --end-toplevel-options signature spectacl:main
```

## Build And Verification

Build the standalone executable with:

```powershell
task build
```

Run the unit suite with:

```powershell
task test
```

Run the live smoke test against a temporary local Slynk server with:

```powershell
task smoketest
```

The smoke test covers `eval`, `signature`, `find-definition`,
`recompile-file`, and `recompile`. If port `4005` is already occupied,
`tools/smoketest.ps1` will stop rather than reusing the existing listener.

## Standalone Executable

After `task build`, the generated executable is:

```text
spectacl.exe
```

Example:

```powershell
.\spectacl.exe --package spectacl signature main
```
