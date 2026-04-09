# spectacl

`spectacl` is a small Common Lisp application scaffold built with SBCL, ASDF, Qlot, and Task.

## Layout

- `src/package.lisp`: package definition and exported entrypoints
- `src/main.lisp`: application code
- `spectacl.asd`: ASDF system definition
- `dev.lisp`: development entrypoint
- `build.lisp`: build script for a standalone executable
- `run.lisp`: application entrypoint wrapper for CLI execution
- `test.lisp`: unit-test entrypoint for the ASDF test system
- `Taskfile.yml`: `task dev`, `task run`, `task build`, `task test`, and `task smoketest`
- `tests/`: FiveAM unit tests
- `tools/qlot.ps1`: PowerShell helper for `qlot init`, `qlot install`, and `qlot exec`
- `qlfile`: project dependencies managed by Qlot

## Prerequisites

This project expects:

- `sbcl`
- Quicklisp
- Qlot
- `go-task`
- PowerShell

The helper script looks for Quicklisp at:

```powershell
$HOME\quicklisp\setup.lisp
```

## Install Dependencies

Load the helper in your current PowerShell session:

```powershell
. .\tools\qlot.ps1
```

Install project-local dependencies with:

```powershell
qlot install
```

## Run In Development

Start the development entrypoint with:

```powershell
task dev
```

That runs `qlot exec sbcl --load dev.lisp`. By default, `dev.lisp` loads the system, runs `spectacl:start-dev`, starts a Slynk server on `localhost:4005`, and keeps the process alive.

## Run

Run the main application entrypoint with:

```powershell
task run -- --help
```

That runs `qlot exec sbcl --load run.lisp -- {{.CLI_ARGS}}`, loads the ASDF system, and exits with the status code returned by `spectacl:main`.

## Build

Build a standalone executable with:

```powershell
task build
```

That runs `qlot exec sbcl --load build.lisp` and produces:

```text
spectacl.exe
```

## Test

Run unit tests with:

```powershell
task test
```

That runs `qlot exec sbcl --script test.lisp` and executes the `spectacl/tests`
ASDF test system with FiveAM.

## Entry Points

- `spectacl:main`: main application entrypoint
- `spectacl:start-dev`: development startup entrypoint

## Direct Qlot Usage

Task does not replace `qlot`. For direct commands, load the helper and use:

```powershell
qlot exec sbcl --load dev.lisp
```

For direct CLI execution without Task:

```powershell
qlot exec sbcl --load run.lisp -- --help
```

For unit tests without Task:

```powershell
qlot exec sbcl --script test.lisp
```
