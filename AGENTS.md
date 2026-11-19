# Repository Guidelines

## Project Structure & Module Organization

`spectacl` is a small Common Lisp scaffold targeting SBCL. Keep source in `src/`: `src/package.lisp` defines the package and exports, and `src/main.lisp` holds application entrypoints. `spectacl.asd` declares the ASDF system in serial load order. `dev.lisp` is the development entrypoint, `build.lisp` builds the executable, `Taskfile.yml` wraps common commands, and `design.md` is the implementation spec. PowerShell helper scripts live in `tools/`. Planned work lives in `backlog/`: one org file per item, indexed by epic in `backlog/README.org`.

## Build, Test, and Development Commands

Load the Qlot helper first in PowerShell:

```powershell
. .\tools\qlot.ps1
```

- `qlot install`: install project-local Lisp dependencies.
- `task dev`: run `qlot exec sbcl --load dev.lisp` and start the development image.
- `task run -- --help`: run the CLI entrypoint through `run.lisp`. The Task wrapper uses SBCL's `--end-toplevel-options` marker so arguments reach `spectacl:main`.
- `task build`: run `qlot exec sbcl --load build.lisp` and produce `spectacl.exe`.
- `task test`: run the FiveAM unit suite through `test.lisp`.
- `task smoketest`: run the live smoke harness against a temporary local Slynk server.
- `qlot exec sbcl --load dev.lisp`: direct dev entrypoint without Task.
- `qlot exec sbcl --load run.lisp --end-toplevel-options --help`: direct CLI invocation without Task.

## Coding Style & Naming Conventions

Use idiomatic Common Lisp with simple top-level forms and package-qualified exports. Keep package definitions in `src/package.lisp` and implementation in `src/main.lisp` or new files added to `spectacl.asd` in load order. Prefer lowercase file names, hyphenated Lisp symbol names, and concise `defun` entrypoints such as `start-dev`. Match the existing formatting style and keep output explicit with forms like `finish-output` when printing CLI responses.

## Testing Guidelines

Use `task test` for unit coverage and `task smoketest` for a live end-to-end check against a Slynk image. Place unit tests under the top-level `tests/` directory, keep names aligned with the source file they cover, and prefer smoke tests that exercise CLI behavior through the SBCL/Qlot entrypoints.

## Commit & Pull Request Guidelines

Git history is currently minimal; the existing subject is `init`. Use short, imperative commit subjects like `Add symbol-info command` or `Document host and port flags`. For pull requests, include the behavioral change, affected commands or files, and any README or `design.md` updates required to keep the spec aligned with implementation.

## Architecture Notes

Treat `design.md` as the source of truth for CLI behavior. `spectacl` is intended to be a stateless CLI that connects to a running Slynk/Swank image, defaulting to `localhost:4005`.
