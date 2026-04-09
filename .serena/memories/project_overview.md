# spectacl overview
- Purpose: CLI tool for querying and editing a running Common Lisp image from the shell, intended to expose runtime information and structured edits to local coding agents.
- Current status: scaffold project; source currently exports `spectacl:main` and `spectacl:start-dev` with placeholder implementations.
- Tech stack: Common Lisp, SBCL, ASDF, Qlot, Task, PowerShell on Windows.
- Runtime integration target from design: Slynk/Swank protocol against a running SBCL image.
- Repo structure: `src/package.lisp` package/export definitions, `src/main.lisp` app entrypoints, `spectacl.asd` system definition, `dev.lisp` development entrypoint, `build.lisp` build script, `Taskfile.yml` task runner config, `tools/qlot.ps1` Qlot helper, `design.md` product/design spec.
- Packaging intent from design: distributable as a single script or standalone executable; README currently documents building `spectacl.exe`.