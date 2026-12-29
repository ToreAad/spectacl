---
name: spectacl
description: Query and change a running Common Lisp (SBCL) image through its Slynk server with the spectacl CLI. Use when working on Common Lisp code that is loaded in a live image (a SLY/SLIME session, a dev server, any Slynk port) to find definitions, callers, arglists, classes, slots, macro expansions or a system's files, to evaluate forms and verify changes, to inspect a debugger stop, or to reload code without restarting. Prefer it to grep when the question is about what the image has loaded.
---

# spectacl: a shell CLI onto a live Lisp image

Each call connects to a Slynk server, runs one command and exits.

## Connect

```shell
spectacl ping          # which image, package and Lisp
```

- The target is `localhost:4005` unless `SPECTACL_HOST`, `SPECTACL_PORT` and
  `SPECTACL_PACKAGE` or the flags `--host`, `--port`, `--package` say otherwise.
  Check the project's CLAUDE.md or AGENTS.md for its port.
- **Global flags go before the command**: `spectacl --port 4101 ping`.
- Write port numbers literally; permission checkers may refuse `$VARIABLES`.
- "Connection refused" means no image is listening there. Say so, or start the
  project's dev image if that is part of the task. Do not guess at ports.
- If `spectacl` is not on PATH, try the project's `nix develop` shell, or
  `nix run ~/src/spectacl -- ping` (the path of the spectacl checkout).

## Ask the image before grepping

| Question                          | Command                                             |
|-----------------------------------|-----------------------------------------------------|
| What is this symbol?              | `symbol-info pkg:name` (start here)                |
| Arglist / docstring / everything  | `signature`, `doc`, `describe pkg:name`             |
| Where is it defined?              | `--format json find-definition pkg:name`           |
| Who calls it?                     | `find-refs pkg:name`                               |
| Who reads, sets or binds a global?| `find-variable-refs 'pkg:*var*'`                   |
| Find a symbol by part of its name | `apropos substring`                                |
| What does a package export?       | `list-package-symbols pkg` (`--all`: internals too)  |
| Which files make up a system?     | `system-files system` (includes the .asd)          |
| Methods of a generic function     | `methods pkg:generic`                              |
| A class's slots / subclasses      | `class-info pkg:class`, `subclasses pkg:class`    |
| Class / slot values of an object  | `class-of '(form)'`, `slots '(form)'`             |
| Source of a function in a table   | `find-source '(gethash "/x" pkg::*routes*)'`       |
| What does a macro expand to?      | `macroexpand '(pkg:macro ...)'` (`--all`: fully)     |

- Symbols are `pkg:name`, `pkg::name` (internal) or a bare name resolved in
  `--package` (default `CL-USER`).
- In text output, the number in `file:number` is a **character offset, not a
  line**. Use `--format json` to get `line`.
- "Symbol not found" exits 0. Read the output, not only the exit code.
- Grep is still right for comments, strings and files that are not loaded.

## Evaluate

```shell
spectacl --package my-app eval '(length *jobs*)'
spectacl --package my-app --format json eval --stdin <<'EOF'
(let ((job (first *jobs*)))
  (list job (job-status job)))
EOF
```

- `eval` takes exactly one form. Use `--stdin` when shell quoting gets awkward.
- JSON gives `result.values` (printed with `prin1`) and `result.output` separately.
- An unhandled error is reported, aborted and exits 1; the image is not left
  in the debugger.
- Calls time out after 5 minutes. Pass `--timeout-ms 10000` for forms that might
  block. A timed-out form may still be running in the image.
- Output is cut to 200 lines, keeping head and tail; `--max-output all` shows it all.

`eval` runs in the user's live image and can change its state, so look with the
query commands first. When asked only to investigate, add `--read-only`: it
refuses `eval`, `class-of`, `slots`, `find-source`, `macroexpand`, recompiles and edits.
Do not use `eval` to get around a command the user's permissions refused.

## Change code

Keep the file and the image in step: edit the file, load it, then check it.
If the project has its own reload command, use that instead.

```shell
spectacl recompile-file src/jobs.lisp        # after ordinary file edits
spectacl recompile my-app::run-job           # one existing definition, from its file
spectacl replace-symbol --diff my-app::run-job new.lisp       # preview only
spectacl replace-symbol --recompile --rollback-on-compile-failure my-app::run-job new.lisp
```

- The new-form file holds exactly one top-level form; `--stdin` works too.
- **`insert-before` and `insert-after` do not load the inserted form**, even with
  `--recompile`, which recompiles the neighbouring definition. Run
  `recompile-file` after an insert, before using the form.
- After a file is edited without loading it, `recompile` and the edit commands
  find a definition by its name. If one answers "Cannot confirm the definition",
  nothing was changed: run `recompile-file` on that file, then retry.
- `defvar` keeps its existing value on reload; `defparameter` is reset.
- A new file must also be added to the system's `.asd`.
- Then verify: `eval` a call to the changed code, and run the project's tests.

## A debugger stop in the image

When the user's image is stopped in the debugger, for example from SLY:

```shell
spectacl debugger-attach           # prints a session id such as dbg-1
spectacl condition-info dbg-1
spectacl backtrace dbg-1
spectacl frame-locals dbg-1 0
```

`frame-source dbg-1 0` and `restarts dbg-1` work the same way. These only look;
leave choosing a restart to the user.

`spectacl -h` lists every command and option.
