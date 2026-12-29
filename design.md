# spectacl — Design Document

## Overview

`spectacl` is a CLI tool for querying and editing a running Common Lisp image
from the command line. Its primary use case is to expose runtime information
(function signatures, docstrings, source locations, cross-references) and
structured editing capabilities to local coding agents such as Claude Code or
Codex, which operate via shell subprocesses rather than MCP.

The tool is written in Common Lisp and targets SBCL. It communicates with a
running image over the Slynk (SLY) or Swank (SLIME) socket protocol.

---

## Motivation

Common Lisp IDEs like SLY and SLIME derive their intelligence from a live
image rather than static analysis. A coding agent operating on a CL codebase
needs the same runtime information — argument lists, docstrings, source
locations, cross-references — that a human developer gets through their editor.
`spectacl` bridges this gap by making the running image queryable as a plain
CLI tool.

---

## Architecture

``` 
spectacl [--host <host>] [--port <port>] [--package <pkg>] <command> <argument>
      │
      │  Slynk/Swank wire protocol (TCP, default localhost:4005)
      │
      ▼
Running CL image (SBCL + SLY/SLIME)
      │
      ├── slynk:find-definitions      — source locations
      ├── swank-backend:arglist       — argument lists
      ├── slynk:xref                  — cross-references
      ├── slynk:compile-string-for-emacs — recompilation
      └── cl:describe / cl:documentation — docstrings
```

The tool sends evaluation requests over the Slynk wire protocol and prints
results to stdout. It is intentionally stateless — each invocation opens a
connection, sends one request, reads the response, and exits.

Connection targeting is explicit at the CLI layer:

- `--host <host>` selects the Slynk/Swank server host, default `localhost`
- `--port <port>` selects the Slynk/Swank server port, default `4005`
- `--package <pkg>` selects the default package for bare symbols
- `--format text|lisp|json` selects human or machine-readable output,
  defaulting to `text`
- `--timeout-ms <ms|none>` bounds every remote call, default 5 minutes
- `--read-only` (or `SPECTACL_READ_ONLY=1`) refuses commands that run code
  or edit files (`eval`, `class-of`, `slots`, `find-source`, `macroexpand`,
  recompile and edit commands) with status `refused`. It guards against
  mistakes; it is not a security boundary against anyone who can reach the
  Slynk port
- `--max-output <n|all>` cuts relayed text (`eval`, `describe`) to `n` lines
  and `100*n` characters, default 200, keeping head and tail

`--host`, `--port` and `--package` can also be given once through the
environment as `SPECTACL_HOST`, `SPECTACL_PORT` and `SPECTACL_PACKAGE`.
Precedence is built-in default < environment variable < command-line flag;
empty variables are ignored. `quickstart` prints the resolved target, and
connection errors name the host and port they tried.

This keeps the common local setup zero-config while still allowing agents to
connect to a non-default image when needed.

### Wire Protocol

Slynk/Swank uses a simple length-prefixed protocol:

- Each message is prefixed with a 6-character hex string encoding the payload
  length.
- The payload is a Lisp S-expression.
- Requests use the `:emacs-rex` form wrapping a `swank:eval-and-grab-output`
  call.
- Responses are scanned for a `:return` form containing `:ok` followed by two
  strings: output and value.

### Image Setup

The running image must have Slynk started on a known port:

```lisp
(slynk:create-server :port 4005 :dont-close t)
```

By default, `spectacl` connects to `localhost:4005`, so this is typically done
in the user's init file or project startup script on the same machine.

If the image is listening on another interface or port, the CLI invocation must
specify it explicitly:

```bash
spectacl --host 192.168.1.50 --port 4006 signature my-project:process-batch
```

---

## Package Resolution

All symbol-accepting commands support three qualification styles:

| Style | Example | Resolution |
|---|---|---|
| Fully qualified external | `my-project:foo` | `find-symbol` in named package |
| Fully qualified internal | `my-project::foo` | `find-symbol` in named package |
| Unqualified | `foo` | `find-symbol` in `*package*` (default `CL-USER`) |

A `--package <pkg>` flag overrides the default package for unqualified symbols,
allowing an agent to establish a working package context without qualifying
every symbol.

Package resolution is independent of transport targeting. `--host` and `--port`
select which image to connect to; `--package` selects how bare symbol names are
resolved inside that image.

The resolution logic is evaluated inside the image as a sub-form composed into
each query, not parsed client-side. This ensures the image's own `find-package`
and `find-symbol` semantics apply correctly.

---

## Commands

### Output Contract

`text` is the default human-facing mode. For the current high-value command
set, `--format lisp` and `--format json` use one shared result envelope:

```lisp
(:ok t
 :command "symbol-info"
 :status :ok
 :result (:symbol "MY-PROJECT:PROCESS-BATCH"
          :source (:file "src/batch.lisp" :offset 2048 :line 80 :column 1)))
```

Top-level statuses are normalized to:

- `:ok`
- `:not-found`
- `:no-source`
- `:stale-source`
- `:unsupported`
- `:read-error`
- `:eval-error`
- `:debugger`
- `:refused`
- `:compile-failed`
- `:load-failed`
- `:transport-failed`

When needed, `:reason` preserves finer detail such as
`:symbol-not-found`, `:package-not-found`, `:no-class`,
`:no-generic-function`, `:xref-not-implemented`, `:asdf-not-available`, or
`:command-not-covered`.

Machine-readable failures are emitted on stdout for covered commands. CLI usage
errors and unexpected crashes still go to stderr.

Normalized source locations use a structured object instead of a flat string:

```lisp
(:file "src/batch.lisp" :offset 2048 :line 80 :column 1 :form-path (3))
```

This pass applies machine-readable coverage to:

- `eval`
- `find-definition`, `find-refs`, `find-source`
- `symbol-info`, `list-package-symbols`, `methods`, `class-info`, `class-of`, `slots`, `subclasses`
- `macroexpand`, `find-variable-refs`, `list-packages`, `loaded-systems`
- `recompile`, `recompile-file`
- `replace-symbol`, `insert-before`, `insert-after`

Commands outside that set keep their existing text behavior and return
`unsupported` for `--format lisp|json`.

### Query Commands

#### `signature <symbol>`

Returns the argument list of a function or generic function.

Uses `swank-backend:arglist` on the resolved symbol's function binding.

```
$ spectacl signature my-project:process-batch
(ITEMS &KEY (VERBOSE T) LIMIT)
```

#### `doc <symbol>`

Returns the docstring of a function.

Uses `cl:documentation` with type `'function`.

```
$ spectacl doc my-project:process-batch
Process ITEMS in sequence. LIMIT caps the number processed.
```

#### `describe <symbol>`

Returns the full `cl:describe` output for a symbol. Best for generic functions
(shows all methods) and classes (shows slots).

```
$ spectacl describe cl:hash-table
```

#### `apropos <term>`

Searches all loaded symbols for names containing the given substring. Useful
when the agent does not know the exact symbol name.

```
$ spectacl apropos "hash-table"
```

#### `find-definition <symbol>`

Returns the source file path and character offset of the symbol's definition.

Uses `slynk:find-definitions`. Output format is `file:offset`, suitable for
composing with editor commands or further processing.

```
$ spectacl find-definition my-project:process-batch
/home/user/my-project/src/batch.lisp:2048
```

#### `find-refs <symbol>`

Returns all call sites of a function known to the image.

Uses `slynk:xref :calls`. Returns one `(name . location)` pair per line.

```
$ spectacl find-refs my-project:process-batch
```

#### `find-source <form>`

Evaluates FORM in the image. When the value is a function (named, anonymous
or a closure), returns its source location from Slynk's
`find-source-location` (SBCL's debug source), in the same shape as
`find-definition`. This reaches functions kept in tables (route handlers,
renderers) that have no name. A non-function value gives `:not-found` /
`:not-a-function`; a function without source gives `:no-source`.

```
$ spectacl find-source '(gethash "x" my-project::*handlers*)'
/home/user/my-project/src/handlers.lisp:2140
```

#### `eval [--stdin] <form>`

Evaluates an arbitrary Lisp form in the image and returns the result. Escape
hatch for anything not covered by the named commands.

`--stdin` reads exactly one top-level form from standard input. This is the
preferred workflow for agents that want to avoid shell quoting or temporary
files when piping generated forms.

```
$ spectacl eval "(mapcar #'symbol-name (list 'foo 'bar))"
$ printf "(+ 1 2)\n" | spectacl eval --stdin
```

The form is read and evaluated inside a wrapper in the image, which reports
`values` (each printed with `prin1`) and `output` (standard and error output)
separately. Text output prints the output, then each value on its own line
(`; No value` for none); `--format lisp|json` return the envelope:

```lisp
(:ok t :command "eval" :status :ok :result (:values ("3") :output ""))
```

Under `--format lisp|json` an unhandled error gives `:eval-error` with
`:condition (:type "COMMON-LISP:SIMPLE-ERROR" :message "boom" :restarts (...))`;
a form that does not read gives `:read-error`. In text the wrapper catches
nothing, so such errors enter the debugger (see Response Parsing). Output and
each value are cut by `--max-output`, in machine formats adding
`:truncated t`. Slynk's echo of the value, which elides strings over 200
characters, is not used.

#### `list-symbols <file>`

Reads a source file and returns all top-level definition forms with their kind,
name, and character offset. Does not require the file to be loaded.

Uses `cl:read` in a loop, filtering for `defun`, `defmacro`, `defclass`,
`defvar`, `defparameter`, `defgeneric`.

Output format: one entry per line, `kind name offset`.

```
$ spectacl list-symbols src/batch.lisp
defun process-batch 0
defun validate-item 512
defclass batch-result 1204
```

#### `symbol-info <symbol>`

Returns a compact summary of what a symbol is in the running image. This is the
recommended first query when an agent needs to inspect a variable,
`defparameter`, constant, macro, function, generic function, or class without
guessing which narrower command to call first.

The command should gather, where applicable:

- Canonical symbol name and home package
- Visibility (`:external` or `:internal`)
- Kinds (`:variable`, `:constant`, `:function`, `:generic-function`, `:macro`,
  `:special-operator`, `:class`)
- `boundp` / `fboundp`
- Current value for bound variables and constants, as printed text
- Function arglist for callable symbols
- Function or variable documentation
- Source location

Output format: a single property list.

```lisp
$ spectacl symbol-info my-project:*default-limit*
(:symbol "MY-PROJECT:*DEFAULT-LIMIT*"
 :package "MY-PROJECT"
 :visibility :external
 :kinds (:variable)
 :boundp t
 :value "100"
 :documentation "Default processing limit."
 :source "/home/user/my-project/src/config.lisp:128")
```

#### `list-package-symbols <package>`

Lists symbols accessible in a package so an agent can discover an API surface
without relying on substring search. By default it should return external
symbols only; a flag such as `--all` may include internal symbols as well.

Output format: one property list per symbol.

```lisp
$ spectacl list-package-symbols my-project
(:symbol "MY-PROJECT:PROCESS-BATCH" :visibility :external :kinds (:function))
(:symbol "MY-PROJECT:*DEFAULT-LIMIT*" :visibility :external :kinds (:variable))
```

#### `methods <symbol>`

Returns the methods of a generic function, including qualifiers and
specializers. This is more useful to an agent than raw `describe` output when
it needs to understand dispatch behavior.

Output format: one property list per method.

```lisp
$ spectacl methods my-project:process-batch
(:generic-function "MY-PROJECT:PROCESS-BATCH"
 :qualifiers ()
 :specializers ("STANDARD-OBJECT")
 :lambda-list "(ITEMS &KEY VERBOSE LIMIT)"
 :source "/home/user/my-project/src/batch.lisp:2048")
```

#### `class-info <symbol>`

Returns class metadata in a structured form. This should include direct
superclasses, documentation, and slots with initargs/readers/writers so an
agent can safely construct and edit objects.

Output format: one class summary property list followed by one property list per
slot.

```lisp
$ spectacl class-info my-project:batch-result
(:class "MY-PROJECT:BATCH-RESULT"
 :superclasses ("STANDARD-OBJECT")
 :documentation "Result of processing a batch.")
(:slot "ITEMS" :initargs (":ITEMS") :readers ("BATCH-RESULT-ITEMS"))
(:slot "ERRORS" :initargs (":ERRORS") :readers ("BATCH-RESULT-ERRORS"))
```

#### `class-of <form>`

Evaluates a form in the connected image and returns the runtime class of the
result in a structured form. This is a lightweight way for an agent to confirm
what an object actually is before deciding whether class metadata or slot
inspection is the next step.

#### `slots <form>`

Evaluates a form and returns effective slot values for the resulting object.
Each slot result should include the slot name, whether it is bound, and a
conservatively printed value when bound.

#### `subclasses <class>`

Returns direct subclasses of the named class. The first pass stays direct-only
so the result shape is stable and predictable.

#### `macroexpand <form>`

Expands a form in the running image so the agent can inspect macro-generated
code instead of reasoning from source macros alone.

Default behavior should be single-step expansion (`macroexpand-1`); an `--all`
flag may request full recursive expansion.

Output format: the expanded Lisp form printed with `pprint`.

```lisp
$ spectacl macroexpand "(when ready (process item))"
(IF READY
    (PROGN (PROCESS ITEM)))
```

#### `find-variable-refs <symbol>`

Returns variable-oriented cross references rather than call sites. This command
is intended for specials, `defvar` / `defparameter`, and constants where an
agent wants to know who reads or writes a global.

The command should support a mode flag such as `--mode refs|sets|binds|all`,
defaulting to `all`.

Output format: one property list per reference.

```lisp
$ spectacl find-variable-refs my-project:*default-limit* --mode all
(:kind :reference :name "MY-PROJECT:PROCESS-BATCH"
 :source "/home/user/my-project/src/batch.lisp:2110")
(:kind :set :name "MY-PROJECT:CONFIGURE-LIMITS"
 :source "/home/user/my-project/src/config.lisp:944")
```

#### `list-packages`

Lists packages currently present in the image so an agent can discover valid
package contexts before attempting symbol resolution.

Output format: one property list per package.

```lisp
$ spectacl list-packages
(:package "CL" :nicknames ("COMMON-LISP"))
(:package "MY-PROJECT" :nicknames ("MP"))
```

#### `loaded-systems`

Lists ASDF systems currently known to the image. This helps an agent tell the
difference between project code, dependencies, and absent systems.

Output format: one property list per system.

```lisp
$ spectacl loaded-systems
(:system "my-project" :loaded t :pathname "/home/user/my-project/my-project.asd")
(:system "alexandria" :loaded t)
```

Debugger-only inspection of lexical locals and function parameters is
intentionally out of scope for these commands. That requires stack-frame-aware
commands (for example `backtrace`, `frame-locals`, or `inspect-frame`) and
should be treated as a later debugger integration rather than part of the base
query surface.

---

### Edit Commands

Structured editing operates on symbols as units rather than line ranges. The
general flow for all edit commands is:

1. Resolve symbol → source location (file + offset) via `find-definition`
2. Confirm that the form at the offset defines the symbol, or find the form
   that does (see Stale Locations)
3. Find the form boundaries by reading from its start (see below)
4. Perform file I/O locally in the CLI process (the image is not involved in
   writing)
5. Optionally trigger recompilation of the modified form

#### Stale Locations

The image's location for a definition describes the file as it was loaded.
For a definition loaded from a file, Slynk derives the position from the
form's index in the file as it is now, so a top-level form added or removed
above it moves the location onto a neighbour; for a form compiled from a
string the position is a character offset that any edit above it shifts.

`recompile` and the edit commands therefore decide which form to act on like
this, using the symbol's name and the form's first two elements:

1. The form at the reported offset, when its second element names the symbol
   (`name`, `(setf name)`, or `(name option...)` as in `defstruct`).
2. Otherwise the single top-level form in the file whose operator starts with
   `def` and that names the symbol.
3. Otherwise the form at the reported offset, on the image's word: the
   definition comes from a form that does not name it (a `defstruct`
   accessor, a macro's expansion). This is only done when the image recorded
   the same write date for the file as it has now, or, when the image has no
   write date for the definition, when a top-level form starts at the offset.
4. Otherwise nothing is done: status `:stale-source`, reason
   `:definition-not-confirmed`, exit code 1, with the advice to run
   `recompile-file`.

`find-definition` and `symbol-info` apply steps 1 and 2 to the locations they
report and otherwise report the image's location unchanged. File write dates
have a resolution of one second, so step 3 can still trust a file edited in
the second it was loaded.

#### Form Boundary Detection

Given a file and a character offset pointing at the start of a top-level form,
the end is where the Lisp reader says the form ends: the form is read under
`*read-suppress*`, so character literals (`#\)`), strings, comments and
`|symbols|` count as the reader counts them, no symbol is interned, no package
has to exist and nothing is evaluated.

The form given to an edit command, or to `eval --stdin`, is delimited the same
way, so it may use reader syntax the CLI does not have. `replace-symbol` also
reads it as data to compare its defining operator and name with the form it
replaces; there `#.form` reads as a placeholder and is never evaluated.

This logic runs in the CLI process on the local filesystem.

#### `replace-symbol [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] <symbol> <new-form-file>`

Replaces the entire top-level definition of `<symbol>` with the contents of
`<new-form-file>`.

Steps:
1. `find-definition` → file + offset
2. Find form bounds (start, end)
3. Read exactly one top-level form from `<new-form-file>`
4. For common defining forms (`defun`, `defmacro`, `defgeneric`,
   `defmethod`, `defclass`, `defvar`, `defparameter`, `defconstant`),
   reject replacements that do not preserve the same defining operator and
   defined symbol
5. Build the edited file contents and, if `--diff` is present, render a
   unified diff without writing
6. If `--dry-run` is present, report the preview without writing
7. Otherwise write via sibling temp file + rename-over-target
8. If `--recompile` is present, compile the edited target form immediately
9. If recompilation fails and `--rollback-on-compile-failure` is present,
   restore the original file contents with the same atomic write path

Output policy:

- `--dry-run`: print `Would replace <CANONICAL-SYMBOL> in <file>`
- `--diff`: print the same preview line followed by a unified diff
- Success without `--recompile`: `Replaced <CANONICAL-SYMBOL> in <file>`
- Success with `--recompile`: print the edit success line, then the normal
  `recompile` success output
- Recompile failure after the file write without rollback: keep the edited file
  on disk, exit 1, and report that the edit succeeded but recompilation failed
- Recompile failure with rollback: restore the previous file contents, exit 1,
  and report that recompilation failed and the edit was rolled back

#### `insert-after [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] <symbol> <new-form-file>`

Inserts the contents of `<new-form-file>` after the closing paren of
`<symbol>`'s definition, with a blank line separator.

Steps are identical to `replace-symbol` except the splice point is `end` rather
than `start..end`, and no symbol-preserving validation is applied beyond the
single-top-level-form check.

#### `insert-before [--dry-run|--diff|--recompile [--rollback-on-compile-failure]] <symbol> <new-form-file>`

Inserts content before the opening paren of `<symbol>`'s definition.

---

### Recompile Commands

#### `recompile <symbol>`

Recompiles the top-level form containing `<symbol>`'s definition without
reloading the entire file.

Uses `slynk:compile-string-for-emacs` — the same path SLY uses for `C-c C-c`
— which preserves source location metadata in the compiled artifact, keeping
stack traces and `find-definition` correct after the recompile.

Steps:
1. `slynk:find-definitions` → file + offset
2. `read` the form from that position
3. `slynk:compile-string-for-emacs` with the form text, file, and offset

Output policy:

- Success: `Recompiled <CANONICAL-SYMBOL>`
- Success with notes: add a second summary line such as
  `Compiler notes: 1 warning, 1 style warning`
- Compile failure: exit 1, print `Compilation failed for <target>`, then the
  note summary, then one diagnostic line per error or read error
- Unresolved symbol and missing source location remain non-error stdout results

```
$ spectacl recompile my-project:process-batch
Recompiled MY-PROJECT:PROCESS-BATCH
```

#### `recompile-file <file>`

Recompiles and loads an entire file via `compile-file` + `load`.

The CLI should explicitly call `slynk:load-file` on the resulting fasl after a
successful `slynk:compile-file-for-emacs` call rather than depending on editor
side behavior.

Output policy:

- Success: `Compiled and loaded <file>`
- Success with notes: add a second summary line
- Compile failure: same failure rendering policy as `recompile`
- Load failure after a successful compile: exit 1 and print
  `Load failed for <file>` plus the backend message

```
$ spectacl recompile-file src/batch.lisp
```

---

## Implementation Notes

### Symbol Resolution Form

Every command that accepts a symbol argument composes the following sub-form
into its query, rather than calling `find-symbol` directly with a raw string:

```lisp
(let* ((str "<argument>")
       (colon  (position #\: str))
       (dcolon (search "::" str)))
  (cond
    (dcolon  (find-symbol (string-upcase (subseq str (+ dcolon 2)))
                          (find-package (string-upcase (subseq str 0 dcolon)))))
    (colon   (find-symbol (string-upcase (subseq str (1+ colon)))
                          (find-package (string-upcase (subseq str 0 colon)))))
    (t       (find-symbol (string-upcase str)
                          (find-package "<default-package>")))))
```

### Helper Forms

Each command sends one form: a `labels` form with spectacl's helper functions
around the command's own body. Its text is printed with every symbol
package-qualified and in standard syntax, and travels inside a small wrapper
that makes the image read it in the package `SPECTACL-REMOTE` (created on
first use, using only `COMMON-LISP`) and evaluate the result.

The wrapper also prints the helper's value itself, in standard syntax and in
full, and returns that text inside a one-element list. Slynk's own echo of a
value cuts lists after a few hundred elements and elides long top-level
strings; a string inside a list it leaves alone.

So the request's package (`--package`) never decides how helper code is read:
a package that shadows `search` or uses no `COMMON-LISP` works like any
other. It applies only to what the helpers read at run time, which is the
user's bare symbols and forms. The helpers' own symbols live in
`SPECTACL-REMOTE`, not in `CL-USER` or the user's packages, so they do not
show up in `list-package-symbols` or as candidates in the user's packages.

### Structured Introspection Output

The newer agent-facing introspection commands (`symbol-info`,
`list-package-symbols`, `methods`, `class-info`, `class-of`, `slots`,
`subclasses`, `find-variable-refs`,
`list-packages`, `loaded-systems`) should return stable property lists rather
than free-form prose.

This keeps implementation simple on the Lisp side while giving agents something
deterministic to parse. In particular:

- A single logical result is printed as one property list
- Result sets are printed as one property list per line
- `:source` values use the same `file:offset` convention as `find-definition`
- A value from the image (`:value` in `symbol-info` and `slots`) is the text
  `prin1` gives for it, as in `eval`. It is never read back, in the image or
  in the CLI: a printed object need not be readable, and reading can run code
- In JSON, integers and finite floats are numbers; a ratio, a complex number,
  an infinity or a NaN is a string holding its printed form. Control
  characters in strings are written as `\uXXXX`
- Text a helper query prints to standard output in the image is dropped; only
  `eval` reports output
- Values should be rendered under conservative print settings so large objects
  do not flood stdout (`*print-length*`, `*print-level*`)
- Commands should prefer summary renderings of values over unreadable object
  dumps

### Response Parsing

The raw Slynk response is scanned for `:return (:ok "output" "value")` with
the request's id. Its value is Slynk's echo of a one-element list holding the
printed result of the remote form (see Helper Forms), read back by spectacl (`eval` wraps its form, see above; the output and values are
printed to stdout one after the other, each cut by `--max-output`). A `:debug` frame
makes spectacl send an abort request for that thread and then report the
stop when the request's `:return` arrives. Other frames (`:write-string`,
`:new-features`, returns for the abort request) are skipped. This is
intentionally simple — the tool is not a general Slynk client.

### Error Handling

- Connection failure: print to stderr, exit code 1
- Standard output closed by its reader (`spectacl ... | head`): stop quietly,
  exit code 141
- Debugger entered (`:debug` event): report condition, restarts and top
  frames, send `throw-to-toplevel` for that thread so the request is aborted,
  exit code 1 (`:debugger` status in machine formats)
- Timeout (default 5 minutes): `transport-failed` / `timeout`, exit code 1
- Symbol not found: print `"Symbol not found"` to stdout, exit code 0 (the
  agent can read this as a result)
- No source location: print `"No source location for <sym>"`, exit code 0

### SBCL-Specific Dependencies

- `sb-bsd-sockets` for TCP connection
- `sb-ext:exit` for controlled exit
- `uiop:command-line-arguments` for argument parsing

If portability to other implementations is desired, replace `sb-bsd-sockets`
with `usocket` (vendored) and `sb-ext:exit` with `uiop:quit`.

---

## Invocation Examples for Agent System Prompt

```
You have access to a running Common Lisp image via the `spectacl` CLI tool.
Use it to look up real runtime information rather than guessing.

  spectacl signature <symbol>          argument list
  spectacl symbol-info <symbol>        structured symbol/variable/function info
  spectacl doc <symbol>                docstring
  spectacl describe <symbol>           full describe (good for classes/generics)
  spectacl apropos <term>              search symbols by substring
  spectacl find-definition <symbol>    source file and offset
  spectacl find-refs <symbol>          all call sites
  spectacl find-source <form>          source of a function value (lambda/closure in a table)
  spectacl find-variable-refs <symbol> read/write/bind references for globals
  spectacl methods <symbol>            methods of a generic function
  spectacl class-info <symbol>         structured class and slot metadata
  spectacl class-of <form>             runtime class of an evaluated form
  spectacl slots <form>                effective slot values for an evaluated form
  spectacl subclasses <class>          direct subclasses of a class
  spectacl macroexpand <form>          inspect macro expansion
  spectacl list-package-symbols <pkg>  discover exported symbols in a package
  spectacl list-packages               discover package contexts in the image
  spectacl loaded-systems              list ASDF systems present in the image
  spectacl list-symbols <file>         all top-level definitions in a file
  spectacl replace-symbol [--recompile] [--stdin] <symbol> [<new-form-file>]
                                       replace a top-level form from a file
  spectacl insert-before [--recompile] [--stdin] <symbol> [<new-form-file>]
                                       insert a form before a definition
  spectacl insert-after [--recompile] [--stdin] <symbol> [<new-form-file>]
                                       insert a form after a definition
  spectacl recompile <symbol>          recompile a single definition
  spectacl recompile-file <file>       recompile and reload a file
  spectacl eval [--stdin] <form>       evaluate an arbitrary form

  --host <host>                          Slynk/Swank host, default localhost (env SPECTACL_HOST)
  --port <port>                          Slynk/Swank port, default 4005 (env SPECTACL_PORT)
  --package <pkg>                        default package for unqualified symbols (env SPECTACL_PACKAGE)

All symbol arguments accept package:symbol, package::symbol, or bare symbol.
Always prefer spectacl over static guesses when working with project or
library symbols. The image has all loaded systems available. Unless told
otherwise, connect to `localhost:4005`.
```

---

## Vendoring and Distribution

The tool itself should be distributed as a single `.lisp` file runnable with:

```bash
sbcl --no-userinit --no-sysinit --script spectacl.lisp <command> <argument>
```

`--no-userinit --no-sysinit` prevents personal init files from interfering.

For convenience, symlink it onto `$PATH` with the shebang:

```
#!/usr/bin/env -S sbcl --script
```

No external dependencies beyond SBCL's standard distribution and the
`swank-backend` package (available wherever SLY or SLIME is installed).
