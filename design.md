# spelunk — Design Document

## Overview

`spelunk` is a CLI tool for querying and editing a running Common Lisp image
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
`spelunk` bridges this gap by making the running image queryable as a plain
CLI tool.

---

## Architecture

```
spelunk <command> [--package <pkg>] <argument>
      │
      │  Slynk/Swank wire protocol (TCP, default port 4005)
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

This is typically done in the user's init file or project startup script.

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

The resolution logic is evaluated inside the image as a sub-form composed into
each query, not parsed client-side. This ensures the image's own `find-package`
and `find-symbol` semantics apply correctly.

---

## Commands

### Query Commands

#### `signature <symbol>`

Returns the argument list of a function or generic function.

Uses `swank-backend:arglist` on the resolved symbol's function binding.

```
$ spelunk signature my-project:process-batch
(ITEMS &KEY (VERBOSE T) LIMIT)
```

#### `doc <symbol>`

Returns the docstring of a function.

Uses `cl:documentation` with type `'function`.

```
$ spelunk doc my-project:process-batch
Process ITEMS in sequence. LIMIT caps the number processed.
```

#### `describe <symbol>`

Returns the full `cl:describe` output for a symbol. Best for generic functions
(shows all methods) and classes (shows slots).

```
$ spelunk describe cl:hash-table
```

#### `apropos <term>`

Searches all loaded symbols for names containing the given substring. Useful
when the agent does not know the exact symbol name.

```
$ spelunk apropos "hash-table"
```

#### `find-definition <symbol>`

Returns the source file path and character offset of the symbol's definition.

Uses `slynk:find-definitions`. Output format is `file:offset`, suitable for
composing with editor commands or further processing.

```
$ spelunk find-definition my-project:process-batch
/home/user/my-project/src/batch.lisp:2048
```

#### `find-refs <symbol>`

Returns all call sites of a function known to the image.

Uses `slynk:xref :calls`. Returns one `(name . location)` pair per line.

```
$ spelunk find-refs my-project:process-batch
```

#### `eval <form>`

Evaluates an arbitrary Lisp form in the image and returns the result. Escape
hatch for anything not covered by the named commands.

```
$ spelunk eval "(mapcar #'symbol-name (list 'foo 'bar))"
```

#### `list-symbols <file>`

Reads a source file and returns all top-level definition forms with their kind,
name, and character offset. Does not require the file to be loaded.

Uses `cl:read` in a loop, filtering for `defun`, `defmacro`, `defclass`,
`defvar`, `defparameter`, `defgeneric`.

Output format: one entry per line, `kind name offset`.

```
$ spelunk list-symbols src/batch.lisp
defun process-batch 0
defun validate-item 512
defclass batch-result 1204
```

---

### Edit Commands

Structured editing operates on symbols as units rather than line ranges. The
general flow for all edit commands is:

1. Resolve symbol → source location (file + offset) via `find-definition`
2. Find the form boundaries by scanning from the offset with a paren-depth
   counter
3. Perform file I/O locally in the CLI process (the image is not involved in
   writing)
4. Optionally trigger recompilation of the modified form

#### Form Boundary Detection

Given a file and a character offset pointing at the start of a top-level form,
find the end by reading characters and tracking:

- Paren depth (increment on `(`, decrement on `)`)
- String context (toggle on unescaped `"`, ignore parens inside strings)
- Return the position of the `)` that brings depth back to zero

This logic runs in the CLI process on the local filesystem.

#### `replace-symbol <symbol> <new-form-file>`

Replaces the entire top-level definition of `<symbol>` with the contents of
`<new-form-file>`.

Steps:
1. `find-definition` → file + offset
2. Find form bounds (start, end)
3. Read new form from `<new-form-file>`
4. Write: `(subseq old 0 start) + new-form + (subseq old end)`
5. Optionally run `recompile <symbol>`

#### `insert-after <symbol> <new-form-file>`

Inserts the contents of `<new-form-file>` after the closing paren of
`<symbol>`'s definition, with a blank line separator.

Steps are identical to `replace-symbol` except the splice point is `end` rather
than `start..end`.

#### `insert-before <symbol> <new-form-file>`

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

```
$ spelunk recompile my-project:process-batch
Recompiled MY-PROJECT:PROCESS-BATCH
```

#### `recompile-file <file>`

Recompiles and loads an entire file via `compile-file` + `load`.

```
$ spelunk recompile-file src/batch.lisp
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

### Response Parsing

The raw Slynk response is scanned for `:return (:ok "output" "value")`. The
output and value strings are concatenated and printed to stdout. If parsing
fails, the raw buffer is printed. This is intentionally simple — the tool is
not a general Slynk client.

### Error Handling

- Connection failure: print to stderr, exit code 1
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
You have access to a running Common Lisp image via the `spelunk` CLI tool.
Use it to look up real runtime information rather than guessing.

  spelunk signature <symbol>          argument list
  spelunk doc <symbol>                docstring
  spelunk describe <symbol>           full describe (good for classes/generics)
  spelunk apropos <term>              search symbols by substring
  spelunk find-definition <symbol>    source file and offset
  spelunk find-refs <symbol>          all call sites
  spelunk list-symbols <file>         all top-level definitions in a file
  spelunk recompile <symbol>          recompile a single definition
  spelunk recompile-file <file>       recompile and reload a file
  spelunk eval <form>                 evaluate an arbitrary form

  --package <pkg>                        default package for unqualified symbols

All symbol arguments accept package:symbol, package::symbol, or bare symbol.
Always prefer spelunk over static guesses when working with project or
library symbols. The image has all loaded systems available.
```

---

## Vendoring and Distribution

The tool itself should be distributed as a single `.lisp` file runnable with:

```bash
sbcl --no-userinit --no-sysinit --script spelunk.lisp <command> <argument>
```

`--no-userinit --no-sysinit` prevents personal init files from interfering.

For convenience, symlink it onto `$PATH` with the shebang:

```
#!/usr/bin/env -S sbcl --script
```

No external dependencies beyond SBCL's standard distribution and the
`swank-backend` package (available wherever SLY or SLIME is installed).

