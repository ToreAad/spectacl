# spectacl Improvements

This document collects suggestions for making `spectacl` a stronger tool for
both coding agents and human users working against live Common Lisp images.
The current design is already strong on the core loop:

1. query the live image
2. locate source
3. edit a top-level form locally
4. recompile the smallest useful unit

The best next improvements are the ones that make that loop safer, more
machine-readable, and more debugger-aware.

## Highest-Leverage Improvements

### 1. Add a first-class machine-readable output mode

The current design already moves newer commands toward stable property-list
output. That should be pushed further and made explicit at the CLI layer.

Suggested addition:

- `--format text|lisp|json`, defaulting to `text` for humans and allowing
  agents to request `json`
- A stable success/error envelope for every command
- Structured stderr/stdout behavior so agents do not need heuristics

Why it matters:

- Agents are much more reliable when they do not need to parse prose
- Human-facing text and agent-facing structured output can coexist cleanly
- Compiler notes, xrefs, source locations, and edit results become easier to
  compose into higher-level tooling

Recommended shape:

```json
{
  "ok": true,
  "command": "symbol-info",
  "target": "MY-PROJECT:PROCESS-BATCH",
  "data": {
    "symbol": "MY-PROJECT:PROCESS-BATCH",
    "kinds": ["function"],
    "arglist": "(ITEMS &KEY VERBOSE LIMIT)",
    "source": {
      "file": "src/batch.lisp",
      "offset": 2048
    }
  }
}
```

### 2. Add debugger commands instead of treating debugging as entirely separate

The design explicitly keeps lexical debugger inspection out of scope for now.
That is reasonable for a first pass, but it is the biggest capability gap if
the goal is to help agents and users debug live images rather than only query
definitions.

Suggested commands:

- `backtrace`
- `frame-locals <index>`
- `frame-source <index>`
- `restarts`
- `invoke-restart <name-or-index>`
- `condition-info`
- `inspect-object <form>`

Why it matters:

- Many real debugging tasks start after a condition, not before it
- Agents need frame locals and restart info to recover from failures safely
- Human users benefit from shell-level debugger visibility when they are not
  inside SLY or SLIME

### 3. Make edit operations previewable and transactional

`replace-symbol`, `insert-before`, and `insert-after` are a solid base, but
they should be harder to misuse.

Current direction:

- `--dry-run` reports what would change without writing
- `--diff` is a preview-only unified diff
- Writes go through a sibling temp file followed by rename-over-target
- `--rollback-on-compile-failure` is opt-in for users who want compile success
  to be part of the edit transaction
- `replace-symbol` validates common defining forms so the replacement keeps the
  same definition identity when possible

Why it matters:

- Agents need a safe preview path before mutating source
- Users need confidence that a failed compile will not silently leave source in
  a bad state
- Atomic writes reduce the chance of partial file corruption

### 4. Return richer source locations than `file:offset`

`file:offset` is simple and useful, but it is weak for downstream tooling.

Suggested upgrade:

- Preserve `file` and `offset`
- Also include `line`, `column`, and maybe `snippet`
- Include a `definition-kind` when known
- Normalize path handling across Windows and Unix

Why it matters:

- Editors, agents, and review tools usually think in line/column terms
- Human debugging is much faster with a short source excerpt
- Structured location data is easier to validate than a flat string

### 5. Add image identity and capability discovery

A stateless CLI is easier to trust when each invocation can cheaply verify what
it is talking to.

Suggested commands:

- `ping`
- `image-info`
- `capabilities`
- `connection-test`

Example data:

- Lisp implementation and version
- Active package
- Loaded systems
- Available backend features
- Current working directory
- Whether debugger support is present

Why it matters:

- Agents should not assume the image matches the checkout on disk
- Users need fast confirmation that they hit the correct host and port
- Capability discovery allows graceful degradation instead of ad hoc failures

## Better Query and Discovery Features

### 6. Add package/system/file discovery commands

Agents often need to move from a symbol to the surrounding subsystem.

Suggested commands:

- `system-files <system>`
- `file-definitions <file>`
- `package-dependencies <package>`
- `symbol-dependencies <symbol>`
- `who-specializes <class>`

Why it matters:

- Debugging and edits often require understanding the neighborhood, not only
  one symbol
- This reduces repeated calls to `apropos`, `find-definition`, and
  `list-package-symbols`

### 7. Improve xref coverage beyond simple call and variable references

Suggested additions:

- `who-calls <symbol>`
- `who-macroexpands <symbol>`
- `who-binds <symbol>`
- `who-sets <symbol>`
- `method-callers <generic>`
- `subclasses <class>`

Why it matters:

- Lisp codebases rely heavily on macros, classes, specials, and generic
  dispatch
- Agents need semantic cross-reference answers, not only generic text search

### 8. Add object and runtime state inspection

The current design is symbol-centric. Debugging often needs object-centric
inspection.

Suggested commands:

- `inspect-object <form>`
- `describe-object <form>`
- `class-of <form>`
- `slots <form>`
- `threads`
- `thread-info <thread>`

Why it matters:

- Many production problems are about live state, not definitions
- Users need to inspect real objects without dropping into an editor-integrated
  inspector

## Better Editing Workflows

### 9. Add symbol creation and refactoring helpers

Top-level replacement is useful, but agents will often need to create or
transform definitions rather than only replace them wholesale.

Suggested commands:

- `create-definition <kind> <symbol> --from-file <form-file>`
- `rename-symbol <old> <new>`
- `add-method <generic> <form-file>`
- `add-export <package> <symbol>`
- `add-import <package> <symbol>`
- `move-definition <symbol> <target-file>`

Why it matters:

- Common maintenance tasks are more structured than raw form replacement
- Agents become more reliable when the intended transformation is explicit

### 10. Add compile-time validation before file writes

Suggested additions:

- Parse the replacement form locally before writing
- Optionally macroexpand in the image before write
- Reject writes when the new file contains multiple top-level forms unless
  explicitly allowed
- Check that the new form still defines the expected symbol when appropriate

Why it matters:

- This catches a large class of agent mistakes before they touch the source
- A symbol-preserving replacement mode would prevent accidental drift such as
  replacing `foo` with a form that defines `bar`

### 11. Add batch workflows for multi-step agent actions

The stateless model is good, but repeated shell round-trips are expensive and
fragile for agent orchestration.

Suggested additions:

- `--stdin` form input for edit and eval commands
- `batch <script-file>` to execute several spectacl commands in one process
- `plan-edit <symbol> <form-file>` to preview an edit and its recompile target

Why it matters:

- Agents frequently need query -> patch -> recompile -> verify as one unit
- Batch execution reduces transport overhead and quoting problems

## Diagnostics and Error Handling

### 12. Return structured compiler diagnostics

Compiler output is one of the highest-value results `spectacl` can expose, so
it should be easy to consume programmatically.

Suggested diagnostic fields:

- severity
- file
- line
- column
- message
- context
- source-form

Why it matters:

- Agents can repair compile errors more effectively when diagnostics are parsed
- Users can jump directly to the relevant location instead of reading raw text

### 13. Distinguish "not found", "not loaded", and "no source" explicitly

The design currently treats unresolved symbols and missing source as non-error
stdout results. That is reasonable, but the result classes should still be
machine-visible.

Suggested status model:

- `ok`
- `not-found`
- `no-source`
- `compile-failed`
- `transport-failed`
- `unsupported`

Why it matters:

- Agents should branch on result type, not string matching
- Users get clearer explanations of what kind of failure happened

### 14. Add timeouts and cancellation-aware transport behavior

Suggested additions:

- `--timeout-ms`
- Better reporting for partial reads and protocol parse failures
- Explicit exit codes for timeout vs connection refusal vs malformed response

Why it matters:

- Live images hang
- Agent workflows should fail fast and report whether the target is dead,
  blocked, or merely slow

## Testing and Confidence

### 15. Expand smoke tests around failure cases, not only happy paths

Suggested coverage:

- compile failure after edit
- malformed replacement forms
- missing symbols
- symbols without source locations
- Windows path handling
- multi-package symbol resolution
- reconnect behavior after the image restarts

Why it matters:

- Tools aimed at agents need predictable failure behavior
- The unsafe cases are exactly where people will stop trusting the tool

### 16. Add fixture projects that exercise real Lisp patterns

Suggested fixtures:

- generic functions with several methods
- macros that generate definitions
- special variables with dynamic binding
- classes with multiple slot options
- ASDF systems spanning several files and packages

Why it matters:

- A small fixture project catches regressions that unit tests on string parsing
  do not
- It keeps future features grounded in real Common Lisp usage

## Suggested Roadmap Order

If the goal is maximum practical value soonest, the order should be:

1. machine-readable output mode for all commands
2. transactional edit safety with dry-run and diff support
3. richer compiler diagnostics
4. image identity and capability discovery
5. debugger commands: backtrace, frame locals, restarts
6. batch workflows and stdin-friendly command variants
7. object inspection and thread/runtime state commands
8. higher-level refactoring and symbol-creation helpers

## Command Usage Review (pending)

Before investing further in the wider command surface, measure what is used.
`SPECTACL_USAGE_LOG=<path>` records one JSON line per invocation (time,
command, status, exit code, duration; never arguments), and the quickstart
now has a short "ask the image before grepping" section that points agents
at `find-definition`, `find-refs`, `find-variable-refs`, `describe`,
`find-source`, `macroexpand` and `system-files`.

The review itself is still to be written once a few weeks of data exist
(green-stuff's usage log and its transcript of agent tool calls): which
commands to promote, keep, or mark experimental. Starting point from the
first green-stuff run: only `eval` was used, and structural editing had no
use because editing the file and reloading takes 0.4s.

## Bottom Line

The next version of `spectacl` should aim to be more than "Slynk access from
the shell". It should become a dependable runtime workbench with three clear
strengths:

- deterministic, agent-friendly output
- safe source mutation and recompilation
- real debugger visibility into the live image

If those three areas are strong, both human users and coding agents will trust
`spectacl` for the full live Lisp workflow rather than using it only for a few
point queries.
