# style and conventions
- Language is Common Lisp.
- Package naming uses `#:spectacl`; exported public entrypoints currently are `main` and `start-dev`.
- File layout is minimal and serial via ASDF: package definition before implementation.
- Current code style is straightforward CL with top-level `defun` forms and explicit `finish-output` after user-visible messages.
- Design emphasizes a stateless CLI process, image-side symbol resolution, and local file edits for structured editing commands.
- Prefer preserving the README/design terminology around Slynk, Swank, symbol resolution, and recompilation semantics.