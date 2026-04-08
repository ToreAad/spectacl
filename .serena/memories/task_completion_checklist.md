# task completion checklist
- If code changes affect runtime behavior, run the relevant entrypoint (`task dev`) or build (`task build`) as appropriate.
- Verify Common Lisp entrypoints still load through Qlot/SBCL.
- Keep `design.md` and implementation aligned when adding commands or changing CLI behavior.
- If packaging/build behavior changes, update `README.md` and `Taskfile.yml`/scripts accordingly.
- Check git diff for unintended edits before finishing.