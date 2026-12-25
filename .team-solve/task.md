---
system: collab-protocol
test-system: collab-protocol/tests
brief: README.md
---

# collab-protocol 0.4.0: delete scratch records by id (#12)

Implement what the "Delete brief (#12, 0.4.0)" section of README.md says, until
`cl-repo test` of `collab-protocol` passes all cases, the 11 in
`tests/conformance/delete-test.lisp` included.

- `delete-message`, `delete-task`, `delete-reservation` are already exported
  from `src/package.lisp`: add a `defgeneric` with a docstring for each in
  `src/protocol.lisp`, and methods on `memory-store` in `src/memory-store.lisp`.
- Type checks with `check-type`, as the other methods do. Table work in one
  `%locked` hold; nothing signals under the lock.
- Cursors and task ids are never reused; the open-task queue (`%open-ids`)
  loses a deleted id.
- Version 0.4.0 in `collab-protocol.asd`; a `### 0.4.0` changelog entry in README.md.
- Lisp edits through the lisp-code MCP server; live image first, `cl-repo test` last.
- Do not edit `tests/`, this file or the README brief section.
