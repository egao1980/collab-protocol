---
system: collab-protocol
test-system: collab-protocol/tests
brief: README.md
---

# collab-protocol slice 1: presence, reservations, board, work queue

Issue: https://github.com/egao1980/collab-protocol/issues/1

Build what the README "Slice 1 brief" describes, in `src/`, so that `collab-protocol/tests` passes (it runs the conformance suite on `memory-store` and the memory-only cases).

## Locked API

The exports in `src/package.lisp` are the API. Do not add, rename or drop exports; internal helpers stay unexported.

- Store: `collab-store`, `memory-store`, `make-memory-store (&key clock lease)`, generic `store-now (store)`, `store-lease (store)`.
- Helpers (functions): `plain-data-p (x)`, `topicp (x)`, `fits-p (needs offers)`, `next-version (version)`. Types: `topic`, `board-kind`.
- Generic functions, first argument the store:
  - `register-host (store id &key os arch offers)`, `find-host (store id)`, `list-hosts (store)`
  - `announce (store lane host &key repo path item branch pids state ttl)`, `heartbeat (store lane &key state pids)`, `release-lane (store lane)`, `find-announcement (store lane)`, `list-announcements (store &key host repo)`, `who (store &key host pid path repo)`
  - `reserve-version (store repo version lane &key ttl)`, `release-version (store repo version lane)`, `list-reservations (store &key repo)`, `mark-published (store repo version &key lane host)`, `version-published-p (store repo version)`, `mark-repo-created (store repo &key lane host)`
  - `post-message (store topic kind text &key author host data)`, `read-messages (store &key after topics limit)`, `wait-messages (store &key after topics limit timeout)`, `board-cursor (store)`
  - `post-task (store what asker &key host item needs data)`, `take-task (store lane &key host offers id)`, `report-result (store id lane outcome &key log ref)`, `release-task (store id lane)`, `find-task (store id)`, `list-tasks (store &key state asker taker)`
- Record classes and readers: as in the README table.
- Conditions and readers: `collab-error`; `lane-not-found` (`lane-not-found-lane`); `version-unavailable` (`-repo`, `-version`) → `version-held` (`version-held-holder`), `version-published`; `task-not-found` (`task-not-found-id`); `task-already-taken` (`-id`, `-taker`); `task-not-held` (`-id`, `-lane`, `-taker`); warning `checkout-shared` (`-announcement`, `-holders`).
- Restarts: `take-next-version` and `use-value` on `version-unavailable`; `take-next-task` on `task-already-taken`. `take-next-version` and `take-next-task` are also functions `(&optional condition)` that invoke the restart.

## Decisions

- Defaults that can change (the owner has not answered yet): plain tables as the store; advisory everywhere except version reservation.
- No op executes, evaluates or calls anything from a task or a message. Data is plain data only.
- Expiry: live while `now < expires-at`, time from the store clock only.
- Long-poll wait: real-time timeout, woken by a post from another thread (`concurrency-protocol` condition variable). Signal conditions after releasing the store lock.
- Dependencies: `concurrency-protocol` only (already in the `.asd`). No third-party systems.

## Rules for the build

- Add source files under `src/` and list them in the `collab-protocol` system's `:components` after `package`. Do not change the `collab-protocol/conformance` or `collab-protocol/tests` system definitions, `tests/`, this file or the README.
- Lisp files are read and edited only through the lisp-code MCP tools; check in one named lisp-image connection.
- Public interface only: no `pkg::internal` of other systems.
- Conditions and restarts per the stack's conditions skill; docstrings on every exported definition.
