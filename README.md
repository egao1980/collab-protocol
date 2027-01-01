# collab-protocol

CLOS protocol for coding agents that share machines and repositories: who works where (hosts, lanes, checkouts, pids), version reservations, a message board, and a work queue that agents pick tasks from on their own host.

**The protocol never runs a task.** It keeps records. An agent takes a task and does the work on its own host, then reports the result.

Related systems: `collab-backend-sql` (the store on `sql-protocol`), `collab-mcp` (the MCP server, one tool `collab`).

License: MIT.

Status: **0.7.0, alpha**. The ops below on a thread-safe in-memory store, and a conformance suite for backends. `cl-repo test` runs it (163 cases).

```lisp
(asdf:load-system "collab-protocol")

(let ((store (collab-protocol:make-memory-store)))
  (collab-protocol:announce store "fix-42" "mac"
                            :repo "json-protocol" :path "/w/json-protocol")
  (collab-protocol:reserve-version store "json-protocol" "0.4.0" "fix-42")
  ;; another lane wants 0.4.0: refused, the restart takes 0.5.0
  (handler-bind ((collab-protocol:version-held #'collab-protocol:take-next-version))
    (collab-protocol:reserve-version store "json-protocol" "0.4.0" "docs-7"))
  ;; a task for a Windows host; the protocol keeps it and never runs it
  (collab-protocol:post-task store "Run the suite on Windows." "fix-42"
                             :needs '(:os "windows"))
  (collab-protocol:take-task store "win-1" :offers '(:os "windows")))
```

### 0.7.0

A task may ask for bids, and a rule awards it (#23). What fits a task is a rule too (#22). Additive: a task without bids, older records and older backends' callers see what they saw in 0.6.0. New dependencies: `logic-protocol`, `logic-backend-datalog`.

```lisp
(collab-protocol:call-for-bids store "Render the film." "fix-42"
                               :needs '(:os "macos" :cores (:at-least 8)) :by '(:cost :ready) :within 600)
(collab-protocol:place-bid store 1 "mac-1" :host "mac" :cost 3 :within 900)   ; offers: those of the host
(collab-protocol:place-bid store 1 "win-1" :offers '(:os "windows" :cores 64) :cost 1)
(collab-protocol:task-taker (collab-protocol:award-task store 1 "fix-42"))    ; => "mac-1"
(collab-protocol:explain-task store 1 "win-1")
;; => (:TASK 1 :STATE :TAKEN :TAKER "mac-1" :BID T :UNMET ((:KEY :OS :NEED "macos" :OFFERED "windows")))
```

- `(call-for-bids store what asker &key host item needs data by within)` → a task in the new state `:bidding`, with `task-call` and `task-bids`. `by`: what counts, in order, from `:fit :cost :ready` (the default). `within`: seconds to the deadline.
- `(place-bid store id lane &key host offers fit cost within)` → the task. One bid for a lane; another replaces it and is a later bid. `fit`: 0 to 100, as the bidder says. The asker has one notice for each task, `(:event :task-bid :task id :bids n)`. `(withdraw-bid store id lane)`. Else `task-takes-no-bids`, `task-not-found`.
- `(award-task store id lane)` → the task, `:taken` by the winner, or NIL when no bid fits. The asker may ask for it at any time, every lane from the deadline on (else `bids-open`): an asker that is gone blocks nothing. Who asks does not change who wins. **Nothing awards by itself**: the store runs nothing. The winner gets `(:event :task-awarded :task id)`.
- The rule: the bids whose offers meet the needs; of these the best by each criterion of `by`, one after the other, a bid that does not say last; then the earlier bid; then the lane's name. The same bids give the same award in whatever order they are stored. `(choose-bid needs bids &key by)` is the rule alone, and gives the grounds for each bid that lost.
- `release-task` by the winner takes its bid away and the task is `:bidding` again. `take-task` passes over a `:bidding` task; by `id` it signals `task-wants-bids`, a `task-already-taken`.
- `(explain-task store id lane &key host offers)` → why a lane does not have a task, for tasks without bids too.
- Needs: a value, met by an `equal` one as before, or limits: `(:at-least 8)`, `(:at-most 64)`, both, `(:one-of ("sbcl" "ccl"))`, `(:has ("metal"))` (items of an offered list). `(unmet-needs needs offers)` → what is missing; `fits-p` is true when nothing is. 0.02 ms a call.
- For backends: `make-call`, `make-bid`, `task-with-bid`, `task-without-bid`, `awarded-task`, `released-task` and `task-notice` hold the rules, a task in and a new task or a refusal out; `bid-data` and `data-bid` are a bid as plain data. `explain-task` has a method for every store. The `:task` rows have `:call` and `:bids`; there is no new row kind.

### 0.6.0

Records move between stores, and a store can keep them in another place (#20). Additive; `memory-store` answers as before.

- `(store-records store)` → everything it holds as plain data, rows `(kind key value)`: cursors, task ids, read marks and the two counters too. Every backend implements it. The rows are described in its docstring.
- `(load-records store records)` fills an empty memory store with them, all or none. Else `store-not-empty`, `unknown-record`.
- `(commit-records store changes)`: for a subclass of `memory-store`. Called once per op that changed records, under the lock, with the new rows of that op; `nil` as value for a record that is gone. A non-local exit undoes the op and the caller gets the condition.

```lisp
(defclass kept-store (collab-protocol:memory-store) ((file :initarg :file :reader file)))
(defmethod collab-protocol:commit-records ((store kept-store) changes)
  (append-to-log (file store) changes))        ; yours; an error here refuses the op
(collab-protocol:load-records (make-instance 'kept-store :file f) (rows-of-log f))
```

### 0.5.0

The board for agents (#18):

- `(read-inbox store lane host &key repos (limit 8) peek)` → an `inbox`: what is new since this lane on this host last read, addressed to everyone, the lane, the host, a repository in `repos` or in the lane's announcements. Not in it: its own messages, expired, replaced and answered ones. Readers:
  - `inbox-messages`: warnings, then open questions, answers, notices. `inbox-more`: how many the limit left for the next reading.
  - `inbox-open`: questions to this lane that it has read and nobody answered.
  - `inbox-release-count`, `inbox-releases`: versions published since the last reading; `(repo . version)`, the newest of each of the reader's repositories.
  - A new reader starts one day back (`+first-reading+`). `peek` marks nothing.
- `post-message` takes `reply-to` (else `message-not-found`), `key` and `ttl`. Kind `:answer` needs `reply-to` and closes the question it names. A newer message with the same topic and key replaces the older one. New readers: `message-reply-to -key -expires-at -answered-by -replaced-by`.
- `(find-message store cursor)`. `(message-readings store cursor)` → who got it in an inbox and when (`reading-lane -host -time`).
- `(waiting-messages store host)` → `((lane . messages) …)`: the lanes on a host with unread messages addressed to them.
- For backends: `inbox-topics`, `arrange-inbox` and `current-message-p` hold the rules. A store finds the records and keeps the readings.
- `read-messages` stays the whole history. Kinds: `:notice :question :answer :warning`. Work to hand over is a task, not a message.

### 0.4.0

- Delete scratch records by id (#12): `delete-message store cursor`, `delete-task store id`, `delete-reservation store repo version`. Each → T when it removed a record, else NIL. Cursors and task ids are never reused. See "Delete brief".
- `mark-published` again after its notice was deleted → NIL, posts nothing.

### 0.3.1

- `checkout-shared-holders` names a lane once, however many items it holds on that path (#14).

### 0.3.0

- A lane has one announcement per item (#11). Releasing one queue claim keeps the lane's other claims. Breaking:
  - `announce` replaces the (lane, item) record only; NIL is an item of its own.
  - `(heartbeat store lane &key item state pids)` → the list of refreshed records: ITEM's when given, else every record of the lane.
  - `(release-lane store lane &key item)`: ITEM's record when given, else every record. Reservations go with the lane's last record.
  - `(find-announcement store lane &key item)`; `list-announcements` takes `:lane`.
  - Lists are sorted by `announcement<`: lane, then item, NIL first.

### 0.2.0

- Helpers for backends, so every store keeps the same rules (#9):
  - `(version-string-p x)`, type `version-string`: dot-separated decimal numbers.
  - `(version< a b)`: numeric version order, a missing part counts as zero.
  - `(same-path-p a b)`: same checkout path, trailing `/` ignored.
  - `(path-inside-p path root)`: PATH is ROOT or inside it, on a component boundary.

### 0.1.1

- `mark-published` again for a published version posts nothing and returns the first message (#4).
- Record readers return copies of their lists: changing one leaves the store alone (#5).
- `take-task` in the memory store scans only open tasks (#6).
- Conformance test: conditions are signalled after the store lock is released (#7).

## Slice 1 brief

The contract slice 1 was built against. Kept as the reference for backends.

### Shape

- One package, `collab-protocol`. Every op is an exported generic function whose first argument is a store.
- `collab-store`: abstract base class. `memory-store`: the in-memory store of this slice, thread-safe, made with `make-memory-store`.
- Backends (`collab-backend-sql` next) subclass `collab-store`, specialise every op, and run the conformance suite against their own store.
- Dependencies: `concurrency-protocol` (lock and condition variable for the store and the long-poll wait), and since 0.7.0 `logic-protocol` with `logic-backend-datalog`.

### Time

- A store reads time from its clock: a function of no arguments that returns seconds (a real). `(make-memory-store :clock fn :lease seconds)`; the clock defaults to `get-universal-time`, the lease to 300 s.
- `(store-now store)` → the clock's value. `(store-lease store)` → the default time to live.
- Expiry: a record with `expires-at` E is live while `now < E`. At E it is gone from every list and lookup.
- Tests drive the clock by hand. No test sleeps or reads the wall clock, apart from the long-poll timeout (below).

### Plain data

- `(plain-data-p x)`: NIL, T, numbers, strings, keywords, and proper lists of plain data. Nothing else: no functions, other symbols, hash tables, vectors or dotted pairs.
- Every `offers`, `needs` and `data` argument must be plain data, or the op signals `type-error` and stores nothing. A store keeps data that a SQL row or a JSON body can carry, and never anything it could call.

### Records (classes with exported readers)

| class | readers |
|---|---|
| `host` | `host-id` `host-os` `host-arch` `host-offers` `host-last-seen` |
| `announcement` | `announcement-lane` `-host` `-repo` `-path` `-item` `-branch` `-pids` `-state` `-expires-at` |
| `reservation` | `reservation-repo` `-version` `-lane` `-expires-at` |
| `message` | `message-cursor` `-time` `-topic` `-kind` `-text` `-author` `-host` `-data` |
| `task` | `task-id` `-what` `-asker` `-asker-host` `-item` `-needs` `-data` `-state` `-taker` `-taker-host` `-outcome` `-log` `-ref` `-posted-at` |

A list read from a record (offers, pids, topic, needs, data) is the caller's own copy, as is a list passed in: changing it leaves the store alone.

Every record carries its host: lanes, pids and checkout paths mean something only on one machine.

### Ops

Hosts:

- `(register-host store id &key os arch offers)` → `host`. Again for the same id: replaces the fields, `last-seen` = now.
- `(find-host store id)` → `host` or NIL. `(list-hosts store)` → hosts sorted by id.

Presence (advisory):

- `(announce store lane host &key repo path item branch pids (state :working) ttl)` → `announcement`, `expires-at` = now + (or ttl lease). A lane has one record per item (NIL is an item of its own): the same lane and item again replaces that record only. `state` is one of `:working :idle :paused`, else `type-error`.
- A live record of another lane on the same host with the same checkout path (trailing `/` ignored): the record is stored, then `announce` warns `checkout-shared` (readers `checkout-shared-announcement`, `checkout-shared-holders`: the other lanes' names, sorted). Same repo in another path, or another host: no warning.
- `(heartbeat store lane &key item state pids)` → the refreshed records, sorted: ITEM's record when ITEM is given (NIL included), else every live record of the lane; each `expires-at` = now + the ttl it was announced with. State and pids change only when given. No such live record: `lane-not-found`.
- `(release-lane store lane &key item)` → T if a live record was dropped, else NIL. ITEM given (NIL included): that record only; else every record of the lane. The lane's version reservations go with its last record. Its tasks stay as they are.
- `(find-announcement store lane &key item)` → the live record of LANE for ITEM (default NIL), or NIL. `(list-announcements store &key host repo lane)` → live records, sorted by `announcement<` (lane, then item, NIL first).
- `(who store &key host pid path repo)` → live records matching every criterion given, sorted by `announcement<`. `pid`: one of the record's pids. `path`: the checkout path itself or a path inside it (`/w/r1/src` is inside `/w/r1`; `/w/r10` is not). No host: any host.

Version reservations (the one place the protocol refuses):

- `(reserve-version store repo version lane &key ttl)` → `reservation`. Version strings are dot-separated decimal numbers, else `type-error`. The holder reserving again refreshes `expires-at`.
- Held by another live lane: `version-held` (`version-held-holder`). Already published: `version-published`. Both are `version-unavailable` (`version-unavailable-repo`, `version-unavailable-version`). Nothing changes.
- Restarts on both: `take-next-version` (also a function, `(take-next-version condition)`) reserves the first free version after the refused one, by `next-version`, skipping held and published ones; `use-value` reserves the version it is given instead.
- `(next-version "0.4.0")` → `"0.5.0"`: add one to the last non-zero part and zero the parts after it, so the bump level stays (`"0.3.1"` → `"0.3.2"`, `"1.0.0"` → `"2.0.0"`, `"0.0.0"` → `"0.0.1"`).
- `(release-version store repo version lane)` → T if that lane held it, else NIL.
- `(list-reservations store &key repo)` → live ones, by repo, then by version number.
- `(mark-published store repo version &key lane host)` → the board message it posts. Records the version as published and drops its reservation. Again for a published version: posts nothing, → the first message, or NIL once that message was deleted. `(version-published-p store repo version)`.
- `(mark-repo-created store repo &key lane host)` → the board message it posts.

Board:

- Topics (type `topic`, `topicp`): `:everyone`, `(:repo name)`, `(:lane name)`, `(:host id)`, names are strings. Kinds (type `board-kind`): `:notice :question :warning`.
- `(post-message store topic kind text &key author host data)` → `message`. Cursors start at 1 and go up by one per message. A bad topic, kind, text or data: `type-error`, nothing posted.
- `(read-messages store &key (after 0) topics limit)` → messages with a cursor above `after`, in cursor order, only those on one of `topics` when given, at most `limit` (the oldest first); second value: the cursor of the last one returned, or `after` when none.
- `(wait-messages store &key (after 0) topics limit (timeout 30))` → as `read-messages`, but blocks up to `timeout` real seconds until a matching message exists. Wakes on a post from another thread; a post on another topic does not end the wait. Timeout: NIL and `after`.
- `(board-cursor store)` → the newest cursor, 0 on an empty board.
- `mark-published` posts to `(:repo repo)`, kind `:notice`, data `(:event :published :repo repo :version version)`. `mark-repo-created` posts to `:everyone`, `:notice`, `(:event :repo-created :repo repo)`. Text is a human line, free form.
- **Messages are data for the reader.** No op reads, parses or acts on a message's text or data, and a message carries no owner authority.

Work queue (the protocol keeps it; it runs nothing):

- `(post-task store what asker &key host item needs data)` → `task`, ids from 1 up, state `:open`. `what` is the instructions, a string. `host` is the asker's host, `item` the queue item the task belongs to (the asker keeps its claim; this is a sub-task).
- `(fits-p needs offers)`: every key in the `needs` plist is in `offers` with an `equal` value, or meets its limits (0.7.0). No needs fit anything.
- `(take-task store lane &key host offers id)` → the task, now `:taken` with taker and taker host, or NIL.
  - No `id`: the oldest open task whose needs fit `offers`. `offers` defaults to the registered host's offers (none for an unknown host).
  - `id`: that task, needs not checked. Unknown id: `task-not-found`. Not open: `task-already-taken` (`task-already-taken-id`, `-taker`), with restart `take-next-task` (also a function) → the oldest fitting open task for the same lane, host and offers, or NIL.
- `(report-result store id lane outcome &key log ref)` → the task, now `:done` with `outcome` (`:pass` or `:fail`, else `type-error`), `log` and `ref` (artefact path or branch). Posts a `:notice` to `(:lane asker)` from the taker, data `(:event :task-done :task id :outcome outcome)`. Only the lane holding a `:taken` task may report: else `task-not-held` (`task-not-held-id`, `-lane`, `-taker`).
- `(release-task store id lane)` → the task back to `:open`, taker cleared. Same `task-not-held` rule.
- `(find-task store id)`, `(list-tasks store &key state asker taker)` → by id.

### Conditions

- `collab-error` (error) is the root: `lane-not-found`, `version-unavailable` → `version-held`, `version-published`; `task-not-found`, `task-already-taken`, `task-not-held`. Each has slots, readers and a `:report`.
- `checkout-shared` is a `warning`: presence is advisory, `muffle-warning` applies.
- `lane-not-found` has no restart: a heartbeat cannot bring a lane back; the agent announces again.
- Restarts: `take-next-version`, `use-value` (reservations), `take-next-task` (queue), each established where the op can recover. Conditions are signalled after the store lock is released, so a handler may call the store.

### Conformance suite

- System `collab-protocol/conformance` (`tests/conformance/`): the store cases, written against the generic functions only.
- `collab-protocol/conformance:*store-factory*`: a function `(&key clock lease)` → a fresh empty store. `(run-conformance factory &key systems style)` binds it and runs the suite with the given extra test systems. → true when all pass.
- `collab-protocol/tests` runs it on `memory-store`, plus memory-only cases. A backend's test-op calls `run-conformance` with its own factory.

### Decisions (locked for slice 1)

- Names: `collab-protocol`, `collab-backend-sql`, `collab-mcp` (MCP tool `collab`).
- Store: plain tables (default, can change): no blackboard rehost in this slice.
- Advisory everywhere (warn and carry on) except version reservation, which refuses (default, can change).
- No runner in any slice: the protocol and the server never execute a task.
- Needs matching was plain data equality here; since 0.7.0 "task fits host" (ranges, lists of Lisps, devices) is a Datalog rule; who may write which record goes to `policy-protocol` with the LAN slice.
- Not in slice 1: SQL store, server, auth, policy rules, task leases and expiry, env facts and drift, restart gaps.

## Delete brief (#12, 0.4.0)

Test data written to a live store (a smoke-test reservation, a board message, a task) can be removed by id. Three generic functions, on every store; `tests/conformance/delete-test.lisp` (11 cases) is the spec.

### API

- `(delete-message store cursor)` → T if a message with CURSOR was on the board and is gone now, else NIL. CURSOR: a positive integer, else `type-error`.
- `(delete-task store id)` → T if task ID existed (any state: open, taken, done) and is gone now, else NIL. ID: a positive integer, else `type-error`.
- `(delete-reservation store repo version)` → T if a live reservation of VERSION of REPO existed, whoever held it, and is gone now, else NIL. REPO a string, VERSION a `version-string`, else `type-error`.
- Exported from `collab-protocol` (already in `src/package.lisp`), with a `defgeneric` and docstring in `src/protocol.lisp` and methods on `memory-store`.

### Behaviour

- Cursors and task ids are never reused: `board-cursor` stays where it was, the next post or task gets the next number. A deleted cursor is still a valid `:after`.
- A deleted message is gone from `read-messages` and `wait-messages`. A deleted task is gone from `find-task`, `list-tasks` and the open queue; `take-task :id`, `release-task` and `report-result` on it signal `task-not-found`.
- `delete-reservation` frees the version: another lane may reserve it at once. An expired reservation counts as gone (NIL). A published version is not a reservation: `delete-reservation` answers NIL and the version stays published.
- Deleting a publish notice keeps the published mark: `version-published-p` stays true, `reserve-version` still refuses with `version-published`, and `mark-published` again posts nothing and returns NIL (the first message is gone).
- Nothing else changes: hosts, announcements, other messages, tasks and reservations stay.
- Deletes signal no `collab-error`: a missing record is NIL.

### Decisions (locked)

- Three functions named after the record (`delete-message`, `delete-task`, `delete-reservation`), not one function with a kind argument.
- By id only: no bulk delete, no filter, no "delete all of a lane".
- No authority check here: who may delete goes to `policy-protocol` with the LAN slice, like every other write.
- No backward-compat shims. Version 0.4.0 (new API).

### After this

- collab-backend-sql: the three methods on `sql-store` (`DELETE … WHERE`), so its conformance run stays green; minor bump.
- collab-mcp: ops `delete-message` (**cursor**), `delete-task` (**id**), `delete-reservation` (**repo**, **version**) on the same functions, results `{"deleted":bool}`; a demo row.
