(in-package #:collab-protocol)

;;; The store protocol. Backends subclass COLLAB-STORE and specialise every
;;; op. A method checks its arguments before it writes anything (TYPE-ERROR
;;; leaves the store unchanged) and signals collab conditions only after
;;; it has released its store lock or transaction.

(defclass collab-store ()
  ((clock :initarg :clock :initform #'get-universal-time :reader %store-clock
          :documentation "Function of no arguments → seconds, a real.")
   (lease :initarg :lease :initform 300 :reader %store-lease
          :documentation "Default time to live, in seconds."))
  (:documentation "Abstract base of collab stores. A store reads time only
from its clock."))

(defgeneric store-now (store)
  (:documentation "→ the value of STORE's clock, in seconds.")
  (:method ((store collab-store))
    (funcall (%store-clock store))))

(defgeneric store-lease (store)
  (:documentation "→ STORE's default time to live, in seconds.")
  (:method ((store collab-store))
    (%store-lease store)))

;;; Hosts

(defgeneric register-host (store id &key os arch offers)
  (:documentation "Record host ID with OS, ARCH and OFFERS (a plist of plain
data, else TYPE-ERROR). Again for the same ID: replaces every field.
LAST-SEEN is now. → the HOST."))

(defgeneric find-host (store id)
  (:documentation "→ the HOST with ID, or NIL."))

(defgeneric list-hosts (store)
  (:documentation "→ every host, sorted by id."))

;;; Presence

(defgeneric announce (store lane host &key repo path item branch pids state ttl)
  (:documentation "Record LANE's work on ITEM (NIL is an item of its own) on HOST,
live until now + (or TTL lease). A lane has one record per item. STATE is
:WORKING (default), :IDLE or :PAUSED, else TYPE-ERROR. The same lane and
item again replaces that record only. When a live record of another lane on
HOST has the same PATH (trailing / ignored), the record is stored, then
CHECKOUT-SHARED is warned. → the ANNOUNCEMENT."))

(defgeneric heartbeat (store lane &key item state pids)
  (:documentation "Move the expiry of LANE's record for ITEM (when given, NIL
included), else of every live record of LANE, to now + the ttl each was
announced with; change STATE and PIDS only when given. No such live record:
LANE-NOT-FOUND. → the new ANNOUNCEMENTs, sorted by ANNOUNCEMENT<."))

(defgeneric release-lane (store lane &key item)
  (:documentation "Drop LANE's record for ITEM (when given, NIL included), else
every record of LANE. The lane's version reservations go with its last
record; its tasks stay. → T if a live record was dropped, else NIL."))

(defgeneric find-announcement (store lane &key item)
  (:documentation "→ LANE's live ANNOUNCEMENT for ITEM (default NIL), or NIL."))

(defgeneric list-announcements (store &key host repo lane)
  (:documentation "→ the live announcements on HOST, of REPO and of LANE (when
given), sorted by ANNOUNCEMENT<."))

(defgeneric who (store &key host pid path repo)
  (:documentation "→ the live announcements matching every criterion given,
sorted by ANNOUNCEMENT<. PID: one of the record's pids. PATH: the checkout
path or a path inside it. No HOST: any host."))

;;; Version reservations

(defgeneric reserve-version (store repo version lane &key ttl)
  (:documentation "Reserve VERSION (dot-separated decimal numbers, else
TYPE-ERROR) of REPO for LANE until now + (or TTL lease). The holder
reserving again refreshes it. Held by another live lane: VERSION-HELD;
published: VERSION-PUBLISHED; nothing changes. Restarts: TAKE-NEXT-VERSION
reserves the first free version after the refused one, USE-VALUE reserves
the version it is given. → the RESERVATION."))

(defgeneric release-version (store repo version lane)
  (:documentation "Drop LANE's reservation of VERSION of REPO. → T if LANE
held it, else NIL."))

(defgeneric list-reservations (store &key repo)
  (:documentation "→ the live reservations (of REPO when given), by repo, then
by version number."))

(defgeneric delete-reservation (store repo version)
  (:documentation "Drop the live reservation of VERSION of REPO, whoever holds it.
→ T if there was one and it is gone now, else NIL (none, expired, or
published: a published version stays published). REPO: a string, VERSION:
a VERSION-STRING, else TYPE-ERROR."))

(defgeneric mark-published (store repo version &key lane host)
  (:documentation "Record VERSION of REPO as published and drop its
reservation. Posts a :NOTICE to (:REPO repo), data (:EVENT :PUBLISHED :REPO
repo :VERSION version). → that MESSAGE. Again for a published version:
posts nothing and → the message the first call posted, or NIL when that
message was deleted."))

(defgeneric version-published-p (store repo version)
  (:documentation "True when VERSION of REPO is recorded as published."))

(defgeneric mark-repo-created (store repo &key lane host)
  (:documentation "Post a :NOTICE to :EVERYONE, data (:EVENT :REPO-CREATED
:REPO repo). → that MESSAGE."))

;;; Board

(defgeneric post-message (store topic kind text &key author host data reply-to key ttl)
  (:documentation "Post TEXT on TOPIC with KIND (a BOARD-KIND). A bad topic,
kind, text or data: TYPE-ERROR, nothing posted. Cursors start at 1 and
go up by one. Wakes WAIT-MESSAGES callers. → the MESSAGE.

REPLY-TO: the cursor of the message this one replies to, else MESSAGE-NOT-FOUND. An
:ANSWER needs it, and closes the question it names. KEY (a string): the older message with
the same topic and key is replaced: it stays in READ-MESSAGES and is in no inbox any more.
TTL (seconds): the message is in no inbox after that."))

(defgeneric read-messages (store &key after topics limit)
  (:documentation "→ the messages with a cursor above AFTER (default 0), in
cursor order, only those on one of TOPICS when given, at most LIMIT (the
oldest first); second value: the cursor of the last one, or AFTER."))

(defgeneric wait-messages (store &key after topics limit timeout)
  (:documentation "As READ-MESSAGES, but wait up to TIMEOUT real seconds
(default 30) until a matching message exists. Timeout: NIL and AFTER."))

(defgeneric board-cursor (store)
  (:documentation "→ the newest cursor, 0 on an empty board."))

(defgeneric delete-message (store cursor)
  (:documentation "Take the message with CURSOR off the board. → T if it was
there and is gone now, else NIL. Cursors are never reused: BOARD-CURSOR
stays, and CURSOR is still a valid :AFTER. Deleting a publish notice keeps
the published mark. CURSOR: a positive integer, else TYPE-ERROR."))

(defgeneric find-message (store cursor)
  (:documentation "→ the MESSAGE with CURSOR, or NIL."))

(defgeneric read-inbox (store lane host &key repos limit peek)
  (:documentation "→ the INBOX of LANE on HOST: what is new on the board since its own
last reading and addressed to everyone, to LANE, to HOST or to a repository in REPOS or in
LANE's live announcements. Its own messages, and expired, replaced or answered ones, are not
in it. At most LIMIT (default 8) messages, warnings and open questions first; the others
come with the next reading. Releases are counted, not listed. The messages returned count as
read by LANE on HOST, unless PEEK. A new reader starts one day back."))

(defgeneric message-readings (store cursor)
  (:documentation "→ the READINGs of the message with CURSOR, oldest first: who got it
in an inbox. No such message: MESSAGE-NOT-FOUND."))

(defgeneric waiting-messages (store host)
  (:documentation "→ a list of (LANE . MESSAGES), by lane: for each lane with a live
announcement on HOST, and each that read its inbox there in the last day, the unread news
addressed to that lane. Lanes without any are left out. Marks nothing."))

;;; Work queue

(defgeneric post-task (store what asker &key host item needs data)
  (:documentation "Queue WHAT (a string) from ASKER on HOST for ITEM. NEEDS (a
plist) and DATA are plain data, else TYPE-ERROR. → the TASK, state :OPEN,
ids from 1 up."))

(defgeneric take-task (store lane &key host offers id)
  (:documentation "Take a task for LANE on HOST. No ID: the oldest open task
whose needs OFFERS meet (UNMET-NEEDS; default: the registered host's offers), or
NIL. ID: that task; unknown: TASK-NOT-FOUND; not open: TASK-ALREADY-TAKEN with
restart TAKE-NEXT-TASK. A task that asks for bids is not open: TASK-WANTS-BIDS,
a TASK-ALREADY-TAKEN. → the TASK, now :TAKEN."))

(defgeneric report-result (store id lane outcome &key log ref)
  (:documentation "Close task ID held by LANE with OUTCOME (:PASS or :FAIL,
else TYPE-ERROR), LOG and REF. Posts a :NOTICE to (:LANE asker). Not held
by LANE: TASK-NOT-HELD. → the TASK, now :DONE."))

(defgeneric release-task (store id lane)
  (:documentation "Put task ID held by LANE back to :OPEN; one that was awarded
to :BIDDING, without LANE's bid. Not held by LANE: TASK-NOT-HELD. → the TASK."))

(defgeneric find-task (store id)
  (:documentation "→ the TASK with ID, or NIL."))

(defgeneric list-tasks (store &key state asker taker)
  (:documentation "→ the tasks matching every criterion given, by id."))

(defgeneric delete-task (store id)
  (:documentation "Drop task ID, in any state (open, taken, done). → T if it
existed and is gone now, else NIL. Ids are never reused. ID: a positive
integer, else TYPE-ERROR."))

;;; Tasks that ask for bids. Nothing here waits for a deadline: somebody asks
;;; for the award.

(defgeneric call-for-bids (store what asker &key host item needs data by within)
  (:documentation "As POST-TASK, for a task that goes to the best bid and not to
the first taker. BY: what counts, in order, one or more of :FIT :COST :READY
(default: all, in this order). WITHIN: seconds to the deadline, from which every
lane may ask for the award. → the TASK, :BIDDING."))

(defgeneric place-bid (store id lane &key host offers fit cost within)
  (:documentation "Bid for task ID as LANE on HOST, in place of its earlier bid.
OFFERS: what must meet the needs (default: the registered host's). FIT: how well
the task suits LANE, an integer from 0 to 100. COST: a real from 0, in the unit
the asker means. WITHIN: seconds to the result. The asker gets a notice, which
the next bid replaces. Unknown: TASK-NOT-FOUND; not :BIDDING:
TASK-TAKES-NO-BIDS. A bid is taken after the deadline too. → the TASK."))

(defgeneric withdraw-bid (store id lane)
  (:documentation "Take back LANE's bid for task ID. Conditions as for
PLACE-BID. → T if it had one, else NIL."))

(defgeneric award-task (store id lane)
  (:documentation "Give task ID to the lane whose bid CHOOSE-BID names, which
gets a notice. LANE asks for it, which has no influence on who wins: the asker at
any time, every other lane from the deadline on, else BIDS-OPEN. Other conditions
as for PLACE-BID. → the TASK, now :TAKEN, or NIL when no bid fits."))

(defgeneric explain-task (store id lane &key host offers)
  (:documentation "Why LANE does not have task ID. → a plist without the keys
whose value is NIL: :TASK id, :STATE, :TAKER, :BID T when LANE has one, :UNMET
the needs (as UNMET-NEEDS gives them) that its bid does not meet, or without one
OFFERS or the offers of HOST, :LOST-TO the lane of the best bid now and :ON the
criterion it is better on. Unknown: TASK-NOT-FOUND. It changes nothing and every
store has it."))

;;; Records as plain data

(defgeneric store-records (store)
  (:documentation "→ everything STORE holds, as plain data: a fresh list of rows
(KIND KEY VALUE), in no stated order. Loaded into another store (LOAD-RECORDS)
they give the same answers, cursors, task ids and read marks. Changes nothing.
In a VALUE that is a plist, a key whose value is NIL is left out.

  :COUNTER     :MESSAGE or :TASK   the last cursor or task id handed out
  :HOST        id                  (:os :arch :offers :last-seen)
  :LANE        (lane item)         (:host :repo :path :branch :pids :state :expires-at :ttl)
  :RESERVATION (repo version)      (:lane :expires-at)
  :PUBLISHED   (repo version)      the cursor of its notice, which may be deleted
  :MESSAGE     cursor              (:time :topic :kind :text :author :host :data :reply-to
                                    :key :expires-at :answered-by :replaced-by)
  :READER      (lane host)         (:time :seen :releases): its last reading, the cursor up
                                   to which nothing is unread, the last release counted
  :READINGS    cursor              ((lane host time) ...), oldest first
  :TASK        id                  (:what :asker :asker-host :item :needs :data :state :taker
                                    :taker-host :outcome :log :ref :posted-at)

Records that expired may be among them."))

(defgeneric load-records (store records)
  (:documentation "Fill STORE, which is empty (else STORE-NOT-EMPTY), with the rows
RECORDS of STORE-RECORDS. → STORE. All of them or none. A row of another kind is
an UNKNOWN-RECORD. COMMIT-RECORDS is not called."))

(defgeneric commit-records (store changes)
  (:documentation "For a subclass of MEMORY-STORE that keeps its records in another
place as well. Called once for each op that changed records, before the op
returns and before any other thread sees the change. CHANGES: the rows of
STORE-RECORDS that are new or different, each once; VALUE is NIL for a record
that is gone. A non-local exit undoes the op: the caller gets the condition and
the store is as before. The store is locked: do not call it from here. The
value is ignored. The method on MEMORY-STORE does nothing."))
