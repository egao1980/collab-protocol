(in-package #:collab-protocol)

;;; Conditions. Ops signal them after the store lock is released, so a
;;; handler may call the store.

(define-condition collab-error (error)
  ()
  (:documentation "Root of the errors a collab store signals."))

(define-condition store-not-empty (collab-error)
  ((store :initarg :store :reader store-not-empty-store :documentation "The store."))
  (:report (lambda (c s)
             (format s "~A holds records already; LOAD-RECORDS fills an empty store."
                     (store-not-empty-store c))))
  (:documentation "LOAD-RECORDS on a store that holds records."))

(define-condition unknown-record (collab-error)
  ((record :initarg :record :reader unknown-record-record :documentation "The row."))
  (:report (lambda (c s)
             (format s "Not a record of a collab store: ~S" (unknown-record-record c))))
  (:documentation "LOAD-RECORDS got a row of a kind it does not know."))

(define-condition lane-not-found (collab-error)
  ((lane :initarg :lane :reader lane-not-found-lane
         :documentation "The lane name asked for."))
  (:report (lambda (condition stream)
             (format stream "No live lane ~S: announce it again."
                     (lane-not-found-lane condition))))
  (:documentation "The lane is unknown or its announcement expired. No restart:
a heartbeat cannot bring a lane back."))

(define-condition version-unavailable (collab-error)
  ((repo :initarg :repo :reader version-unavailable-repo
         :documentation "The repository.")
   (version :initarg :version :reader version-unavailable-version
            :documentation "The refused version string."))
  (:report (lambda (condition stream)
             (format stream "Version ~A of ~A is not available."
                     (version-unavailable-version condition)
                     (version-unavailable-repo condition))))
  (:documentation "A version cannot be reserved. Restarts: TAKE-NEXT-VERSION,
USE-VALUE."))

(define-condition version-held (version-unavailable)
  ((holder :initarg :holder :reader version-held-holder
           :documentation "The lane holding the version."))
  (:report (lambda (condition stream)
             (format stream "Version ~A of ~A is held by lane ~S."
                     (version-unavailable-version condition)
                     (version-unavailable-repo condition)
                     (version-held-holder condition))))
  (:documentation "Another live lane holds the version."))

(define-condition version-published (version-unavailable)
  ()
  (:report (lambda (condition stream)
             (format stream "Version ~A of ~A is already published."
                     (version-unavailable-version condition)
                     (version-unavailable-repo condition))))
  (:documentation "The version is already published."))

(define-condition task-not-found (collab-error)
  ((id :initarg :id :reader task-not-found-id
       :documentation "The task id asked for."))
  (:report (lambda (condition stream)
             (format stream "No task with id ~S." (task-not-found-id condition))))
  (:documentation "No task has that id."))

(define-condition message-not-found (collab-error)
  ((cursor :initarg :cursor :reader message-not-found-cursor
           :documentation "The cursor asked for."))
  (:report (lambda (condition stream)
             (format stream "No message ~S on the board." (message-not-found-cursor condition))))
  (:documentation "No message has that cursor, or it was deleted."))

(define-condition task-already-taken (collab-error)
  ((id :initarg :id :reader task-already-taken-id
       :documentation "The task id.")
   (taker :initarg :taker :reader task-already-taken-taker
          :documentation "The lane that took it."))
  (:report (lambda (condition stream)
             (format stream "Task ~S is already taken by lane ~S."
                     (task-already-taken-id condition)
                     (task-already-taken-taker condition))))
  (:documentation "The task asked for by id is not open. Restart:
TAKE-NEXT-TASK."))

(define-condition task-wants-bids (task-already-taken)
  ()
  (:report (lambda (condition stream)
             (format stream "Task ~S asks for bids: place one and wait for the award."
                     (task-already-taken-id condition))))
  (:documentation "The task asked for by id goes to a bid, not to the first
taker. TASK-ALREADY-TAKEN-TAKER is NIL. Restart: TAKE-NEXT-TASK."))

(define-condition task-takes-no-bids (collab-error)
  ((id :initarg :id :reader task-takes-no-bids-id
       :documentation "The task id.")
   (state :initarg :state :reader task-takes-no-bids-state
          :documentation "Its state."))
  (:report (lambda (condition stream)
             (format stream "Task ~S is ~(~A~) and takes no bids."
                     (task-takes-no-bids-id condition)
                     (task-takes-no-bids-state condition))))
  (:documentation "A bid, its withdrawal or an award for a task that is not
:BIDDING: it goes to the first taker, or it was awarded."))

(define-condition bids-open (collab-error)
  ((id :initarg :id :reader bids-open-id
       :documentation "The task id.")
   (asker :initarg :asker :reader bids-open-asker
          :documentation "The lane that may ask for the award now.")
   (until :initarg :until :initform nil :reader bids-open-until
          :documentation "Store time from which every lane may, or NIL: never."))
  (:report (lambda (condition stream)
             (format stream "Task ~S still takes bids: only its asker ~S may ask for the award~@[ before ~A~]."
                     (bids-open-id condition) (bids-open-asker condition)
                     (bids-open-until condition))))
  (:documentation "An award that somebody other than the asker asked for before
the deadline of the call, or of a call without one."))

(define-condition task-not-held (collab-error)
  ((id :initarg :id :reader task-not-held-id
       :documentation "The task id.")
   (lane :initarg :lane :reader task-not-held-lane
         :documentation "The lane that asked.")
   (taker :initarg :taker :reader task-not-held-taker
          :documentation "The lane holding the task, or NIL."))
  (:report (lambda (condition stream)
             (format stream "Lane ~S does not hold task ~S (taker: ~S)."
                     (task-not-held-lane condition)
                     (task-not-held-id condition)
                     (task-not-held-taker condition))))
  (:documentation "Only the lane holding a :TAKEN task may report or release it."))

(define-condition checkout-shared (warning)
  ((announcement :initarg :announcement :reader checkout-shared-announcement
                 :documentation "The announcement just stored.")
   (holders :initarg :holders :reader checkout-shared-holders
            :documentation "The other live lanes on that checkout, sorted."))
  (:report (lambda (condition stream)
             (format stream "Lane ~S shares its checkout ~A with ~{~S~^, ~}."
                     (announcement-lane (checkout-shared-announcement condition))
                     (announcement-path (checkout-shared-announcement condition))
                     (checkout-shared-holders condition))))
  (:documentation "Advisory: another live lane on the same host announced the
same checkout path. The announcement is stored either way."))

(loop for (reader doc)
        in '((lane-not-found-lane "→ the lane name of a LANE-NOT-FOUND.")
             (version-unavailable-repo "→ the repository of a VERSION-UNAVAILABLE.")
             (version-unavailable-version "→ the refused version of a VERSION-UNAVAILABLE.")
             (version-held-holder "→ the lane holding the version of a VERSION-HELD.")
             (task-not-found-id "→ the task id of a TASK-NOT-FOUND.")
             (task-already-taken-id "→ the task id of a TASK-ALREADY-TAKEN.")
             (task-already-taken-taker "→ the lane that took the task.")
             (task-not-held-id "→ the task id of a TASK-NOT-HELD.")
             (task-not-held-lane "→ the lane that asked.")
             (task-not-held-taker "→ the lane holding the task, or NIL.")
             (checkout-shared-announcement "→ the announcement just stored.")
             (checkout-shared-holders "→ the other live lanes on that checkout, sorted."))
      do (setf (documentation reader 'function) doc))

(defun take-next-version (&optional condition)
  "Invoke the TAKE-NEXT-VERSION restart (for CONDITION when given): reserve
the first free version after the refused one. → NIL when no such restart
is active."
  (let ((restart (find-restart 'take-next-version condition)))
    (when restart
      (invoke-restart restart))))

(defun take-next-task (&optional condition)
  "Invoke the TAKE-NEXT-TASK restart (for CONDITION when given): take the
oldest fitting open task instead. → NIL when no such restart is active."
  (let ((restart (find-restart 'take-next-task condition)))
    (when restart
      (invoke-restart restart))))
