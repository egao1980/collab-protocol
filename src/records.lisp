(in-package #:collab-protocol)

;;; Records. A store never changes a record it has handed out: an update
;;; stores a new instance.

(defclass host ()
  ((id :initarg :id :reader host-id :documentation "Host id, a string.")
   (os :initarg :os :initform nil :reader host-os :documentation "Operating system, a string or NIL.")
   (arch :initarg :arch :initform nil :reader host-arch :documentation "Architecture, a string or NIL.")
   (offers :initarg :offers :initform '() :reader host-offers
           :documentation "Plist of plain data: what the host offers to tasks.")
   (last-seen :initarg :last-seen :reader host-last-seen
              :documentation "Store time of the last registration."))
  (:documentation "A machine that lanes run on."))

(defclass announcement ()
  ((lane :initarg :lane :reader announcement-lane :documentation "Lane name.")
   (host :initarg :host :reader announcement-host :documentation "Host id the lane runs on.")
   (repo :initarg :repo :initform nil :reader announcement-repo :documentation "Repository name or NIL.")
   (path :initarg :path :initform nil :reader announcement-path :documentation "Checkout path on the host or NIL.")
   (item :initarg :item :initform nil :reader announcement-item :documentation "Queue item the lane works on, or NIL.")
   (branch :initarg :branch :initform nil :reader announcement-branch :documentation "Branch name or NIL.")
   (pids :initarg :pids :initform '() :reader announcement-pids :documentation "Process ids on the host.")
   (state :initarg :state :initform :working :reader announcement-state
          :documentation "One of :WORKING :IDLE :PAUSED.")
   (expires-at :initarg :expires-at :reader announcement-expires-at
               :documentation "Store time at which the record is gone.")
   (ttl :initarg :ttl :reader %announcement-ttl))
  (:documentation "What a lane says about itself: where it works and until when."))

(defclass reservation ()
  ((repo :initarg :repo :reader reservation-repo :documentation "Repository name.")
   (version :initarg :version :reader reservation-version :documentation "Reserved version string.")
   (lane :initarg :lane :reader reservation-lane :documentation "Holding lane.")
   (expires-at :initarg :expires-at :reader reservation-expires-at
               :documentation "Store time at which the reservation is gone."))
  (:documentation "A lane's hold on a version of a repository."))

(defclass message ()
  ((cursor :initarg :cursor :reader message-cursor :documentation "Board position, from 1 up.")
   (time :initarg :time :reader message-time :documentation "Store time of the post.")
   (topic :initarg :topic :reader message-topic :documentation "A TOPIC.")
   (kind :initarg :kind :reader message-kind :documentation "A BOARD-KIND.")
   (text :initarg :text :reader message-text :documentation "Human text, never acted on.")
   (author :initarg :author :initform nil :reader message-author :documentation "Author lane or NIL.")
   (host :initarg :host :initform nil :reader message-host :documentation "Author host or NIL.")
   (data :initarg :data :initform nil :reader message-data :documentation "Plain data or NIL.")
   (reply-to :initarg :reply-to :initform nil :reader message-reply-to
             :documentation "Cursor of the message this one replies to, or NIL.")
   (key :initarg :key :initform nil :reader message-key
        :documentation "A string or NIL. A newer message with the same topic and key replaces this one.")
   (expires-at :initarg :expires-at :initform nil :reader message-expires-at
               :documentation "Store time from which it is no news, or NIL.")
   (answered-by :initarg :answered-by :initform nil :reader message-answered-by
                :documentation "Of a question: the cursor of its first answer, or NIL.")
   (replaced-by :initarg :replaced-by :initform nil :reader message-replaced-by
                :documentation "Cursor of the message that took its place, or NIL."))
  (:documentation "A message on the board: data for its reader."))

(defclass bid ()
  ((lane :initarg :lane :reader bid-lane :documentation "The bidding lane.")
   (host :initarg :host :initform nil :reader bid-host :documentation "Its host or NIL.")
   (offers :initarg :offers :initform '() :reader bid-offers :documentation "Plist that must meet the needs.")
   (fit :initarg :fit :initform nil :reader bid-fit :documentation "0 to 100, how well it suits the lane, or NIL.")
   (cost :initarg :cost :initform nil :reader bid-cost :documentation "A real from 0, in the unit the asker means, or NIL.")
   (ready-at :initarg :ready-at :initform nil :reader bid-ready-at :documentation "Store time the result is promised for, or NIL.")
   (time :initarg :time :reader bid-time :documentation "Store time of the bid."))
  (:documentation "What a lane offers for a task that asks for bids."))

(defclass task ()
  ((id :initarg :id :reader task-id :documentation "Task id, from 1 up.")
   (what :initarg :what :reader task-what :documentation "The instructions, a string.")
   (asker :initarg :asker :reader task-asker :documentation "The asking lane.")
   (asker-host :initarg :asker-host :initform nil :reader task-asker-host :documentation "The asker's host or NIL.")
   (item :initarg :item :initform nil :reader task-item :documentation "Queue item the task belongs to, or NIL.")
   (needs :initarg :needs :initform '() :reader task-needs :documentation "Plist the taker's offers must fit.")
   (data :initarg :data :initform nil :reader task-data :documentation "Plain data or NIL.")
   (state :initarg :state :initform :open :reader task-state :documentation "One of :OPEN :BIDDING :TAKEN :DONE.")
   (taker :initarg :taker :initform nil :reader task-taker :documentation "The taking lane or NIL.")
   (taker-host :initarg :taker-host :initform nil :reader task-taker-host :documentation "The taker's host or NIL.")
   (outcome :initarg :outcome :initform nil :reader task-outcome :documentation ":PASS, :FAIL or NIL.")
   (log :initarg :log :initform nil :reader task-log :documentation "Log path or NIL.")
   (ref :initarg :ref :initform nil :reader task-ref :documentation "Artefact path or branch, or NIL.")
   (posted-at :initarg :posted-at :reader task-posted-at :documentation "Store time of the post.")
   (call :initarg :call :initform nil :reader task-call :documentation "For a task that asks for bids: (:BY criteria), and :UNTIL time when it has a deadline. Else NIL.")
   (bids :initarg :bids :initform '() :reader task-bids :documentation "Its BIDs, the oldest first. They stay after the award."))
  (:documentation "A piece of work in the queue. The protocol never runs it."))

(macrolet ((copying (&rest readers)
             `(progn
                ,@(loop for (reader class) in readers
                        collect `(defmethod ,reader :around ((record ,class))
                                   (copy-tree (call-next-method)))))))
  ;; A list read from a record is the caller's own: changing it leaves the
  ;; stored record as it was.
  (copying (host-offers host)
           (announcement-pids announcement)
           (message-topic message)
           (message-data message)
           (task-needs task)
           (task-data task)
           (task-call task)
           (task-bids task)
           (bid-offers bid)))

(defun announcement< (a b)
  "The order of announcement lists: by lane, then by item, NIL first."
  (let ((la (announcement-lane a))
        (lb (announcement-lane b)))
    (cond ((string< la lb) t)
          ((string< lb la) nil)
          (t (let ((ia (announcement-item a))
                   (ib (announcement-item b)))
               (cond ((null ib) nil)
                     ((null ia) t)
                     (t (and (string< ia ib) t))))))))

(defun %copy-announcement (old &rest changes)
  "→ a new announcement like OLD with the initargs in CHANGES."
  (apply #'make-instance 'announcement
         (append changes
                 (list :lane (announcement-lane old) :host (announcement-host old)
                       :repo (announcement-repo old) :path (announcement-path old)
                       :item (announcement-item old) :branch (announcement-branch old)
                       :pids (announcement-pids old) :state (announcement-state old)
                       :expires-at (announcement-expires-at old)
                       :ttl (%announcement-ttl old)))))

(defun %copy-message (old &rest changes)
  "→ a new message like OLD with the initargs in CHANGES."
  (apply #'make-instance 'message
         (append changes
                 (list :cursor (message-cursor old) :time (message-time old)
                       :topic (message-topic old) :kind (message-kind old)
                       :text (message-text old) :author (message-author old)
                       :host (message-host old) :data (message-data old)
                       :reply-to (message-reply-to old) :key (message-key old)
                       :expires-at (message-expires-at old)
                       :answered-by (message-answered-by old)
                       :replaced-by (message-replaced-by old)))))

(defun %copy-task (old &rest changes)
  "→ a new task like OLD with the initargs in CHANGES."
  (apply #'make-instance 'task
         (append changes
                 (list :id (task-id old) :what (task-what old) :asker (task-asker old)
                       :asker-host (task-asker-host old) :item (task-item old)
                       :needs (task-needs old) :data (task-data old)
                       :state (task-state old) :taker (task-taker old)
                       :taker-host (task-taker-host old) :outcome (task-outcome old)
                       :log (task-log old) :ref (task-ref old)
                       :posted-at (task-posted-at old) :call (task-call old) :bids (task-bids old)))))

(defun %live-p (expires-at now)
  "Expiry rule: live while NOW < EXPIRES-AT."
  (< now expires-at))

(loop for (reader doc)
        in '((host-id "→ the host id, a string.")
             (host-os "→ the host's operating system, or NIL.")
             (host-arch "→ the host's architecture, or NIL.")
             (host-offers "→ the plist of what the host offers to tasks.")
             (host-last-seen "→ the store time of the host's last registration.")
             (announcement-lane "→ the lane name.")
             (announcement-host "→ the host id the lane runs on.")
             (announcement-repo "→ the repository name, or NIL.")
             (announcement-path "→ the checkout path on the host, or NIL.")
             (announcement-item "→ the queue item the lane works on, or NIL.")
             (announcement-branch "→ the branch name, or NIL.")
             (announcement-pids "→ the lane's process ids on its host.")
             (announcement-state "→ :WORKING, :IDLE or :PAUSED.")
             (announcement-expires-at "→ the store time at which the record is gone.")
             (reservation-repo "→ the repository name.")
             (reservation-version "→ the reserved version string.")
             (reservation-lane "→ the holding lane.")
             (reservation-expires-at "→ the store time at which the reservation is gone.")
             (message-cursor "→ the message's board position, from 1 up.")
             (message-time "→ the store time of the post.")
             (message-topic "→ the message's TOPIC.")
             (message-kind "→ the message's BOARD-KIND.")
             (message-text "→ the message text, never acted on.")
             (message-author "→ the author lane, or NIL.")
             (message-host "→ the author's host, or NIL.")
             (message-data "→ the message's plain data, or NIL.")
             (task-id "→ the task id, from 1 up.")
             (task-what "→ the task's instructions, a string.")
             (task-asker "→ the asking lane.")
             (task-asker-host "→ the asker's host, or NIL.")
             (task-item "→ the queue item the task belongs to, or NIL.")
             (task-needs "→ the plist the taker's offers must fit.")
             (task-data "→ the task's plain data, or NIL.")
             (task-state "→ :OPEN, :TAKEN or :DONE.")
             (task-taker "→ the taking lane, or NIL.")
             (task-taker-host "→ the taker's host, or NIL.")
             (task-outcome "→ :PASS, :FAIL or NIL.")
             (task-log "→ the log path, or NIL.")
             (task-ref "→ the artefact path or branch, or NIL.")
             (task-posted-at "→ the store time of the post."))
      do (setf (documentation reader 'function) doc))
