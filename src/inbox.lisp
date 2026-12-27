(in-package #:collab-protocol)

;;; What one reader (a lane on a host) gets of the board. The rules are here, on message
;;; records; a store finds the records and keeps the readings.

(defconstant +first-reading+ 86400
  "A reader seen for the first time starts this many seconds back.")

(defclass reading ()
  ((lane :initarg :lane :reader reading-lane :documentation "The reader's lane.")
   (host :initarg :host :reader reading-host :documentation "The reader's host.")
   (time :initarg :time :reader reading-time :documentation "Store time of the reading."))
  (:documentation "A lane on a host got a message in its inbox."))

(defclass inbox ()
  ((messages :initarg :messages :reader inbox-messages
             :documentation "New messages: warnings, open questions, answers, notices.")
   (more :initarg :more :reader inbox-more
         :documentation "How many new messages the limit left for the next reading.")
   (open :initarg :open :reader inbox-open
         :documentation "Questions to this lane it has read and nobody answered.")
   (release-count :initarg :release-count :reader inbox-release-count
                  :documentation "Versions published since the last reading.")
   (releases :initarg :releases :reader inbox-releases
             :documentation "(REPO . VERSION), the newest of each of the reader's repos."))
  (:documentation "One reading of the board by a lane on a host."))

(defun release-message-p (message)
  "True for the notice MARK-PUBLISHED posts."
  (let ((data (message-data message)))
    (and (consp data) (eq :published (%plist-value data :event)))))

(defun current-message-p (message now)
  "True when MESSAGE is news at NOW: not expired, not replaced, and no question that
has its answer."
  (and (or (null (message-expires-at message))
           (%live-p (message-expires-at message) now))
       (null (message-replaced-by message))
       (null (message-answered-by message))))

(defun inbox-topics (lane host repos)
  "The topics that concern LANE on HOST working with REPOS."
  (list* :everyone (list :lane lane) (list :host host)
         (loop for repo in (remove-duplicates repos :test #'equal)
               collect (list :repo repo))))

(defun own-message-p (message lane host)
  "True when LANE on HOST posted MESSAGE."
  (and (equal lane (message-author message))
       (or (null (message-host message)) (equal host (message-host message)))))

(defun %inbox-rank (message)
  (ecase (message-kind message) (:warning 0) (:question 1) (:answer 2) (:notice 3)))

(defun %inbox< (a b)
  (let ((rank-a (%inbox-rank a))
        (rank-b (%inbox-rank b)))
    (or (< rank-a rank-b)
        (and (= rank-a rank-b) (< (message-cursor a) (message-cursor b))))))

(defun arrange-inbox (unread open releases &key lane host repos now limit)
  "→ the INBOX of LANE on HOST at NOW. UNREAD: the messages on its topics it has not
read. OPEN: the questions to it that it has read. RELEASES: the release messages since its
last reading, in cursor order. A store drops nothing from these lists; the rules do."
  (let* ((news (sort (remove-if (lambda (m)
                                  (or (release-message-p m)
                                      (own-message-p m lane host)
                                      (not (current-message-p m now))))
                                unread)
                     #'%inbox<))
         (shown (min limit (length news)))
         (newest '()))
    (dolist (message releases)
      (let* ((data (message-data message))
             (repo (%plist-value data :repo)))
        (when (member repo repos :test #'equal)
          (setf newest (acons repo (%plist-value data :version)
                              (remove repo newest :key #'car :test #'equal))))))
    (make-instance 'inbox
                   :messages (subseq news 0 shown)
                   :more (- (length news) shown)
                   :open (remove-if-not (lambda (m) (current-message-p m now)) open)
                   :release-count (length releases)
                   :releases (reverse newest))))
