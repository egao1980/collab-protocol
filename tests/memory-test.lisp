(in-package #:collab-protocol/tests)

;;; The in-memory store: its own defaults, then the conformance suite on it.

(defun run-suites (system)
  "Run the conformance suite on MEMORY-STORE and the cases of SYSTEM."
  (conformance:run-conformance (lambda (&rest args) (apply #'c:make-memory-store args))
                               :systems (list system)))

(deftest memory-store-is-a-collab-store
  (let ((store (c:make-memory-store)))
    (ok (typep store 'c:memory-store))
    (ok (typep store 'c:collab-store))))

(deftest memory-store-defaults-to-a-300-second-lease
  (ok (= 300 (c:store-lease (c:make-memory-store))))
  (ok (= 45 (c:store-lease (c:make-memory-store :lease 45)))))

(deftest memory-store-default-clock-is-universal-time
  (let* ((before (get-universal-time))
         (now (c:store-now (c:make-memory-store)))
         (after (get-universal-time)))
    (ok (<= before now after))))

(deftest memory-store-reads-the-supplied-clock
  (let* ((now 5)
         (store (c:make-memory-store :clock (lambda () now))))
    (ok (= 5 (c:store-now store)))
    (setf now 9)
    (ok (= 9 (c:store-now store)))
    (ok (= 309 (c:announcement-expires-at (c:announce store "l" "h"))))))

(deftest stores-are-separate
  (let ((a (c:make-memory-store))
        (b (c:make-memory-store)))
    (c:post-message a :everyone :notice "only in a")
    (ok (= 1 (c:board-cursor a)))
    (ok (= 0 (c:board-cursor b)))))

;;; LOAD-RECORDS and COMMIT-RECORDS

(defclass kept-store (memory-store)
  ((kept :initform (make-hash-table :test #'equal) :reader kept)
   (commits :initform 0 :accessor commits)
   (broken :initform nil :accessor broken))
  (:documentation "Keeps its records in a table of rows as well."))

(defmethod commit-records ((store kept-store) changes)
  (when (broken store)
    (error "disk full"))
  (incf (commits store))
  (loop for (kind key value) in changes
        do (if value
               (setf (gethash (list kind key) (kept store)) value)
               (remhash (list kind key) (kept store)))))

(defun kept-rows (store)
  (loop for (kind key) being the hash-keys of (kept store) using (hash-value value)
        collect (list kind key value)))

(defun same-rows-p (a b)
  (and (= (length a) (length b)) (null (set-exclusive-or a b :test #'equal))))

(defun kept-store ()
  "A store on a clock that stands still, with something of everything."
  (let ((store (make-instance 'kept-store :clock (constantly 1000) :lease 60)))
    (announce store "l1" "h1" :repo "r1")
    (announce store "l1" "h1" :item "i")
    (reserve-version store "r1" "0.2.0" "l1")
    (post-message store '(:lane "l1") :question "q" :key "k")
    (post-task store "w" "l1")
    (post-task store "w" "l1")
    (take-task store "l2" :id 2)
    (call-for-bids store "b" "l1")
    (place-bid store 3 "l2" :cost 1)
    store))

(defparameter *one-change*
  (list (cons "register-host" (lambda (s) (register-host s "h1" :os "macos")))
        (cons "announce" (lambda (s) (announce s "l2" "h1")))
        (cons "heartbeat" (lambda (s) (heartbeat s "l1" :state :idle)))
        (cons "release-lane" (lambda (s) (release-lane s "l1")))
        (cons "reserve-version" (lambda (s) (reserve-version s "r1" "0.3.0" "l1")))
        (cons "release-version" (lambda (s) (release-version s "r1" "0.2.0" "l1")))
        (cons "delete-reservation" (lambda (s) (delete-reservation s "r1" "0.2.0")))
        (cons "mark-published" (lambda (s) (mark-published s "r1" "0.2.0")))
        (cons "mark-repo-created" (lambda (s) (mark-repo-created s "r9")))
        (cons "answer" (lambda (s) (post-message s :everyone :answer "a" :reply-to 1)))
        (cons "replace" (lambda (s) (post-message s '(:lane "l1") :notice "n" :key "k")))
        (cons "read-inbox" (lambda (s) (read-inbox s "l1" "h1")))
        (cons "delete-message" (lambda (s) (delete-message s 1)))
        (cons "post-task" (lambda (s) (post-task s "w" "l1")))
        (cons "take-task" (lambda (s) (take-task s "l2")))
        (cons "release-task" (lambda (s) (release-task s 2 "l2")))
        (cons "report-result" (lambda (s) (report-result s 2 "l2" :pass)))
        (cons "delete-task" (lambda (s) (delete-task s 1)))
        (cons "call-for-bids" (lambda (s) (call-for-bids s "b" "l1")))
        (cons "place-bid" (lambda (s) (place-bid s 3 "l1")))
        (cons "withdraw-bid" (lambda (s) (withdraw-bid s 3 "l2")))
        (cons "award-task" (lambda (s) (award-task s 3 "l1")))))

(deftest-parametrize an-op-is-one-commit
    ((case) :rows (mapcar #'list *one-change*))
  (let* ((store (kept-store))
         (before (store-records store))
         (commits (commits store)))
    (ok (same-rows-p before (kept-rows store)) "the rows kept so far are the records")
    (testing "one that fails changes nothing"
      (setf (broken store) t)
      (ok (signals (funcall (cdr case) store) 'error) (car case))
      (ok (same-rows-p before (store-records store)))
      (setf (broken store) nil))
    (testing "and can be done again"
      (funcall (cdr case) store)
      (ok (= (1+ commits) (commits store)) (car case))
      (ok (not (same-rows-p before (store-records store))))
      (ok (same-rows-p (store-records store) (kept-rows store))))))

(deftest-parametrize no-change-is-no-commit
    ((name function) :rows
     (list (list "peek" (lambda (s) (read-inbox s "l1" "h1" :peek t)))
           (list "lists" (lambda (s)
                           (list-announcements s) (list-reservations s) (list-tasks s)
                           (read-messages s) (waiting-messages s "h1") (store-records s)))
           (list "nothing released" (lambda (s) (release-lane s "l9")))
           (list "refused" (lambda (s)
                             (handler-case (reserve-version s "r1" "0.2.0" "l9")
                               (version-held () nil))))
           (list "not held" (lambda (s)
                              (handler-case (release-task s 1 "l9") (task-not-held () nil))))
           (list "no bid" (lambda (s) (withdraw-bid s 3 "l9") (explain-task s 3 "l2")))
           (list "bids open" (lambda (s)
                               (handler-case (award-task s 3 "l2") (bids-open () nil))))))
  (let* ((store (kept-store))
         (commits (commits store)))
    (funcall function store)
    (ok (= commits (commits store)) name)))

(deftest an-expired-record-goes-with-the-next-announcement
  (let* ((now 1000)
         (store (make-instance 'kept-store :clock (lambda () now) :lease 60)))
    (announce store "l1" "h1")
    (reserve-version store "r1" "0.2.0" "l1")
    (incf now 60)
    (ok (null (list-announcements store)))
    (announce store "l2" "h1")
    (ok (equal '(:lane) (mapcar #'first (kept-rows store))))))

(deftest load-records-fills-an-empty-store-only
  (let ((rows (store-records (kept-store))))
    (ok (signals (load-records (kept-store) rows) 'store-not-empty))
    (testing "and does not commit"
      (let ((store (make-instance 'kept-store)))
        (ok (eq store (load-records store rows)))
        (ok (zerop (commits store)))
        (ok (same-rows-p rows (store-records store)))))
    (testing "a row of another kind: nothing is loaded"
      (let ((store (make-instance 'kept-store)))
        (ok (signals (load-records store (append rows '((:cat 1 2)))) 'unknown-record))
        (ok (null (store-records store)))
        (ok (load-records store rows))))))

(deftest records-of-0.6.0-load
  ;; rows as 0.6.0 wrote them, before a task could ask for bids
  (let ((store (load-records (make-memory-store :clock (constantly 1000))
                             '((:counter :task 2)
                               (:task 1 (:what "w" :asker "l1" :needs (:tags ("a")) :state :open
                                         :posted-at 10))
                               (:task 2 (:what "w" :asker "l1" :state :taken :taker "l2"
                                         :posted-at 11))))))
    (ok (null (task-call (find-task store 1))))
    (ok (null (take-task store "l3" :offers '(:tags ("a" "b")))))
    (ok (eql 1 (task-id (take-task store "l3" :offers '(:tags ("a"))))))
    (ok (eq :open (task-state (release-task store 2 "l2"))))
    (ok (eql 3 (task-id (call-for-bids store "b" "l1"))))))
