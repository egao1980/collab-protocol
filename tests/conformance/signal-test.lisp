(in-package #:collab-protocol/conformance)

;;; Conditions are signalled after the store lock is released: a handler
;;; may call the store. The call runs on another thread, bounded by a join
;;; timeout, so a store that signals under its lock fails instead of hanging.

(defun store-answers-p (store)
  "→ true when another thread can read STORE within 5 s."
  (let ((thread (cc:make-thread (lambda () (c:board-cursor store) t)
                                :name "collab handler probe")))
    (handler-case (cc:join-thread thread :timeout 5)
      (cc:join-timeout ()
        (cc:destroy-thread thread)
        nil))))

(defmacro answered-in-handler ((type store) &body body)
  "Run BODY; in a handler for TYPE, check that STORE answers. → T when it
did, NIL when it did not, :NOT-SIGNALLED when TYPE was never signalled."
  (let ((answered (gensym "ANSWERED")))
    `(let ((,answered :not-signalled))
       (handler-case
           (handler-bind ((,type (lambda (condition)
                                   (declare (ignore condition))
                                   (setf ,answered (store-answers-p ,store)))))
             ,@body)
         (,type () nil))
       ,answered)))

(deftest version-refusals-are-signalled-outside-the-lock
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "1.0.0" "a")
    (ok (eq t (answered-in-handler (c:version-held store)
                (c:reserve-version store "r" "1.0.0" "b")))
        "version-held")
    (c:mark-published store "r" "2.0.0")
    (ok (eq t (answered-in-handler (c:version-published store)
                (c:reserve-version store "r" "2.0.0" "b")))
        "version-published")))

(deftest presence-conditions-are-signalled-outside-the-lock
  (let ((store (fresh-store)))
    (ok (eq t (answered-in-handler (c:lane-not-found store)
                (c:heartbeat store "nobody")))
        "lane-not-found")
    (c:announce store "a" "mac" :path "/w/r")
    (ok (eq t (answered-in-handler (c:checkout-shared store)
                (c:announce store "b" "mac" :path "/w/r")))
        "checkout-shared")))

(deftest queue-refusals-are-signalled-outside-the-lock
  (let ((store (fresh-store)))
    (ok (eq t (answered-in-handler (c:task-not-found store)
                (c:take-task store "a" :id 99)))
        "task-not-found")
    (c:post-task store "t" "asker")
    (c:take-task store "a" :host "mac" :id 1)
    (ok (eq t (answered-in-handler (c:task-already-taken store)
                (c:take-task store "b" :id 1)))
        "task-already-taken")
    (ok (eq t (answered-in-handler (c:task-not-held store)
                (c:report-result store 1 "b" :pass)))
        "task-not-held on report-result")
    (ok (eq t (answered-in-handler (c:task-not-held store)
                (c:release-task store 1 "b")))
        "task-not-held on release-task")))
