(in-package #:collab-protocol/conformance)

;;; Deleting scratch records by id (#12): a board message by cursor, a task
;;; by id, a reservation by repo and version whoever holds it. Ids and
;;; cursors are never reused. Nothing else changes.

(deftest delete-message-drops-it-from-reads
  (let ((store (fresh-store)))
    (dolist (text '("a" "b" "c"))
      (c:post-message store :everyone :notice text))
    (ok (eq t (c:delete-message store 2)))
    (ok (equal '("a" "c") (texts (c:read-messages store))))
    (ok (equal '("c") (texts (c:read-messages store :after 1))))
    (ok (equal '("c") (texts (c:read-messages store :after 2))) "a deleted cursor is still a valid AFTER")
    (ok (null (c:delete-message store 2)) "second delete → NIL")
    (ok (null (c:delete-message store 99)) "never posted → NIL")))

(deftest delete-message-never-reuses-the-cursor
  (let ((store (fresh-store)))
    (c:post-message store :everyone :notice "a")
    (c:post-message store :everyone :notice "b")
    (ok (eq t (c:delete-message store 2)))
    (ok (= 2 (c:board-cursor store)) "the board cursor stays")
    (ok (= 3 (c:message-cursor (c:post-message store :everyone :notice "c"))))
    (ok (eq t (c:delete-message store 1)))
    (ok (eq t (c:delete-message store 3)))
    (ok (null (c:read-messages store)))
    (ok (= 3 (c:board-cursor store)) "an emptied board keeps its cursor")))

(deftest delete-message-of-a-publish-notice-keeps-the-mark
  (let ((store (fresh-store)))
    (let ((notice (c:mark-published store "r" "0.4.0" :lane "a")))
      (ok (eq t (c:delete-message store (c:message-cursor notice)))))
    (ok (c:version-published-p store "r" "0.4.0") "published stays published")
    (ok (null (c:mark-published store "r" "0.4.0" :lane "b"))
        "again: posts nothing; the first message is gone, so NIL")
    (ok (= 1 (c:board-cursor store)))
    (ok (eq :published (handler-case (progn (c:reserve-version store "r" "0.4.0" "b") nil)
                         (c:version-published () :published))))))

(deftest delete-message-refuses-a-bad-cursor
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:delete-message store 0)) 'type-error))
    (ok (signals (setf *sink* (c:delete-message store "1")) 'type-error))
    (ok (signals (setf *sink* (c:delete-message store nil)) 'type-error))))

(deftest delete-task-drops-it-in-any-state
  (let ((store (fresh-store)))
    (dolist (what '("one" "two" "three" "four"))
      (c:post-task store what "asker"))
    (c:take-task store "l" :id 2)
    (c:take-task store "l" :id 3)
    (c:report-result store 3 "l" :pass)
    (ok (eq t (c:delete-task store 1)) "open")
    (ok (eq t (c:delete-task store 2)) "taken")
    (ok (eq t (c:delete-task store 3)) "done")
    (ok (null (c:find-task store 1)))
    (ok (equal '(4) (ids (c:list-tasks store))))
    (ok (null (c:delete-task store 1)) "second delete → NIL")
    (ok (null (c:delete-task store 99)) "never posted → NIL")))

(deftest a-deleted-task-leaves-the-queue
  (let ((store (fresh-store)))
    (c:post-task store "one" "asker")
    (c:post-task store "two" "asker")
    (ok (eq t (c:delete-task store 1)))
    (ok (= 2 (c:task-id (c:take-task store "l"))) "the oldest open task is now 2")
    (ok (null (c:take-task store "l")) "nothing else is open")
    (ok (= 3 (c:task-id (c:post-task store "three" "asker"))) "ids are never reused")
    (ok (signals (setf *sink* (c:take-task store "l" :id 1)) 'c:task-not-found))
    (ok (signals (setf *sink* (c:release-task store 1 "l")) 'c:task-not-found))
    (ok (signals (setf *sink* (c:report-result store 1 "l" :pass)) 'c:task-not-found))))

(deftest delete-task-refuses-a-bad-id
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:delete-task store 0)) 'type-error))
    (ok (signals (setf *sink* (c:delete-task store "1")) 'type-error))))

(deftest delete-reservation-whoever-holds-it
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "1.0.0" "a")
    (c:reserve-version store "r" "2.0.0" "b")
    (ok (eq t (c:delete-reservation store "r" "1.0.0")) "no lane needed")
    (ok (equal '("2.0.0") (mapcar #'c:reservation-version (c:list-reservations store))))
    (ok (equal "b" (c:reservation-lane (c:reserve-version store "r" "1.0.0" "b")))
        "the version is free again")
    (ok (eq t (c:delete-reservation store "r" "1.0.0")))
    (ok (null (c:delete-reservation store "r" "1.0.0")) "second delete → NIL")
    (ok (null (c:delete-reservation store "other" "1.0.0")) "never reserved → NIL")))

(deftest delete-reservation-is-not-unpublish
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:mark-published store "r" "3.0.0")
    (ok (null (c:delete-reservation store "r" "3.0.0")) "a published version is no reservation")
    (ok (c:version-published-p store "r" "3.0.0"))
    (c:reserve-version store "r" "4.0.0" "a" :ttl 10)
    (funcall advance 10)
    (ok (null (c:delete-reservation store "r" "4.0.0")) "an expired reservation → NIL")))

(deftest delete-reservation-refuses-bad-arguments
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:delete-reservation store "r" "one")) 'type-error))
    (ok (signals (setf *sink* (c:delete-reservation store nil "1.0.0")) 'type-error))))

(deftest deleting-leaves-other-records-alone
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i")
    (c:register-host store "mac")
    (c:post-message store :everyone :notice "keep")
    (c:post-message store :everyone :notice "drop")
    (c:post-task store "keep" "asker")
    (c:post-task store "drop" "asker")
    (c:reserve-version store "r" "1.0.0" "l")
    (c:reserve-version store "r" "2.0.0" "l")
    (c:delete-message store 2)
    (c:delete-task store 2)
    (c:delete-reservation store "r" "2.0.0")
    (ok (equal '("keep") (texts (c:read-messages store))))
    (ok (equal '(1) (ids (c:list-tasks store))))
    (ok (equal '("1.0.0") (mapcar #'c:reservation-version (c:list-reservations store))))
    (ok (equal '("l") (lanes (c:list-announcements store))))
    (ok (c:find-host store "mac"))))
