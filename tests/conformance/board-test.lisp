(in-package #:collab-protocol/conformance)

;;; The message board: post, read since a cursor, topics, long-poll wait.

(deftest post-message-returns-the-record-with-a-cursor
  (let* ((store (fresh-store))
         (m (c:post-message store '(:repo "json-protocol") :warning "main is red"
                            :author "fix-42" :host "mac" :data '(:run 17))))
    (ok (typep m 'c:message))
    (ok (= 1 (c:message-cursor m)))
    (ok (= 1000 (c:message-time m)))
    (ok (equal '(:repo "json-protocol") (c:message-topic m)))
    (ok (eq :warning (c:message-kind m)))
    (ok (equal "main is red" (c:message-text m)))
    (ok (equal "fix-42" (c:message-author m)))
    (ok (equal "mac" (c:message-host m)))
    (ok (equal '(:run 17) (c:message-data m)))
    (ok (= 1 (c:board-cursor store)))))

(deftest cursors-increase-by-one-from-one
  (let ((store (fresh-store)))
    (ok (= 0 (c:board-cursor store)) "empty board")
    (ok (equal '(1 2 3)
               (loop for text in '("a" "b" "c")
                     collect (c:message-cursor (c:post-message store :everyone :notice text)))))
    (ok (= 3 (c:board-cursor store)))))

(deftest post-message-refuses-bad-topic-kind-text-or-data
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:post-message store :nowhere :notice "x")) 'type-error))
    (ok (signals (setf *sink* (c:post-message store :everyone :order "x")) 'type-error))
    (ok (signals (setf *sink* (c:post-message store :everyone :notice 42)) 'type-error))
    (ok (signals (setf *sink* (c:post-message store :everyone :notice "x"
                                              :data (list :hook #'car)))
                 'type-error))
    (ok (= 0 (c:board-cursor store)) "nothing was posted")))

(deftest read-messages-after-a-cursor-in-order
  (let ((store (fresh-store)))
    (dolist (text '("a" "b" "c" "d"))
      (c:post-message store :everyone :notice text))
    (multiple-value-bind (messages cursor) (c:read-messages store)
      (ok (equal '("a" "b" "c" "d") (texts messages)) "default: from the start")
      (ok (= 4 cursor)))
    (multiple-value-bind (messages cursor) (c:read-messages store :after 2)
      (ok (equal '("c" "d") (texts messages)))
      (ok (= 4 cursor)))
    (multiple-value-bind (messages cursor) (c:read-messages store :after 4)
      (ok (null messages))
      (ok (= 4 cursor) "nothing new: the cursor stays"))))

(deftest read-messages-limit-takes-the-oldest-first
  (let ((store (fresh-store)))
    (dolist (text '("a" "b" "c" "d"))
      (c:post-message store :everyone :notice text))
    (multiple-value-bind (messages cursor) (c:read-messages store :after 1 :limit 2)
      (ok (equal '("b" "c") (texts messages)))
      (ok (= 3 cursor) "the cursor of the last one returned"))))

(deftest read-messages-filters-by-topics
  (let ((store (fresh-store)))
    (c:post-message store :everyone :notice "all")
    (c:post-message store '(:repo "r1") :notice "r1")
    (c:post-message store '(:lane "l1") :question "to l1")
    (c:post-message store '(:repo "r2") :notice "r2")
    (c:post-message store '(:host "mac") :warning "mac")
    (ok (equal '("all" "r1" "to l1" "r2" "mac") (texts (c:read-messages store))))
    (ok (equal '("r1") (texts (c:read-messages store :topics '((:repo "r1"))))))
    (ok (equal '("all" "to l1" "mac")
               (texts (c:read-messages store :topics '(:everyone (:lane "l1") (:host "mac"))))))
    (multiple-value-bind (messages cursor)
        (c:read-messages store :topics '((:repo "r1")) :after 2)
      (ok (null messages))
      (ok (= 2 cursor) "filtered out: the cursor stays where the reader was"))
    (ok (signals (setf *sink* (c:read-messages store :topics '(:nowhere))) 'type-error))))

(deftest publish-and-new-repo-land-on-the-board
  (let ((store (fresh-store)))
    (let ((m (c:mark-published store "json-protocol" "0.4.0" :lane "fix-42" :host "mac")))
      (ok (typep m 'c:message))
      (ok (equal '(:repo "json-protocol") (c:message-topic m)))
      (ok (eq :notice (c:message-kind m)))
      (ok (equal "fix-42" (c:message-author m)))
      (ok (equal "mac" (c:message-host m)))
      (ok (equal '(:event :published :repo "json-protocol" :version "0.4.0") (c:message-data m)))
      (ok (stringp (c:message-text m))))
    (let ((m (c:mark-repo-created store "collab-mcp" :lane "design" :host "mac")))
      (ok (eq :everyone (c:message-topic m)))
      (ok (eq :notice (c:message-kind m)))
      (ok (equal '(:event :repo-created :repo "collab-mcp") (c:message-data m))))
    (ok (equal '(1 2) (mapcar #'c:message-cursor (c:read-messages store))))))

(deftest mark-published-again-posts-nothing
  (let* ((store (fresh-store))
         (first (c:mark-published store "r" "0.4.0" :lane "a" :host "mac"))
         (again (c:mark-published store "r" "0.4.0" :lane "b" :host "win")))
    (ok (= 1 (c:board-cursor store)) "one message on the board")
    (ok (= (c:message-cursor first) (c:message-cursor again))
        "the second call returns the first message")
    (ok (equal "a" (c:message-author again)))
    (ok (c:version-published-p store "r" "0.4.0"))
    (c:mark-published store "r" "0.5.0")
    (ok (= 2 (c:board-cursor store)) "another version posts")))

(deftest messages-are-stored-as-given
  ;; A message is data for its reader: text that looks like an order is kept
  ;; and returned, never acted on.
  (let ((store (fresh-store)))
    (c:announce store "l" "mac")
    (c:post-message store :everyone :warning "(release-lane store \"l\")" :author "owner")
    (ok (equal '("(release-lane store \"l\")") (texts (c:read-messages store))))
    (ok (equal '("l") (lanes (c:list-announcements store))))))

(deftest wait-messages-returns-at-once-when-there-are-some
  (let ((store (fresh-store)))
    (c:post-message store :everyone :notice "a")
    (multiple-value-bind (messages cursor) (c:wait-messages store :after 0 :timeout 30)
      (ok (equal '("a") (texts messages)))
      (ok (= 1 cursor)))))

(deftest wait-messages-times-out-with-the-same-cursor
  (let ((store (fresh-store)))
    (c:post-message store :everyone :notice "a")
    (multiple-value-bind (messages cursor) (c:wait-messages store :after 1 :timeout 0)
      (ok (null messages))
      (ok (= 1 cursor)))
    (multiple-value-bind (messages cursor)
        (c:wait-messages store :after 0 :topics '((:repo "r")) :timeout 0)
      (ok (null messages) "no message on that topic")
      (ok (= 0 cursor)))))

(deftest wait-messages-wakes-when-another-thread-posts
  ;; The waiter is bounded by a 20 s timeout; the poster runs at once, so a
  ;; pass takes no time and a hang fails instead of blocking the suite.
  (let* ((store (fresh-store))
         (poster (cc:make-thread
                  (lambda ()
                    (c:post-message store '(:repo "other") :notice "skip")
                    (c:post-message store '(:lane "l") :question "for l"))
                  :name "collab poster")))
    (multiple-value-bind (messages cursor)
        (c:wait-messages store :after 0 :topics '((:lane "l")) :timeout 20)
      (cc:join-thread poster)
      (ok (equal '("for l") (texts messages)))
      (ok (= 2 cursor)))))
