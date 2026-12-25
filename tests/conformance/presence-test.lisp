(in-package #:collab-protocol/conformance)

;;; Presence: announce, heartbeat, release, expiry by the store clock,
;;; list and who.

(deftest announce-returns-the-lane-record
  (let* ((store (fresh-store :lease 60))
         (a (c:announce store "fix-42" "mac"
                        :repo "json-protocol" :path "/w/lane-json-fix-42"
                        :item "https://example.org/q/42" :branch "agent/fix-42-ab12"
                        :pids '(4242))))
    (ok (typep a 'c:announcement))
    (ok (equal "fix-42" (c:announcement-lane a)))
    (ok (equal "mac" (c:announcement-host a)))
    (ok (equal "json-protocol" (c:announcement-repo a)))
    (ok (equal "/w/lane-json-fix-42" (c:announcement-path a)))
    (ok (equal "https://example.org/q/42" (c:announcement-item a)))
    (ok (equal "agent/fix-42-ab12" (c:announcement-branch a)))
    (ok (equal '(4242) (c:announcement-pids a)))
    (ok (eq :working (c:announcement-state a)))
    (ok (= 1060 (c:announcement-expires-at a)))
    (ok (equal '("fix-42") (lanes (c:list-announcements store))))
    (ok (equal "fix-42" (c:announcement-lane (c:find-announcement store "fix-42" :item "https://example.org/q/42"))))))

(deftest announce-ttl-overrides-the-lease
  (let* ((store (fresh-store :lease 60))
         (a (c:announce store "l" "mac" :ttl 5)))
    (ok (= 1005 (c:announcement-expires-at a)))))

(deftest announce-again-replaces-the-record
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :repo "a" :path "/w/a")
    (c:announce store "l" "mac" :repo "b" :path "/w/b")
    (ok (= 1 (length (c:list-announcements store))))
    (ok (equal "b" (c:announcement-repo (c:find-announcement store "l"))))))

(deftest announce-refuses-a-bad-state
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:announce store "l" "mac" :state :asleep)) 'type-error))
    (ok (null (c:find-announcement store "l")))))

(deftest a-lane-expires-at-its-expiry-time
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "l" "mac")
    (funcall advance 59)
    (ok (equal '("l") (lanes (c:list-announcements store))) "live one second before")
    (funcall advance 1)
    (ok (null (c:list-announcements store)) "gone at the expiry time")
    (ok (null (c:find-announcement store "l")))))

(deftest heartbeat-moves-the-expiry-and-updates-state
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "l" "mac" :pids '(1))
    (funcall advance 50)
    (let ((a (first (c:heartbeat store "l" :state :idle :pids '(1 2)))))
      (ok (= 1110 (c:announcement-expires-at a)))
      (ok (eq :idle (c:announcement-state a)))
      (ok (equal '(1 2) (c:announcement-pids a))))
    (funcall advance 50)
    (ok (equal '("l") (lanes (c:list-announcements store))) "still live after 100 s")))

(deftest heartbeat-keeps-the-announced-ttl
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "l" "mac" :ttl 10)
    (funcall advance 5)
    (ok (= 1015 (c:announcement-expires-at (first (c:heartbeat store "l")))))))

(deftest heartbeat-without-state-keeps-it
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :state :paused :pids '(7))
    (let ((a (first (c:heartbeat store "l"))))
      (ok (eq :paused (c:announcement-state a)))
      (ok (equal '(7) (c:announcement-pids a))))))

(deftest heartbeat-of-an-unknown-or-expired-lane-signals
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (ok (signals (setf *sink* (c:heartbeat store "ghost")) 'c:lane-not-found))
    (c:announce store "l" "mac")
    (funcall advance 60)
    (ok (signals (setf *sink* (c:heartbeat store "l")) 'c:lane-not-found))
    (let ((c (handler-case (progn (c:heartbeat store "l") nil)
               (c:lane-not-found (e) e))))
      (ok (typep c 'c:collab-error))
      (ok (equal "l" (c:lane-not-found-lane c))))))

(deftest release-lane-removes-it-at-once
  (let ((store (fresh-store)))
    (c:announce store "a" "mac")
    (c:announce store "b" "mac")
    (ok (eq t (c:release-lane store "a")))
    (ok (equal '("b") (lanes (c:list-announcements store))))
    (ok (null (c:release-lane store "a")) "second release → NIL")
    (ok (null (c:release-lane store "never")))))

;;; A lane has one record per item: a lane holding two queue items keeps
;;; both, and releasing one leaves the other (collab-protocol#11).

(defun items (records)
  (mapcar #'c:announcement-item records))

(deftest a-lane-has-one-record-per-item
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i2" :repo "b" :path "/w/b")
    (c:announce store "l" "mac" :item "i1" :repo "a" :path "/w/a")
    (c:announce store "l" "mac" :repo "none")
    (ok (equal '(nil "i1" "i2") (items (c:list-announcements store)))
        "sorted by lane, then item, NIL first")
    (ok (equal "a" (c:announcement-repo (c:find-announcement store "l" :item "i1"))))
    (ok (equal "b" (c:announcement-repo (c:find-announcement store "l" :item "i2"))))
    (ok (equal "none" (c:announcement-repo (c:find-announcement store "l"))) "no item: the NIL record")
    (ok (null (c:find-announcement store "l" :item "i3")))
    (c:announce store "l" "mac" :item "i1" :repo "a2")
    (ok (= 3 (length (c:list-announcements store))) "same lane and item replaces that record only")
    (ok (equal "a2" (c:announcement-repo (c:find-announcement store "l" :item "i1"))))))

(deftest list-announcements-by-lane
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i1")
    (c:announce store "l" "mac" :item "i2")
    (c:announce store "other" "mac" :item "i1")
    (ok (equal '("i1" "i2") (items (c:list-announcements store :lane "l"))))
    (ok (equal '("l" "l" "other") (lanes (c:list-announcements store))))
    (ok (null (c:list-announcements store :lane "ghost")))))

(deftest release-lane-with-an-item-keeps-the-other-items
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i1")
    (c:announce store "l" "mac" :item "i2")
    (c:reserve-version store "r" "1.0.0" "l")
    (ok (eq t (c:release-lane store "l" :item "i1")))
    (ok (equal '("i2") (items (c:list-announcements store :lane "l"))))
    (ok (= 1 (length (c:list-reservations store))) "reservations stay while a record is left")
    (ok (null (c:release-lane store "l" :item "i1")) "second release → NIL")
    (ok (null (c:release-lane store "l" :item nil)) "the NIL record is an item of its own")
    (ok (eq t (c:release-lane store "l" :item "i2")))
    (ok (null (c:list-announcements store)))
    (ok (null (c:list-reservations store)) "the last record takes the reservations")))

(deftest release-lane-without-an-item-drops-every-record
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i1")
    (c:announce store "l" "mac" :item "i2")
    (c:announce store "keep" "mac" :item "i1")
    (c:reserve-version store "r" "1.0.0" "l")
    (ok (eq t (c:release-lane store "l")))
    (ok (equal '("keep") (lanes (c:list-announcements store))))
    (ok (null (c:list-reservations store)))))

(deftest heartbeat-by-item-or-every-item
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "l" "mac" :item "i1")
    (c:announce store "l" "mac" :item "i2" :ttl 10)
    (funcall advance 5)
    (let ((one (c:heartbeat store "l" :item "i1" :state :idle)))
      (ok (equal '("i1") (items one)))
      (ok (= 1065 (c:announcement-expires-at (first one))))
      (ok (eq :working (c:announcement-state (c:find-announcement store "l" :item "i2")))
          "the other item is untouched"))
    (let ((all (c:heartbeat store "l" :pids '(9))))
      (ok (equal '("i1" "i2") (items all)))
      (ok (equal '(1065 1015) (mapcar #'c:announcement-expires-at all)) "each keeps its own ttl")
      (ok (equal '((9) (9)) (mapcar #'c:announcement-pids all))))
    (ok (signals (setf *sink* (c:heartbeat store "l" :item "i3")) 'c:lane-not-found))
    (ok (signals (setf *sink* (c:heartbeat store "l" :item nil)) 'c:lane-not-found))))

(deftest the-same-lane-on-two-items-does-not-share-a-checkout
  (let ((store (fresh-store)))
    (c:announce store "l" "mac" :item "i1" :path "/w/r")
    (capture-warnings (warnings c:checkout-shared)
        (c:announce store "l" "mac" :item "i2" :path "/w/r")
      (ok (null warnings)))))

(deftest a-holder-with-two-items-is-named-once
  (let ((store (fresh-store)))
    (c:announce store "first" "mac" :item "i1" :path "/w/r")
    (c:announce store "first" "mac" :item "i2" :path "/w/r")
    (capture-warnings (warnings c:checkout-shared)
        (c:announce store "second" "mac" :path "/w/r")
      (ok (= 1 (length warnings)))
      (ok (equal '("first") (c:checkout-shared-holders (first warnings)))))))

(deftest list-announcements-by-host-and-repo-sorted-by-lane
  (let ((store (fresh-store)))
    (c:announce store "zeta" "mac" :repo "r1")
    (c:announce store "alpha" "win" :repo "r1")
    (c:announce store "mid" "mac" :repo "r2")
    (ok (equal '("alpha" "mid" "zeta") (lanes (c:list-announcements store))))
    (ok (equal '("mid" "zeta") (lanes (c:list-announcements store :host "mac"))))
    (ok (equal '("alpha" "zeta") (lanes (c:list-announcements store :repo "r1"))))
    (ok (equal '("zeta") (lanes (c:list-announcements store :host "mac" :repo "r1"))))))

(deftest same-checkout-on-the-same-host-warns-naming-the-holder
  (let ((store (fresh-store)))
    (c:announce store "first" "mac" :repo "r" :path "/w/r")
    (capture-warnings (warnings c:checkout-shared a)
        (c:announce store "second" "mac" :repo "r" :path "/w/r/")
      (ok (= 1 (length warnings)))
      (ok (equal '("first") (c:checkout-shared-holders (first warnings))))
      (ok (equal "second" (c:announcement-lane (c:checkout-shared-announcement (first warnings)))))
      (ok (equal "second" (c:announcement-lane a)) "announce still returns the record")
      (ok (equal '("first" "second") (lanes (c:list-announcements store)))
          "advisory: both lanes are recorded"))))

(deftest same-repo-elsewhere-or-other-host-does-not-warn
  (let ((store (fresh-store)))
    (c:announce store "first" "mac" :repo "r" :path "/w/r")
    (capture-warnings (warnings c:checkout-shared)
        (progn
          (c:announce store "other-path" "mac" :repo "r" :path "/w/lane-r-x")
          (c:announce store "other-host" "win" :repo "r" :path "/w/r")
          (c:announce store "first" "mac" :repo "r" :path "/w/r"))
      (ok (null warnings) "neighbours and re-announce do not warn"))
    (ok (= 3 (length (c:list-announcements store :repo "r"))))))

(deftest an-expired-holder-does-not-warn
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "old" "mac" :path "/w/r")
    (funcall advance 60)
    (capture-warnings (warnings c:checkout-shared)
        (c:announce store "new" "mac" :path "/w/r")
      (ok (null warnings)))))

(deftest who-finds-the-lane-by-pid-path-or-repo
  (let ((store (fresh-store)))
    (c:announce store "a" "mac" :repo "r1" :path "/w/r1" :pids '(100 101))
    (c:announce store "b" "mac" :repo "r2" :path "/w/r2" :pids '(200))
    (c:announce store "c" "win" :repo "r1" :path "C:/w/r1" :pids '(100))
    (ok (equal '("a") (lanes (c:who store :host "mac" :pid 101))))
    (ok (equal '("a" "c") (lanes (c:who store :pid 100))) "no host: every host")
    (ok (equal '("a") (lanes (c:who store :host "mac" :path "/w/r1/src/x.lisp"))))
    (ok (equal '("a") (lanes (c:who store :host "mac" :path "/w/r1"))))
    (ok (equal '("a") (lanes (c:who store :host "mac" :path "/w/r1/"))))
    (ok (null (c:who store :host "mac" :path "/w/r10")) "a prefix is not a parent")
    (ok (equal '("a" "c") (lanes (c:who store :repo "r1"))))
    (ok (equal '("c") (lanes (c:who store :repo "r1" :host "win"))))
    (ok (null (c:who store :host "mac" :pid 999)))
    (ok (null (c:who store :host "mac" :pid 200 :repo "r1")) "criteria combine")))

(deftest who-skips-expired-lanes
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:announce store "a" "mac" :pids '(1) :ttl 10)
    (c:announce store "b" "mac" :pids '(1))
    (funcall advance 10)
    (ok (equal '("b") (lanes (c:who store :host "mac" :pid 1))))))
