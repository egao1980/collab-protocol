(in-package #:collab-protocol/conformance)

;;; Version reservations: the one place the protocol refuses.

(deftest reserve-a-free-version-is-granted
  (let* ((store (fresh-store :lease 60))
         (r (c:reserve-version store "json-protocol" "0.4.0" "a")))
    (ok (typep r 'c:reservation))
    (ok (equal "json-protocol" (c:reservation-repo r)))
    (ok (equal "0.4.0" (c:reservation-version r)))
    (ok (equal "a" (c:reservation-lane r)))
    (ok (= 1060 (c:reservation-expires-at r)))
    (ok (equal '("0.4.0") (mapcar #'c:reservation-version
                                  (c:list-reservations store :repo "json-protocol"))))))

(deftest reserve-again-by-the-holder-refreshes
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:reserve-version store "r" "1.0.0" "a")
    (funcall advance 30)
    (let ((r (c:reserve-version store "r" "1.0.0" "a" :ttl 100)))
      (ok (= 1130 (c:reservation-expires-at r))))
    (ok (= 1 (length (c:list-reservations store))))))

(deftest a-second-lane-is-refused-naming-the-holder
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "0.4.0" "a")
    (ok (signals (setf *sink* (c:reserve-version store "r" "0.4.0" "b")) 'c:version-held))
    (let ((e (handler-case (progn (c:reserve-version store "r" "0.4.0" "b") nil)
               (c:version-held (e) e))))
      (ok (typep e 'c:version-unavailable))
      (ok (typep e 'c:collab-error))
      (ok (equal "r" (c:version-unavailable-repo e)))
      (ok (equal "0.4.0" (c:version-unavailable-version e)))
      (ok (equal "a" (c:version-held-holder e))))
    (ok (equal '("a") (mapcar #'c:reservation-lane (c:list-reservations store :repo "r")))
        "the refusal changes nothing")))

(deftest take-next-version-restart-takes-the-next-free-one
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "0.4.0" "a")
    (c:reserve-version store "r" "0.5.0" "c")
    (let ((r (handler-bind ((c:version-held (lambda (e) (c:take-next-version e))))
               (c:reserve-version store "r" "0.4.0" "b"))))
      (ok (equal "0.6.0" (c:reservation-version r)) "skips 0.5.0, held by c")
      (ok (equal "b" (c:reservation-lane r))))
    (ok (equal '("0.4.0" "0.5.0" "0.6.0")
               (mapcar #'c:reservation-version (c:list-reservations store :repo "r"))))))

(deftest take-next-version-restart-is-offered-by-name
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "0.3.1" "a")
    (let ((r (handler-bind ((c:version-held
                              (lambda (e)
                                (invoke-restart (find-restart 'c:take-next-version e)))))
               (c:reserve-version store "r" "0.3.1" "b"))))
      (ok (equal "0.3.2" (c:reservation-version r))))))

(deftest use-value-restart-tries-another-version
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "0.4.0" "a")
    (let ((r (handler-bind ((c:version-held (lambda (e) (use-value "0.4.7" e))))
               (c:reserve-version store "r" "0.4.0" "b"))))
      (ok (equal "0.4.7" (c:reservation-version r)))
      (ok (equal "b" (c:reservation-lane r))))))

(deftest the-version-frees-on-release-or-expiry
  (multiple-value-bind (store advance) (fresh-store :lease 60)
    (c:reserve-version store "r" "0.4.0" "a")
    (ok (null (c:release-version store "r" "0.4.0" "b")) "not the holder: NIL")
    (ok (eq t (c:release-version store "r" "0.4.0" "a")))
    (ok (equal "b" (c:reservation-lane (c:reserve-version store "r" "0.4.0" "b" :ttl 10))))
    (funcall advance 10)
    (ok (null (c:list-reservations store)) "expired at its time")
    (ok (equal "c" (c:reservation-lane (c:reserve-version store "r" "0.4.0" "c"))))))

(deftest release-lane-drops-its-reservations
  (let ((store (fresh-store)))
    (c:announce store "a" "mac")
    (c:reserve-version store "r" "0.4.0" "a")
    (c:reserve-version store "q" "1.1.0" "a")
    (c:reserve-version store "q" "1.2.0" "b")
    (c:release-lane store "a")
    (ok (equal '("b") (mapcar #'c:reservation-lane (c:list-reservations store))))))

(deftest list-reservations-sorted-by-repo-then-version
  (let ((store (fresh-store)))
    (c:reserve-version store "zz" "0.1.0" "a")
    (c:reserve-version store "aa" "0.10.0" "b")
    (c:reserve-version store "aa" "0.9.0" "c")
    (ok (equal '(("aa" "0.9.0") ("aa" "0.10.0") ("zz" "0.1.0"))
               (mapcar (lambda (r) (list (c:reservation-repo r) (c:reservation-version r)))
                       (c:list-reservations store))))))

(deftest a-published-version-is-refused
  (let ((store (fresh-store)))
    (c:reserve-version store "r" "0.4.0" "a")
    (c:mark-published store "r" "0.4.0" :lane "a" :host "mac")
    (ok (c:version-published-p store "r" "0.4.0"))
    (ng (c:version-published-p store "r" "0.4.1"))
    (ok (null (c:list-reservations store :repo "r")) "publishing ends the reservation")
    (ok (signals (setf *sink* (c:reserve-version store "r" "0.4.0" "b")) 'c:version-published))
    (let ((e (handler-case (progn (c:reserve-version store "r" "0.4.0" "b") nil)
               (c:version-published (e) e))))
      (ok (typep e 'c:version-unavailable))
      (ok (equal "0.4.0" (c:version-unavailable-version e))))
    (let ((r (handler-bind ((c:version-unavailable (lambda (e) (c:take-next-version e))))
               (c:reserve-version store "r" "0.4.0" "b"))))
      (ok (equal "0.5.0" (c:reservation-version r))))))

(deftest next-free-skips-published-versions
  (let ((store (fresh-store)))
    (c:mark-published store "r" "0.3.1")
    (c:mark-published store "r" "0.3.2")
    (let ((r (handler-bind ((c:version-unavailable (lambda (e) (c:take-next-version e))))
               (c:reserve-version store "r" "0.3.1" "a"))))
      (ok (equal "0.3.3" (c:reservation-version r))))))

(deftest reserve-refuses-a-malformed-version
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:reserve-version store "r" "v1" "a")) 'type-error))
    (ok (null (c:list-reservations store)))))
