(in-package #:collab-protocol/conformance)

;;; Hosts: what a machine is and what it offers.

(deftest register-host-records-its-facts-and-time
  (let ((store (fresh-store)))
    (let ((h (c:register-host store "mac" :os "darwin" :arch "arm64"
                              :offers '(:os "darwin" :lisp "ccl"))))
      (ok (typep h 'c:host))
      (ok (equal "mac" (c:host-id h)))
      (ok (equal "darwin" (c:host-os h)))
      (ok (equal "arm64" (c:host-arch h)))
      (ok (equal '(:os "darwin" :lisp "ccl") (c:host-offers h)))
      (ok (= 1000 (c:host-last-seen h)))
      (ok (eql 1000 (c:store-now store))))))

(deftest register-host-again-replaces-and-touches
  (multiple-value-bind (store advance) (fresh-store)
    (c:register-host store "win" :os "windows" :offers '(:os "windows"))
    (funcall advance 30)
    (c:register-host store "win" :os "windows" :offers '(:os "windows" :lisp "sbcl"))
    (let ((h (c:find-host store "win")))
      (ok (equal '(:os "windows" :lisp "sbcl") (c:host-offers h)))
      (ok (= 1030 (c:host-last-seen h))))
    (ok (= 1 (length (c:list-hosts store))))))

(deftest list-hosts-sorted-by-id-and-unknown-is-nil
  (let ((store (fresh-store)))
    (c:register-host store "win")
    (c:register-host store "m2")
    (c:register-host store "mac")
    (ok (equal '("m2" "mac" "win") (mapcar #'c:host-id (c:list-hosts store))))
    (ok (null (c:find-host store "nope")))))

(deftest register-host-refuses-non-plain-offers
  (let ((store (fresh-store)))
    (ok (signals (setf *sink* (c:register-host store "mac" :offers (list :hook #'car)))
                 'type-error))
    (ok (null (c:find-host store "mac")))))
