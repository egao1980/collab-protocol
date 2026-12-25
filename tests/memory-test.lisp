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
