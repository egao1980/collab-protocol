(defsystem "collab-protocol"
  :version "0.7.0"
  :description "CLOS protocol for agents that share machines and repositories: presence, version reservations, a message board and a work queue"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "concurrency-protocol" "0.2.0")
               (:version "logic-protocol" "0.11.0")
               (:version "logic-backend-datalog" "0.8.2"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "data")
               (:file "records")
               (:file "rules")
               (:file "inbox")
               (:file "protocol")
               (:file "rows")
               (:file "bids")
               (:file "memory-store"))
  :in-order-to ((test-op (test-op "collab-protocol/tests"))))

;;; The store cases, kept apart so that every backend runs them against its
;;; own store: (collab-protocol/conformance:run-conformance factory)
(defsystem "collab-protocol/conformance"
  :depends-on ("collab-protocol" (:version "concurrency-protocol" "0.2.0") (:version "rove" "0.15.1"))
  :pathname "tests/conformance"
  :serial t
  :components ((:file "package")
               (:file "harness")
               (:file "data-test")
               (:file "hosts-test")
               (:file "presence-test")
               (:file "reservation-test")
               (:file "board-test")
               (:file "inbox-test")
               (:file "queue-test")
               (:file "bid-test")
               (:file "records-test")
               (:file "signal-test")
               (:file "delete-test")
               (:file "move-test")))

(defsystem "collab-protocol/tests"
  :depends-on ("collab-protocol" "collab-protocol/conformance" (:version "rove" "0.15.1"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "memory-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :collab-protocol/tests :run-suites c)
                      (error "Tests failed: ~A" (component-name c)))))
