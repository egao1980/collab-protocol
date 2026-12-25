(defpackage #:collab-protocol/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:c #:collab-protocol)
                    (#:conformance #:collab-protocol/conformance))
  (:export #:run-suites))
