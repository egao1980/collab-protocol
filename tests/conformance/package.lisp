(defpackage #:collab-protocol/conformance
  (:use #:cl #:rove)
  (:local-nicknames (#:c #:collab-protocol)
                    (#:cc #:concurrency-protocol))
  (:documentation "Store cases every collab-protocol backend runs against
its own store. Bind *STORE-FACTORY* or call RUN-CONFORMANCE.")
  (:export #:*store-factory*
           #:run-conformance
           #:conformance-system))
