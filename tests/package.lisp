(defpackage #:collab-protocol/tests
  (:use #:cl #:rove)
  (:import-from #:collab-protocol
                #:announce #:commit-records #:delete-message #:delete-reservation #:delete-task
                #:heartbeat #:list-announcements #:list-reservations #:list-tasks #:load-records
                #:mark-published #:mark-repo-created #:memory-store #:post-message #:post-task
                #:read-inbox #:read-messages #:register-host #:release-lane #:release-task
                #:release-version #:report-result #:reserve-version #:store-not-empty
                #:store-records #:take-task #:task-not-held #:unknown-record #:version-held
                #:waiting-messages
                #:award-task
                #:bids-open
                #:call-for-bids
                #:explain-task
                #:find-task
                #:make-memory-store
                #:place-bid
                #:task-call
                #:task-id
                #:task-state
                #:withdraw-bid)
  (:local-nicknames (#:c #:collab-protocol)
                    (#:conformance #:collab-protocol/conformance))
  (:export #:run-suites))
