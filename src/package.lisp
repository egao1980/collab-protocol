(defpackage #:collab-protocol
  (:use #:cl)
  (:documentation "Records for agents that share machines and repositories:
hosts, lane announcements, version reservations, a message board and a
work queue. Ops are generic functions on a store. Nothing here runs a task.")
  (:export
   ;; stores
   #:collab-store
   #:memory-store
   #:make-memory-store
   #:store-now
   #:store-lease
   ;; plain data, topics, kinds, needs
   #:plain-data-p
   #:topic
   #:topicp
   #:board-kind
   #:fits-p
   #:next-version
   #:version-string-p
   #:version-string
   #:version<
   #:same-path-p
   #:path-inside-p
   ;; hosts
   #:host
   #:host-id
   #:host-os
   #:host-arch
   #:host-offers
   #:host-last-seen
   #:register-host
   #:find-host
   #:list-hosts
   ;; presence
   #:announcement
   #:announcement-lane
   #:announcement-host
   #:announcement-repo
   #:announcement-path
   #:announcement-item
   #:announcement-branch
   #:announcement-pids
   #:announcement-state
   #:announcement-expires-at
   #:announce
   #:heartbeat
   #:release-lane
   #:find-announcement
   #:announcement<
   #:list-announcements
   #:who
   ;; version reservations
   #:reservation
   #:reservation-repo
   #:reservation-version
   #:reservation-lane
   #:reservation-expires-at
   #:reserve-version
   #:release-version
   #:list-reservations
   #:delete-reservation
   #:mark-published
   #:version-published-p
   #:mark-repo-created
   ;; board
   #:message
   #:message-cursor
   #:message-time
   #:message-topic
   #:message-kind
   #:message-text
   #:message-author
   #:message-host
   #:message-data
   #:post-message
   #:read-messages
   #:wait-messages
   #:board-cursor
   #:delete-message
   ;; work queue
   #:task
   #:task-id
   #:task-what
   #:task-asker
   #:task-asker-host
   #:task-item
   #:task-needs
   #:task-data
   #:task-state
   #:task-taker
   #:task-taker-host
   #:task-outcome
   #:task-log
   #:task-ref
   #:task-posted-at
   #:post-task
   #:take-task
   #:report-result
   #:release-task
   #:find-task
   #:list-tasks
   #:delete-task
   ;; conditions
   #:collab-error
   #:lane-not-found
   #:lane-not-found-lane
   #:version-unavailable
   #:version-unavailable-repo
   #:version-unavailable-version
   #:version-held
   #:version-held-holder
   #:version-published
   #:task-not-found
   #:task-not-found-id
   #:task-already-taken
   #:task-already-taken-id
   #:task-already-taken-taker
   #:task-not-held
   #:task-not-held-id
   #:task-not-held-lane
   #:task-not-held-taker
   #:checkout-shared
   #:checkout-shared-announcement
   #:checkout-shared-holders
   ;; restarts (besides CLHS use-value)
   #:take-next-version
   #:take-next-task))
