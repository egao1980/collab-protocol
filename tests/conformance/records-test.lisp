(in-package #:collab-protocol/conformance)

;;; A store owns its records: changing a list passed in or read back leaves
;;; the stored record as it was.

(deftest changing-a-read-list-leaves-the-store-alone
  (let ((store (fresh-store)))
    (c:register-host store "mac" :offers (list :os "darwin"))
    (setf (second (c:host-offers (c:find-host store "mac"))) "x")
    (ok (equal '(:os "darwin") (c:host-offers (c:find-host store "mac"))) "host-offers")
    (c:announce store "a" "mac" :pids (list 1 2))
    (setf (first (c:announcement-pids (c:find-announcement store "a"))) 99)
    (ok (equal '(1 2) (c:announcement-pids (c:find-announcement store "a"))) "announcement-pids")
    (c:post-message store (list :repo "r") :notice "m" :data (list :k "v"))
    (let ((m (first (c:read-messages store))))
      (setf (second (c:message-topic m)) "x"
            (second (c:message-data m)) "x"))
    (let ((m (first (c:read-messages store))))
      (ok (equal '(:repo "r") (c:message-topic m)) "message-topic")
      (ok (equal '(:k "v") (c:message-data m)) "message-data"))
    (c:post-task store "t" "asker" :needs (list :os "darwin") :data (list :k "v"))
    (let ((task (c:find-task store 1)))
      (setf (second (c:task-needs task)) "x"
            (second (c:task-data task)) "x"))
    (let ((task (c:find-task store 1)))
      (ok (equal '(:os "darwin") (c:task-needs task)) "task-needs")
      (ok (equal '(:k "v") (c:task-data task)) "task-data"))))

(deftest changing-a-passed-list-leaves-the-store-alone
  (let ((store (fresh-store))
        (offers (list :os "darwin"))
        (pids (list 1 2))
        (topic (list :repo "r"))
        (data (list :k "v"))
        (needs (list :os "darwin")))
    (c:register-host store "mac" :offers offers)
    (c:announce store "a" "mac" :pids pids)
    (c:post-message store topic :notice "m" :data data)
    (c:post-task store "t" "asker" :needs needs :data data)
    (setf (second offers) "x" (first pids) 99 (second topic) "x"
          (second data) "x" (second needs) "x")
    (ok (equal '(:os "darwin") (c:host-offers (c:find-host store "mac"))))
    (ok (equal '(1 2) (c:announcement-pids (c:find-announcement store "a"))))
    (let ((m (first (c:read-messages store))))
      (ok (equal '(:repo "r") (c:message-topic m)))
      (ok (equal '(:k "v") (c:message-data m))))
    (let ((task (c:find-task store 1)))
      (ok (equal '(:os "darwin") (c:task-needs task)))
      (ok (equal '(:k "v") (c:task-data task))))))
