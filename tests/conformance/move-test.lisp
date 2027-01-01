(in-package #:collab-protocol/conformance)

;;; Every record of a store as plain data, and a second store made of it.

(defun used-store ()
  "→ a store with every kind of record, some of them deleted, and its clock."
  (multiple-value-bind (store forward) (fresh-store)
    (flet ((post (topic kind text &rest options)
             (apply #'c:post-message store topic kind text :author "boss" :host "h9" options)))
      (c:register-host store "h1" :os "macos" :arch "arm64" :offers '(:os "macos" :cores 10))
      (c:register-host store "h2")
      (c:announce store "gone" "h1" :ttl 1)
      (c:reserve-version store "r1" "9.0.0" "gone" :ttl 1)
      (funcall forward 5)
      (c:announce store "l1" "h1" :repo "r1" :path "/w/r1" :branch "b" :pids '(7 8) :ttl 500)
      (c:announce store "l1" "h1" :item "o/r1#3" :state :paused)
      (c:announce store "l2" "h2" :repo "r2")
      (c:reserve-version store "r1" "0.2.0" "l1" :ttl 400)
      (c:mark-published store "r1" "0.1.0" :lane "l1" :host "h1")
      (c:mark-published store "r2" "1.0.0")
      (c:delete-message store 2)
      (post '(:lane "l1") :question "Which port?" :data '(:item "o/r1#3" :list (1 "two" nil t)))
      (post '(:lane "l1") :question "Which host?")
      (post :everyone :warning "down" :key "server" :ttl 90)
      (post :everyone :notice "up" :key "server")
      (c:read-inbox store "l1" "h1" :limit 2)
      (c:post-message store '(:lane "boss") :answer "7392" :author "l1" :host "h1" :reply-to 3)
      (funcall forward 1)
      (c:read-inbox store "l2" "h2")
      (c:post-task store "open" "l1" :host "h1" :item "o/r1#3" :needs '(:os "windows")
                                     :data '(:n 1))
      (c:post-task store "taken" "l1")
      (c:post-task store "done" "l1")
      (c:post-task store "deleted" "l1")
      (c:take-task store "l2" :host "h2" :id 2)
      (c:take-task store "l2" :host "h2" :id 3)
      (c:report-result store 3 "l2" :fail :log "/tmp/x" :ref "PR 3")
      (c:delete-task store 4)
      (post :everyone :notice "deleted")
      (c:delete-message store (c:board-cursor store)))
    (values store forward)))

(defun same-rows-p (a b)
  (and (= (length a) (length b))
       (null (set-exclusive-or a b :test #'equal))))

(defun moved (store)
  "→ a memory store with the records of STORE, on the clock of STORE."
  (c:load-records (c:make-memory-store :clock (lambda () (c:store-now store))
                                       :lease (c:store-lease store))
                  (c:store-records store)))

(defun row (store kind key)
  (third (find-if (lambda (row) (and (eq kind (first row)) (equal key (second row))))
                  (c:store-records store))))

(deftest an-empty-store-has-no-records
  (let ((rows (c:store-records (fresh-store))))
    ;; a backend may keep the counters from the start
    (ok (every (lambda (row) (and (eq :counter (first row)) (eql 0 (third row)))) rows))))

(deftest records-are-plain-data
  (let* ((store (used-store))
         (rows (c:store-records store)))
    (ok (every #'c:plain-data-p rows))
    (testing "one row of each kind, as the docstring gives it"
      (ok (equal 9 (row store :counter :message)))
      (ok (equal 4 (row store :counter :task)))
      (ok (equal '(:os "macos" :arch "arm64" :offers (:os "macos" :cores 10) :last-seen 1000)
                 (row store :host "h1")))
      (ok (equal '(:host "h1" :repo "r1" :path "/w/r1" :branch "b" :pids (7 8) :state :working
                   :expires-at 1505 :ttl 500)
                 (row store :lane '("l1" nil))))
      (ok (equal '(:lane "l1" :expires-at 1405) (row store :reservation '("r1" "0.2.0"))))
      (ok (equal 1 (row store :published '("r1" "0.1.0"))))
      (ok (equal 2 (row store :published '("r2" "1.0.0"))))
      (ok (equal '(:time 1005 :topic (:lane "l1") :kind :question :text "Which port?"
                   :author "boss" :host "h9" :data (:item "o/r1#3" :list (1 "two" nil t))
                   :answered-by 7)
                 (row store :message 3)))
      (ok (equal '(("l1" "h1" 1005)) (row store :readings 3)))
      (ok (equal '(:what "done" :asker "l1" :state :done :taker "l2" :taker-host "h2"
                   :outcome :fail :log "/tmp/x" :ref "PR 3" :posted-at 1006)
                 (row store :task 3))))
    (testing "reading them changes nothing"
      (ok (same-rows-p rows (c:store-records store))))))

(deftest moved-records-give-the-same-answers
  (multiple-value-bind (store forward) (used-store)
    (let ((copy (moved store)))
      (ok (same-rows-p (c:store-records store) (c:store-records copy)))
      (flet ((same (function)
               (equal (multiple-value-list (funcall function store))
                      (multiple-value-list (funcall function copy))))
             (inbox (store lane host)
               (let ((inbox (c:read-inbox store lane host)))
                 (list (texts (c:inbox-messages inbox)) (texts (c:inbox-open inbox))
                       (c:inbox-more inbox) (c:inbox-release-count inbox)))))
        (testing "what a lane has read is not news again"
          (ok (same (lambda (s) (inbox s "l1" "h1"))))
          (ok (same (lambda (s) (inbox s "l2" "h2"))))
          (ok (same (lambda (s) (inbox s "new" "h2"))))
          (ok (same (lambda (s) (mapcar #'c:reading-lane (c:message-readings s 3))))))
        (testing "numbers go on, the ones of deleted records too"
          (ok (same (lambda (s) (c:message-cursor (c:post-message s :everyone :notice "next")))))
          (ok (same (lambda (s) (c:task-id (c:post-task s "next" "l1"))))))
        (testing "versions"
          (ok (same (lambda (s) (c:version-published-p s "r2" "1.0.0"))))
          (ok (null (c:mark-published copy "r2" "1.0.0")))
          (ok (signals (c:reserve-version copy "r1" "0.2.0" "l2") 'c:version-held))
          (ok (signals (c:reserve-version copy "r1" "0.1.0" "l2") 'c:version-published)))
        (testing "the time to live of an announcement is kept"
          (c:heartbeat store "l1")
          (c:heartbeat copy "l1")
          (funcall forward 100)
          (ok (equal '("l1") (lanes (c:list-announcements copy))))
          (ok (same (lambda (s) (mapcar #'c:announcement-expires-at (c:list-announcements s))))))
        (testing "the queue"
          (ok (same (lambda (s) (c:task-id (c:take-task s "l3" :offers '(:os "windows"))))))
          (ok (same (lambda (s) (c:task-state (c:release-task s 2 "l2"))))))))))
