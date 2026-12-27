(in-package #:collab-protocol)

;;; The in-memory store: plain tables behind one lock. Each method checks
;;; its arguments, reads the clock, does its table work in one lock hold
;;; (the locked part returns a result or a condition object, never
;;; signals), then signals outside the lock.

(defclass memory-store (collab-store)
  ((lock :initform (concurrency-protocol:make-lock :name "collab store")
         :reader %lock)
   (wakeup :initform (concurrency-protocol:make-condition-variable :name "collab board")
           :reader %wakeup)
   (hosts :initform (make-hash-table :test #'equal) :reader %hosts)
   (lanes :initform (make-hash-table :test #'equal) :reader %lanes)
   (reservations :initform (make-hash-table :test #'equal) :reader %reservations)
   (published :initform (make-hash-table :test #'equal) :reader %published)
   (messages :initform (make-array 16 :adjustable t :fill-pointer 0) :reader %messages)
   (readers :initform (make-hash-table :test #'equal) :reader %readers
            :documentation "(LANE . HOST) → (TIME SEEN RELEASES): the last reading, the cursor
up to which nothing is unread, and the cursor of the last release counted.")
   (readings :initform (make-hash-table) :reader %readings
             :documentation "Cursor → its READINGs, newest first.")
   (tasks :initform (make-hash-table) :reader %tasks)
   (task-counter :initform 0 :accessor %task-counter)
   (open-ids :initform '() :accessor %open-ids
             :documentation "Ids of the open tasks, ascending."))
  (:documentation "Thread-safe in-memory COLLAB-STORE. Make it with
MAKE-MEMORY-STORE."))

(defun make-memory-store (&key clock lease)
  "→ a fresh, empty MEMORY-STORE. CLOCK: a function of no arguments →
seconds (default GET-UNIVERSAL-TIME). LEASE: the default time to live in
seconds (default 300)."
  (check-type clock (or null function symbol))
  (check-type lease (or null (real 0)))
  (make-instance 'memory-store
                 :clock (or clock #'get-universal-time)
                 :lease (or lease 300)))

(defmacro %locked ((store) &body body)
  `(concurrency-protocol:with-lock ((%lock ,store))
     ,@body))

(deftype %name () 'string)
(deftype %optional-name () '(or null string))
(deftype %ttl () '(or null (real 0)))

(defun %name-list-p (x)
  (and (listp x) (every #'stringp x)))
(deftype %name-list () '(satisfies %name-list-p))

(defun %by-lane (records)
  (sort records #'announcement<))

;;; Hosts

(defmethod register-host ((store memory-store) id &key os arch offers)
  (check-type id %name)
  (check-type os %optional-name)
  (check-type arch %optional-name)
  (check-type offers %plain-list)
  (let ((host (make-instance 'host :id id :os os :arch arch
                                   :offers (copy-tree offers)
                                   :last-seen (store-now store))))
    (%locked (store)
      (setf (gethash id (%hosts store)) host))
    host))

(defmethod find-host ((store memory-store) id)
  (check-type id %name)
  (%locked (store)
    (values (gethash id (%hosts store)))))

(defmethod list-hosts ((store memory-store))
  (sort (%locked (store)
          (loop for host being the hash-values of (%hosts store) collect host))
        #'string< :key #'host-id))

;;; Presence

(defun %live-lane (store lane item now)
  "Under the lock: → LANE's live announcement for ITEM, dropping an expired one."
  (let* ((key (cons lane item))
         (record (gethash key (%lanes store))))
    (cond ((null record) nil)
          ((%live-p (announcement-expires-at record) now) record)
          (t (remhash key (%lanes store)) nil))))

(defun %live-lanes (store now)
  "Under the lock: → every live announcement, dropping expired ones."
  (let ((live '())
        (dead '()))
    (maphash (lambda (key record)
               (if (%live-p (announcement-expires-at record) now)
                   (push record live)
                   (push key dead)))
             (%lanes store))
    (dolist (key dead)
      (remhash key (%lanes store)))
    live))

(defun %live-lane-records (store lane now)
  "Under the lock: → LANE's live announcements, every item."
  (remove lane (%live-lanes store now) :key #'announcement-lane :test-not #'equal))

(defmethod announce ((store memory-store) lane host
                     &key repo path item branch pids (state :working) ttl)
  (check-type lane %name)
  (check-type host %name)
  (check-type repo %optional-name)
  (check-type path %optional-name)
  (check-type item %optional-name)
  (check-type branch %optional-name)
  (check-type pids %plain-list)
  (check-type state (member :working :idle :paused))
  (check-type ttl %ttl)
  (let* ((now (store-now store))
         (ttl (or ttl (store-lease store)))
         (record (make-instance 'announcement
                                :lane lane :host host :repo repo :path path
                                :item item :branch branch :pids (copy-list pids)
                                :state state :expires-at (+ now ttl) :ttl ttl))
         (holders
           (%locked (store)
             (setf (gethash (cons lane item) (%lanes store)) record)
             (when path
               (loop for other in (%live-lanes store now)
                     when (and (not (equal (announcement-lane other) lane))
                               (equal (announcement-host other) host)
                               (announcement-path other)
                               (same-path-p path (announcement-path other)))
                       collect (announcement-lane other))))))
    (when holders
      (warn 'checkout-shared :announcement record
                             :holders (sort (remove-duplicates holders :test #'equal) #'string<)))
    record))

(defmethod heartbeat ((store memory-store) lane
                      &key (item nil item-p) (state nil state-p) (pids nil pids-p))
  (check-type lane %name)
  (check-type item %optional-name)
  (when state-p (check-type state (member :working :idle :paused)))
  (when pids-p (check-type pids %plain-list))
  (let* ((now (store-now store))
         (records
           (%locked (store)
             (loop for old in (if item-p
                                  (let ((one (%live-lane store lane item now)))
                                    (and one (list one)))
                                  (%live-lane-records store lane now))
                   collect (setf (gethash (cons lane (announcement-item old)) (%lanes store))
                                 (apply #'%copy-announcement old
                                        :expires-at (+ now (%announcement-ttl old))
                                        (append (when state-p (list :state state))
                                                (when pids-p (list :pids (copy-list pids))))))))))
    (or (%by-lane records)
        (error 'lane-not-found :lane lane))))

(defmethod release-lane ((store memory-store) lane &key (item nil item-p))
  (check-type lane %name)
  (check-type item %optional-name)
  (let ((now (store-now store)))
    (%locked (store)
      (let ((live (if item-p
                      (let ((one (%live-lane store lane item now)))
                        (and one (list one)))
                      (%live-lane-records store lane now)))
            (reservations (%reservations store)))
        (if item-p
            (remhash (cons lane item) (%lanes store))
            (loop for key in (loop for key being the hash-keys of (%lanes store)
                                   when (equal (car key) lane) collect key)
                  do (remhash key (%lanes store))))
        ;; the reservations go with the lane's last record
        (unless (%live-lane-records store lane now)
          (loop for key in (loop for key being the hash-keys of reservations
                                   using (hash-value r)
                                 when (equal (reservation-lane r) lane)
                                   collect key)
                do (remhash key reservations)))
        (and live t)))))

(defmethod find-announcement ((store memory-store) lane &key item)
  (check-type lane %name)
  (check-type item %optional-name)
  (let ((now (store-now store)))
    (%locked (store)
      (%live-lane store lane item now))))

(defmethod list-announcements ((store memory-store) &key host repo lane)
  (check-type host %optional-name)
  (check-type repo %optional-name)
  (check-type lane %optional-name)
  (let ((now (store-now store)))
    (%by-lane
     (remove-if-not (lambda (a)
                      (and (or (null host) (equal host (announcement-host a)))
                           (or (null repo) (equal repo (announcement-repo a)))
                           (or (null lane) (equal lane (announcement-lane a)))))
                    (%locked (store) (%live-lanes store now))))))

(defmethod who ((store memory-store) &key host pid path repo)
  (check-type host %optional-name)
  (check-type pid (or null integer))
  (check-type path %optional-name)
  (check-type repo %optional-name)
  (let ((now (store-now store)))
    (%by-lane
     (remove-if-not (lambda (a)
                      (and (or (null host) (equal host (announcement-host a)))
                           (or (null pid) (member pid (announcement-pids a)))
                           (or (null path)
                               (and (announcement-path a)
                                    (path-inside-p path (announcement-path a))))
                           (or (null repo) (equal repo (announcement-repo a)))))
                    (%locked (store) (%live-lanes store now))))))

;;; Version reservations

(defun %blocker (store repo version lane now)
  "Under the lock: → :PUBLISHED, the name of another live holder, or NIL
when LANE may reserve VERSION of REPO. Drops an expired reservation."
  (let ((key (cons repo version)))
    (if (gethash key (%published store))
        :published
        (let ((r (gethash key (%reservations store))))
          (cond ((null r) nil)
                ((not (%live-p (reservation-expires-at r) now))
                 (remhash key (%reservations store))
                 nil)
                ((equal (reservation-lane r) lane) nil)
                (t (reservation-lane r)))))))

(defun %reserve-locked (store repo version lane ttl now scan)
  "Under the lock: reserve VERSION, or with SCAN the first free version
after it. → the reservation, or NIL and the refusal condition."
  (let ((v version))
    (when scan
      (loop do (setf v (next-version v))
            while (%blocker store repo v lane now)))
    (let ((blocker (%blocker store repo v lane now)))
      (cond ((eq blocker :published)
             (values nil (make-condition 'version-published :repo repo :version v)))
            (blocker
             (values nil (make-condition 'version-held :repo repo :version v
                                                       :holder blocker)))
            (t
             (setf (gethash (cons repo v) (%reservations store))
                   (make-instance 'reservation :repo repo :version v :lane lane
                                               :expires-at (+ now ttl))))))))

(defun %read-version ()
  (format *query-io* "Version: ")
  (force-output *query-io*)
  (list (read-line *query-io*)))

(defmethod reserve-version ((store memory-store) repo version lane &key ttl)
  (check-type repo %name)
  (check-type version version-string)
  (check-type lane %name)
  (check-type ttl %ttl)
  (let ((now (store-now store))
        (lease (or ttl (store-lease store))))
    (multiple-value-bind (reservation refusal)
        (%locked (store)
          (%reserve-locked store repo version lane lease now nil))
      (or reservation
          (restart-case (error refusal)
            (take-next-version ()
              :report "Reserve the first free version after the refused one."
              (let ((now (store-now store)))
                (values (%locked (store)
                          (%reserve-locked store repo version lane lease now t)))))
            (use-value (other)
              :report "Reserve another version instead."
              :interactive %read-version
              (reserve-version store repo other lane :ttl ttl)))))))

(defmethod release-version ((store memory-store) repo version lane)
  (check-type repo %name)
  (check-type version version-string)
  (check-type lane %name)
  (let ((now (store-now store))
        (key (cons repo version)))
    (%locked (store)
      (let ((r (gethash key (%reservations store))))
        (cond ((null r) nil)
              ((not (%live-p (reservation-expires-at r) now))
               (remhash key (%reservations store))
               nil)
              ((equal (reservation-lane r) lane)
               (remhash key (%reservations store))
               t)
              (t nil))))))

(defun %reservation< (a b)
  (let ((ra (reservation-repo a))
        (rb (reservation-repo b)))
    (cond ((string< ra rb) t)
          ((string< rb ra) nil)
          (t (version< (reservation-version a) (reservation-version b))))))

(defmethod list-reservations ((store memory-store) &key repo)
  (check-type repo %optional-name)
  (let ((now (store-now store)))
    (sort (%locked (store)
            (let ((live '())
                  (dead '()))
              (maphash (lambda (key r)
                         (cond ((not (%live-p (reservation-expires-at r) now))
                                (push key dead))
                               ((or (null repo) (equal repo (reservation-repo r)))
                                (push r live))))
                       (%reservations store))
              (dolist (key dead)
                (remhash key (%reservations store)))
              live))
          #'%reservation<)))

(defmethod delete-reservation ((store memory-store) repo version)
  (check-type repo %name)
  (check-type version version-string)
  (let ((now (store-now store))
        (key (cons repo version)))
    (%locked (store)
      (let ((r (gethash key (%reservations store))))
        (when r
          (remhash key (%reservations store))
          (and (%live-p (reservation-expires-at r) now) t))))))

;;; Board

(defun %post-locked (store now topic kind text author host data &key reply-to key ttl)
  "Under the lock: append a message, wake every waiter. → the message."
  (let* ((messages (%messages store))
         (cursor (1+ (fill-pointer messages)))
         (message (make-instance 'message
                                 :cursor cursor
                                 :time now :topic (copy-tree topic) :kind kind
                                 :text text :author author :host host
                                 :data (copy-tree data) :reply-to reply-to :key key
                                 :expires-at (and ttl (+ now ttl)))))
    (when key
      (loop for index from 0 below (fill-pointer messages)
            for old = (aref messages index)
            when (and old (equal key (message-key old)) (null (message-replaced-by old))
                      (equal topic (message-topic old)))
              do (setf (aref messages index) (%copy-message old :replaced-by cursor))))
    (when (eq kind :answer)
      (let ((question (%message-at store reply-to)))
        (when (and (eq :question (message-kind question)) (null (message-answered-by question)))
          (setf (aref messages (1- reply-to)) (%copy-message question :answered-by cursor)))))
    (vector-push-extend message messages)
    (concurrency-protocol:condition-broadcast (%wakeup store))
    message))

(defun %message-at (store cursor)
  "Under the lock: → the message with CURSOR, or NIL (deleted, or never
posted). A deleted message leaves NIL in its cell: the cursor is the index
+ 1."
  (let ((messages (%messages store)))
    (and (<= cursor (fill-pointer messages))
         (aref messages (1- cursor)))))

(defmethod mark-published ((store memory-store) repo version &key lane host)
  (check-type repo %name)
  (check-type version version-string)
  (check-type lane %optional-name)
  (check-type host %optional-name)
  (let ((now (store-now store))
        (key (cons repo version)))
    (%locked (store)
      (remhash key (%reservations store))
      (let ((first (gethash key (%published store))))
        (if first
            (and (eq first (%message-at store (message-cursor first))) first)
            (setf (gethash key (%published store))
                  (%post-locked store now (list :repo repo) :notice
                                (format nil "~A ~A is published." repo version)
                                lane host
                                (list :event :published :repo repo :version version))))))))

(defmethod version-published-p ((store memory-store) repo version)
  (check-type repo %name)
  (check-type version version-string)
  (%locked (store)
    (and (gethash (cons repo version) (%published store)) t)))

(defmethod mark-repo-created ((store memory-store) repo &key lane host)
  (check-type repo %name)
  (check-type lane %optional-name)
  (check-type host %optional-name)
  (let ((now (store-now store)))
    (%locked (store)
      (%post-locked store now :everyone :notice
                    (format nil "New repository ~A." repo)
                    lane host
                    (list :event :repo-created :repo repo)))))

(defmethod post-message ((store memory-store) topic kind text
                         &key author host data reply-to key ttl)
  (check-type topic topic)
  (check-type kind board-kind)
  (check-type text string)
  (check-type author %optional-name)
  (check-type host %optional-name)
  (check-type data %plain-data)
  (check-type key %optional-name)
  (check-type ttl %ttl)
  (if (eq kind :answer)
      (check-type reply-to (integer 1))
      (check-type reply-to (or null (integer 1))))
  (let ((now (store-now store)))
    (or (%locked (store)
          (when (or (null reply-to) (%message-at store reply-to))
            (%post-locked store now topic kind text author host data
                          :reply-to reply-to :key key :ttl ttl)))
        (error 'message-not-found :cursor reply-to))))

(defun %read-locked (store after topics limit)
  "Under the lock: → the matching messages after AFTER and the cursor of
the last one, or AFTER. Deleted cells are skipped and not counted."
  (let ((messages (%messages store))
        (found '())
        (count 0))
    (loop for index from after below (fill-pointer messages)
          for message = (aref messages index)
          while (or (null limit) (< count limit))
          when (and message
                    (or (null topics)
                        (member (message-topic message) topics :test #'equal)))
            do (push message found)
               (incf count))
    (let ((last (first found)))
      (values (reverse found)
              (if last (message-cursor last) after)))))

(defun %check-read-args (after topics limit)
  (check-type after (integer 0))
  (check-type topics %topic-list)
  (check-type limit (or null (integer 1)))
  (values after topics limit))

(defmethod read-messages ((store memory-store) &key (after 0) topics limit)
  (multiple-value-setq (after topics limit) (%check-read-args after topics limit))
  (%locked (store)
    (%read-locked store after topics limit)))

(defmethod wait-messages ((store memory-store) &key (after 0) topics limit (timeout 30))
  (multiple-value-setq (after topics limit) (%check-read-args after topics limit))
  (check-type timeout (real 0))
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second)))
        (lock (%lock store))
        (wakeup (%wakeup store)))
    (concurrency-protocol:with-lock (lock)
      (loop
        (multiple-value-bind (messages cursor) (%read-locked store after topics limit)
          (when messages
            (return (values messages cursor))))
        (let ((left (/ (- deadline (get-internal-real-time))
                       internal-time-units-per-second)))
          (when (<= left 0)
            (return (values nil after)))
          (concurrency-protocol:condition-wait wakeup lock :timeout left))))))

(defmethod board-cursor ((store memory-store))
  (%locked (store)
    (fill-pointer (%messages store))))

(defmethod delete-message ((store memory-store) cursor)
  (check-type cursor (integer 1))
  (%locked (store)
    (when (%message-at store cursor)
      (let ((messages (%messages store)))
        (setf (aref messages (1- cursor)) nil)
        (remhash cursor (%readings store))
        ;; what it answered is open again, what it replaced is news again
        (dotimes (index (fill-pointer messages))
          (let ((old (aref messages index)))
            (when old
              (when (eql cursor (message-answered-by old))
                (setf (aref messages index) (%copy-message old :answered-by nil)))
              (when (eql cursor (message-replaced-by old))
                (setf (aref messages index) (%copy-message old :replaced-by nil)))))))
      t)))

(defmethod find-message ((store memory-store) cursor)
  (check-type cursor (integer 1))
  (%locked (store)
    (%message-at store cursor)))

;;; Inbox

(defun %messages-where (store after test)
  "Under the lock: → the messages with a cursor above AFTER that TEST likes, in order."
  (loop with messages = (%messages store)
        for index from after below (fill-pointer messages)
        for message = (aref messages index)
        when (and message (funcall test message))
          collect message))

(defun %reader (store lane host now)
  "Under the lock: → the cursors SEEN and RELEASES of LANE on HOST."
  (destructuring-bind (&optional time seen releases)
      (gethash (cons lane host) (%readers store))
    (if time
        (values seen releases)
        (let* ((start (- now +first-reading+))
               (first (find-if (lambda (m) (and m (> (message-time m) start)))
                               (%messages store)))
               (cursor (if first
                           (1- (message-cursor first))
                           (fill-pointer (%messages store)))))
          (values cursor cursor)))))

(defun %read-by-p (store cursor lane host)
  "Under the lock: true when LANE on HOST has read the message with CURSOR."
  (some (lambda (r) (and (equal lane (reading-lane r)) (equal host (reading-host r))))
        (gethash cursor (%readings store))))

(defun %unread (store seen topics lane host)
  "Under the lock: → the messages on TOPICS after SEEN that LANE on HOST has not read."
  (%messages-where store seen
                   (lambda (m)
                     (and (member (message-topic m) topics :test #'equal)
                          (not (%read-by-p store (message-cursor m) lane host))))))

(defmethod read-inbox ((store memory-store) lane host &key repos (limit 8) peek)
  (check-type lane %name)
  (check-type host %name)
  (check-type repos %name-list)
  (check-type limit (integer 1))
  (let ((now (store-now store)))
    (%locked (store)
      (multiple-value-bind (seen counted) (%reader store lane host now)
        (let* ((repos (append repos (remove nil (mapcar #'announcement-repo
                                                        (%live-lane-records store lane now)))))
               (inbox (arrange-inbox
                       (%unread store seen (inbox-topics lane host repos) lane host)
                       (%messages-where store 0
                                        (lambda (m)
                                          (and (eq :question (message-kind m))
                                               (equal (list :lane lane) (message-topic m))
                                               (%read-by-p store (message-cursor m) lane host))))
                       (%messages-where store counted #'release-message-p)
                       :lane lane :host host :repos repos :now now :limit limit))
               (newest (fill-pointer (%messages store))))
          (unless peek
            (dolist (message (inbox-messages inbox))
              (push (make-instance 'reading :lane lane :host host :time now)
                    (gethash (message-cursor message) (%readings store))))
            (setf (gethash (cons lane host) (%readers store))
                  (list now (if (zerop (inbox-more inbox)) newest seen) newest)))
          inbox)))))

(defmethod message-readings ((store memory-store) cursor)
  (check-type cursor (integer 1))
  (multiple-value-bind (found readings)
      (%locked (store)
        (values (%message-at store cursor) (gethash cursor (%readings store))))
    (unless found
      (error 'message-not-found :cursor cursor))
    (reverse readings)))

(defmethod waiting-messages ((store memory-store) host)
  (check-type host %name)
  (let ((now (store-now store))
        (lanes '()))
    (%locked (store)
      (dolist (record (%live-lanes store now))
        (when (equal host (announcement-host record))
          (pushnew (announcement-lane record) lanes :test #'equal)))
      (maphash (lambda (reader state)
                 (when (and (equal host (cdr reader)) (> (first state) (- now +first-reading+)))
                   (pushnew (car reader) lanes :test #'equal)))
               (%readers store))
      (loop for lane in (sort lanes #'string<)
            for unread = (%unread store (%reader store lane host now) (list (list :lane lane))
                                  lane host)
            for inbox = (and unread
                             (arrange-inbox unread '() '() :lane lane :host host :now now
                                                           :limit (length unread)))
            when (and inbox (inbox-messages inbox))
              collect (cons lane (inbox-messages inbox))))))

;;; Work queue

(defun %reopen-locked (store id)
  "Under the lock: put ID among the open task ids, in order."
  (setf (%open-ids store) (merge 'list (list id) (%open-ids store) #'<)))

(defmethod post-task ((store memory-store) what asker &key host item needs data)
  (check-type what string)
  (check-type asker %name)
  (check-type host %optional-name)
  (check-type item %optional-name)
  (check-type needs %plain-list)
  (check-type data %plain-data)
  (let ((now (store-now store)))
    (%locked (store)
      (let ((id (incf (%task-counter store))))
        (%reopen-locked store id)
        (setf (gethash id (%tasks store))
              (make-instance 'task :id id :what what :asker asker :asker-host host
                                   :item item :needs (copy-tree needs)
                                   :data (copy-tree data) :state :open
                                   :posted-at now))))))

(defun %take-locked (store task lane host)
  "Under the lock: store TASK as taken by LANE on HOST. → the new task."
  (setf (%open-ids store) (delete (task-id task) (%open-ids store)))
  (setf (gethash (task-id task) (%tasks store))
        (%copy-task task :state :taken :taker lane :taker-host host)))

(defun %take-oldest-locked (store lane host offers)
  "Under the lock: take the oldest open task whose needs fit OFFERS. → the
task or NIL. Scans the open tasks only."
  (loop for id in (%open-ids store)
        for task = (gethash id (%tasks store))
        when (fits-p (task-needs task) offers)
          do (return (%take-locked store task lane host))))

(defmethod take-task ((store memory-store) lane &key host (offers nil offers-p) id)
  (check-type lane %name)
  (check-type host %optional-name)
  (when offers-p (check-type offers %plain-list))
  (check-type id (or null integer))
  (multiple-value-bind (task refusal offers)
      (%locked (store)
        (let ((offers (if offers-p
                          offers
                          (let ((known (gethash host (%hosts store))))
                            (and known (host-offers known))))))
          (if (null id)
              (values (%take-oldest-locked store lane host offers) nil offers)
              (let ((task (gethash id (%tasks store))))
                (cond ((null task)
                       (values nil (make-condition 'task-not-found :id id) offers))
                      ((not (eq :open (task-state task)))
                       (values nil (make-condition 'task-already-taken
                                                   :id id :taker (task-taker task))
                               offers))
                      (t (values (%take-locked store task lane host) nil offers)))))))
    (cond ((null refusal) task)
          ((typep refusal 'task-already-taken)
           (restart-case (error refusal)
             (take-next-task ()
               :report "Take the oldest open task that fits instead."
               (%locked (store)
                 (%take-oldest-locked store lane host offers)))))
          (t (error refusal)))))

(defun %held-refusal (task id lane)
  "→ the refusal when LANE does not hold TASK (ID), else NIL."
  (cond ((null task) (make-condition 'task-not-found :id id))
        ((not (and (eq :taken (task-state task))
                   (equal lane (task-taker task))))
         (make-condition 'task-not-held :id id :lane lane :taker (task-taker task)))
        (t nil)))

(defmethod report-result ((store memory-store) id lane outcome &key log ref)
  (check-type id integer)
  (check-type lane %name)
  (check-type outcome (member :pass :fail))
  (check-type log %optional-name)
  (check-type ref %optional-name)
  (let ((now (store-now store)))
    (multiple-value-bind (task refusal)
        (%locked (store)
          (let* ((old (gethash id (%tasks store)))
                 (refusal (%held-refusal old id lane)))
            (if refusal
                (values nil refusal)
                (let ((new (%copy-task old :state :done :outcome outcome
                                           :log log :ref ref)))
                  (setf (gethash id (%tasks store)) new)
                  (%post-locked store now (list :lane (task-asker new)) :notice
                                (format nil "Task ~D: ~(~A~)." id outcome)
                                lane (task-taker-host new)
                                (list :event :task-done :task id :outcome outcome))
                  (values new nil)))))
      (when refusal
        (error refusal))
      task)))

(defmethod release-task ((store memory-store) id lane)
  (check-type id integer)
  (check-type lane %name)
  (multiple-value-bind (task refusal)
      (%locked (store)
        (let* ((old (gethash id (%tasks store)))
               (refusal (%held-refusal old id lane)))
          (if refusal
              (values nil refusal)
              (progn
                (%reopen-locked store id)
                (values (setf (gethash id (%tasks store))
                              (%copy-task old :state :open :taker nil :taker-host nil))
                        nil)))))
    (when refusal
      (error refusal))
    task))

(defmethod find-task ((store memory-store) id)
  (check-type id integer)
  (%locked (store)
    (values (gethash id (%tasks store)))))

(defmethod list-tasks ((store memory-store) &key state asker taker)
  (check-type state (or null (member :open :taken :done)))
  (check-type asker %optional-name)
  (check-type taker %optional-name)
  (sort (%locked (store)
          (loop for task being the hash-values of (%tasks store)
                when (and (or (null state) (eq state (task-state task)))
                          (or (null asker) (equal asker (task-asker task)))
                          (or (null taker) (equal taker (task-taker task))))
                  collect task))
        #'< :key #'task-id))

(defmethod delete-task ((store memory-store) id)
  (check-type id (integer 1))
  (%locked (store)
    (when (remhash id (%tasks store))
      (setf (%open-ids store) (delete id (%open-ids store)))
      t)))
