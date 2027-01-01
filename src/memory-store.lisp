(in-package #:collab-protocol)

;;; The in-memory store: plain tables behind one lock. Each method checks
;;; its arguments, reads the clock, does its table work in one lock hold
;;; (the locked part returns a result or a condition object, never
;;; signals), then signals outside the lock.
;;;
;;; An op that changes records does it in %UPDATING, through %PUT alone. So the
;;; store knows what one op changed: it gives that to COMMIT-RECORDS, and undoes
;;; it when that fails. An expired record is no news: a reading op leaves it, and
;;; %SWEEP drops it with the next announcement or reservation.

(defclass memory-store (collab-store)
  ((lock :initform (concurrency-protocol:make-lock :name "collab store")
         :reader %lock)
   (wakeup :initform (concurrency-protocol:make-condition-variable :name "collab board")
           :reader %wakeup)
   ;; the keys of a table are the keys of its rows (rows.lisp)
   (hosts :initform (make-hash-table :test #'equal) :reader %hosts)
   (lanes :initform (make-hash-table :test #'equal) :reader %lanes)
   (reservations :initform (make-hash-table :test #'equal) :reader %reservations)
   (published :initform (make-hash-table :test #'equal) :reader %published
              :documentation "(REPO VERSION) → the cursor of its notice.")
   (messages :initform (make-array 16 :adjustable t :fill-pointer 0) :reader %messages
             :documentation "The message with cursor N is in cell N-1, NIL when it was deleted.")
   (readers :initform (make-hash-table :test #'equal) :reader %readers
            :documentation "(LANE HOST) → (TIME SEEN RELEASES): the last reading, the cursor
up to which nothing is unread, and the cursor of the last release counted.")
   (readings :initform (make-hash-table) :reader %readings
             :documentation "Cursor → its READINGs, newest first.")
   (tasks :initform (make-hash-table) :reader %tasks)
   (counters :initform (make-hash-table) :reader %counters
             :documentation ":MESSAGE and :TASK → the last number handed out.")
   (open-ids :initform '() :accessor %open-ids
             :documentation "Ids of the open tasks, ascending.")
   (undo :initform '() :accessor %undo
         :documentation "What the op under way replaced, newest first: (KIND KEY OLD)."))
  (:documentation "Thread-safe in-memory COLLAB-STORE. Make it with
MAKE-MEMORY-STORE. A store that keeps its records in another place subclasses
it, specialises COMMIT-RECORDS and starts with LOAD-RECORDS."))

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

;;; Changes

(defun %table (store kind)
  (ecase kind
    (:counter (%counters store))
    (:host (%hosts store))
    (:lane (%lanes store))
    (:reservation (%reservations store))
    (:published (%published store))
    (:reader (%readers store))
    (:readings (%readings store))
    (:task (%tasks store))))

(defun %get (store kind key)
  "Under the lock: → what STORE keeps of KIND for KEY, or NIL."
  (if (eq kind :message)
      (%message-at store key)
      (values (gethash key (%table store kind)))))

(defun %set (store kind key record)
  "Under the lock: keep RECORD of KIND for KEY, nothing when it is NIL."
  (cond ((eq kind :message)
         (let ((messages (%messages store)))
           (loop while (< (fill-pointer messages) key)
                 do (vector-push-extend nil messages))
           (setf (aref messages (1- key)) record)))
        (record (setf (gethash key (%table store kind)) record))
        (t (remhash key (%table store kind))))
  (when (eq kind :task)
    (let ((others (remove key (%open-ids store))))
      (setf (%open-ids store)
            (if (and record (eq :open (task-state record)))
                (merge 'list (list key) others #'<)
                others))))
  record)

(defun %put (store kind key record)
  "In %UPDATING: %SET, and remember what was there. → RECORD."
  (push (list kind key (%get store kind key)) (%undo store))
  (%set store kind key record))

(defun %count (store counter)
  "Under the lock: → the last number COUNTER handed out, 0 for none."
  (or (%get store :counter counter) 0))

(defun %next (store counter)
  "In %UPDATING: → the next number of COUNTER."
  (%put store :counter counter (1+ (%count store counter))))

(defun %changes (store)
  "In %UPDATING: → the rows that differ from before the op, each once."
  (let ((seen (make-hash-table :test #'equal)))
    (loop for (kind key old) in (reverse (%undo store))
          for name = (list kind key)
          for new = (%get store kind key)
          unless (or (gethash name seen) (eql old new))
            collect (list kind key (and new (%row-value kind new)))
          do (setf (gethash name seen) t))))

(defun %call-updating (store commit function)
  (let ((done nil))
    (%locked (store)
      (unwind-protect
           (multiple-value-prog1 (funcall function)
             (let ((changes (and commit (%changes store))))
               (when changes
                 (commit-records store changes)))
             (setf done t))
        (unless done
          (loop for (kind key old) in (%undo store)
                do (%set store kind key old)))
        (setf (%undo store) '())))))

(defmacro %updating ((store) &body body)
  "BODY in one lock hold, as one change of the records: all of it is kept and
committed, or nothing of it on a non-local exit."
  `(%call-updating ,store t (lambda () ,@body)))

(defmethod commit-records ((store memory-store) changes)
  (declare (ignore changes))
  nil)

(defmethod store-records ((store memory-store))
  (%locked (store)
    (loop for kind in *row-kinds*
          nconc (if (eq kind :message)
                    (loop for message across (%messages store)
                          when message
                            collect (list kind (message-cursor message) (%row-value kind message)))
                    (loop for key being the hash-keys of (%table store kind)
                            using (hash-value record)
                          collect (list kind (copy-tree key) (%row-value kind record)))))))

(defmethod load-records ((store memory-store) records)
  (let ((refusal
          (%call-updating
           store nil
           (lambda ()
             (if (or (some #'identity (%messages store))
                     (some (lambda (kind)
                             (and (not (eq kind :message))
                                  (plusp (hash-table-count (%table store kind)))))
                           *row-kinds*))
                 (make-condition 'store-not-empty :store store)
                 (loop for row in records
                       for (kind key value) = row
                       do (unless (member kind *row-kinds*)
                            (error 'unknown-record :record row))
                          (%put store kind (copy-tree key) (%row-record kind key value))))))))
    (when refusal
      (error refusal))
    store))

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
    (%updating (store)
               (%put store :host id host))))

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
  "Under the lock: → LANE's live announcement for ITEM, or NIL."
  (let ((record (%get store :lane (list lane item))))
    (and record (%live-p (announcement-expires-at record) now) record)))

(defun %live-lanes (store now)
  "Under the lock: → every live announcement."
  (loop for record being the hash-values of (%lanes store)
        when (%live-p (announcement-expires-at record) now)
          collect record))

(defun %live-lane-records (store lane now)
  "Under the lock: → LANE's live announcements, every item."
  (remove lane (%live-lanes store now) :key #'announcement-lane :test-not #'equal))

(defun %sweep (store now)
  "In %UPDATING: drop the announcements and reservations that expired."
  (flet ((sweep (kind expires-at)
           (dolist (key (loop for key being the hash-keys of (%table store kind)
                                using (hash-value record)
                              unless (%live-p (funcall expires-at record) now)
                                collect key))
             (%put store kind key nil))))
    (sweep :lane #'announcement-expires-at)
    (sweep :reservation #'reservation-expires-at)))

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
           (%updating (store)
                      (%sweep store now)
                      (%put store :lane (list lane item) record)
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
           (%updating (store)
                      (loop for old in (if item-p
                                           (let ((one (%live-lane store lane item now)))
                                             (and one (list one)))
                                           (%live-lane-records store lane now))
                            collect (%put store :lane (list lane (announcement-item old))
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
    (%updating (store)
               (let ((live (if item-p
                               (%live-lane store lane item now)
                               (%live-lane-records store lane now))))
                 (dolist (key (if item-p
                                  (list (list lane item))
                                  (loop for key being the hash-keys of (%lanes store)
                                        when (equal (first key) lane) collect key)))
                   (%put store :lane key nil))
                 ;; the reservations go with the lane's last record
                 (unless (%live-lane-records store lane now)
                   (dolist (key (loop for key being the hash-keys of (%reservations store)
                                        using (hash-value r)
                                      when (equal (reservation-lane r) lane)
                                        collect key))
                     (%put store :reservation key nil)))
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
when LANE may reserve VERSION of REPO."
  (let* ((key (list repo version))
         (r (%get store :reservation key)))
    (cond ((%get store :published key) :published)
          ((null r) nil)
          ((not (%live-p (reservation-expires-at r) now)) nil)
          ((equal (reservation-lane r) lane) nil)
          (t (reservation-lane r)))))

(defun %reserve-locked (store repo version lane ttl now scan)
  "In %UPDATING: reserve VERSION, or with SCAN the first free version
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
             (%sweep store now)
             (%put store :reservation (list repo v)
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
        (%updating (store)
                   (%reserve-locked store repo version lane lease now nil))
      (or reservation
          (restart-case (error refusal)
            (take-next-version ()
              :report "Reserve the first free version after the refused one."
              (let ((now (store-now store)))
                (values (%updating (store)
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
        (key (list repo version)))
    (%updating (store)
               (let ((r (%get store :reservation key)))
                 (when (and r (%live-p (reservation-expires-at r) now)
                            (equal (reservation-lane r) lane))
                   (%put store :reservation key nil)
                   t)))))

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
            (loop for r being the hash-values of (%reservations store)
                  when (and (%live-p (reservation-expires-at r) now)
                            (or (null repo) (equal repo (reservation-repo r))))
                    collect r))
          #'%reservation<)))

(defmethod delete-reservation ((store memory-store) repo version)
  (check-type repo %name)
  (check-type version version-string)
  (let ((now (store-now store))
        (key (list repo version)))
    (%updating (store)
               (let ((r (%get store :reservation key)))
                 (when r
                   (%put store :reservation key nil)
                   (and (%live-p (reservation-expires-at r) now) t))))))

;;; Board

(defun %post-locked (store now topic kind text author host data &key reply-to key ttl)
  "In %UPDATING: append a message, wake every waiter. → the message."
  (let* ((cursor (%next store :message))
         (message (make-instance 'message
                                 :cursor cursor
                                 :time now :topic (copy-tree topic) :kind kind
                                 :text text :author author :host host
                                 :data (copy-tree data) :reply-to reply-to :key key
                                 :expires-at (and ttl (+ now ttl)))))
    (when key
      (dolist (old (%messages-where store 0
                                    (lambda (m)
                                      (and (equal key (message-key m))
                                           (null (message-replaced-by m))
                                           (equal topic (message-topic m))))))
        (%put store :message (message-cursor old) (%copy-message old :replaced-by cursor))))
    (when (eq kind :answer)
      (let ((question (%message-at store reply-to)))
        (when (and (eq :question (message-kind question)) (null (message-answered-by question)))
          (%put store :message reply-to (%copy-message question :answered-by cursor)))))
    (%put store :message cursor message)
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
        (key (list repo version)))
    (%updating (store)
               (%put store :reservation key nil)
               (let ((first (%get store :published key)))
                 (if first
                     (%message-at store first)
                     (let ((message (%post-locked store now (list :repo repo) :notice
                                                  (format nil "~A ~A is published." repo version)
                                                  lane host
                                                  (list :event :published :repo repo :version version))))
                       (%put store :published key (message-cursor message))
                       message))))))

(defmethod version-published-p ((store memory-store) repo version)
  (check-type repo %name)
  (check-type version version-string)
  (%locked (store)
    (and (%get store :published (list repo version)) t)))

(defmethod mark-repo-created ((store memory-store) repo &key lane host)
  (check-type repo %name)
  (check-type lane %optional-name)
  (check-type host %optional-name)
  (let ((now (store-now store)))
    (%updating (store)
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
    (or (%updating (store)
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
    (%count store :message)))

(defmethod delete-message ((store memory-store) cursor)
  (check-type cursor (integer 1))
  (%updating (store)
             (when (%message-at store cursor)
               (%put store :message cursor nil)
               (%put store :readings cursor nil)
               ;; what it answered is open again, what it replaced is news again
               (dolist (old (%messages-where store 0
                                             (lambda (m)
                                               (or (eql cursor (message-answered-by m))
                                                   (eql cursor (message-replaced-by m))))))
                 (%put store :message (message-cursor old)
                       (apply #'%copy-message old
                              (append (when (eql cursor (message-answered-by old)) '(:answered-by nil))
                                      (when (eql cursor (message-replaced-by old)) '(:replaced-by nil))))))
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
      (%get store :reader (list lane host))
    (if time
        (values seen releases)
        (let* ((start (- now +first-reading+))
               (first (find-if (lambda (m) (and m (> (message-time m) start)))
                               (%messages store)))
               (cursor (if first
                           (1- (message-cursor first))
                           (%count store :message))))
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
    (%updating (store)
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
                        (newest (%count store :message)))
                   (unless peek
                     (dolist (message (inbox-messages inbox))
                       (let ((cursor (message-cursor message)))
                         (%put store :readings cursor
                               (cons (make-instance 'reading :lane lane :host host :time now)
                                     (%get store :readings cursor)))))
                     (%put store :reader (list lane host)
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
      (loop for (lane on) being the hash-keys of (%readers store)
                    using (hash-value state)
                  when (and (equal host on) (> (first state) (- now +first-reading+)))
                    do (pushnew lane lanes :test #'equal))
      (loop for lane in (sort lanes #'string<)
            for unread = (%unread store (%reader store lane host now) (list (list :lane lane))
                                  lane host)
            for inbox = (and unread
                             (arrange-inbox unread '() '() :lane lane :host host :now now
                                                           :limit (length unread)))
            when (and inbox (inbox-messages inbox))
              collect (cons lane (inbox-messages inbox))))))

;;; Work queue

(defmethod post-task ((store memory-store) what asker &key host item needs data)
  (check-type what string)
  (check-type asker %name)
  (check-type host %optional-name)
  (check-type item %optional-name)
  (check-type needs %plain-list)
  (check-type data %plain-data)
  (let ((now (store-now store)))
    (%updating (store)
               (let ((id (%next store :task)))
                 (%put store :task id
                       (make-instance 'task :id id :what what :asker asker :asker-host host
                                            :item item :needs (copy-tree needs)
                                            :data (copy-tree data) :state :open
                                            :posted-at now))))))

(defun %take-locked (store task lane host)
  "In %UPDATING: store TASK as taken by LANE on HOST. → the new task."
  (%put store :task (task-id task)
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
      (%updating (store)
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
                                (values nil (make-condition (if (eq :bidding (task-state task))
                                                                'task-wants-bids
                                                                'task-already-taken)
                                                            :id id :taker (task-taker task))
                                        offers))
                               (t (values (%take-locked store task lane host) nil offers)))))))
    (cond ((null refusal) task)
          ((typep refusal 'task-already-taken)
           (restart-case (error refusal)
             (take-next-task ()
               :report "Take the oldest open task that fits instead."
               (%updating (store)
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
        (%updating (store)
                   (let* ((old (gethash id (%tasks store)))
                          (refusal (%held-refusal old id lane)))
                     (if refusal
                         (values nil refusal)
                         (let ((new (%copy-task old :state :done :outcome outcome
                                                    :log log :ref ref)))
                           (%put store :task id new)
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
      (%updating (store)
                 (let* ((old (gethash id (%tasks store)))
                        (refusal (%held-refusal old id lane)))
                   (if refusal
                       (values nil refusal)
                       (values (%put store :task id
                                     (released-task old))
                               nil))))
    (when refusal
      (error refusal))
    task))

(defmethod find-task ((store memory-store) id)
  (check-type id integer)
  (%locked (store)
    (values (gethash id (%tasks store)))))

(defmethod list-tasks ((store memory-store) &key state asker taker)
  (check-type state (or null (member :open :bidding :taken :done)))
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
  (%updating (store)
             (when (%get store :task id)
               (%put store :task id nil)
               t)))

;;; Bids. What happens to the task is in bids.lisp.

(defmethod call-for-bids ((store memory-store) what asker
                          &key host item needs data (by *criteria*) within)
  (check-type what string)
  (check-type asker %name)
  (check-type host %optional-name)
  (check-type item %optional-name)
  (check-type needs %plain-list)
  (check-type data %plain-data)
  (let* ((now (store-now store))
         (call (make-call now :by by :within within)))
    (%updating (store)
      (let ((id (%next store :task)))
        (%put store :task id
              (make-instance 'task :id id :what what :asker asker :asker-host host
                                   :item item :needs (copy-tree needs)
                                   :data (copy-tree data) :state :bidding
                                   :call call :posted-at now))))))

(defun %change-bidding (store id function &key now event author host)
  "Keep what FUNCTION makes of task ID, a task or NIL and a refusal, and post the
notice of EVENT when there is one. → the new task or NIL. Signals the refusal."
  (multiple-value-bind (task refusal)
      (%updating (store)
        (multiple-value-bind (task refusal) (funcall function (gethash id (%tasks store)))
          (when task
            (%put store :task id task)
            (when event
              (multiple-value-bind (topic text data key) (task-notice task event)
                (%post-locked store now topic :notice text author host data :key key))))
          (values task refusal)))
    (when refusal
      (error refusal))
    task))

(defmethod place-bid ((store memory-store) id lane
                      &key host (offers nil offers-p) fit cost within)
  (check-type id integer)
  (check-type host %optional-name)
  (let* ((now (store-now store))
         (known (and host (not offers-p) (find-host store host)))
         (bid (make-bid lane now :host host :fit fit :cost cost :within within
                                 :offers (if known (host-offers known) offers))))
    (%change-bidding store id (lambda (task) (task-with-bid task id bid))
                     :now now :event :task-bid :author lane :host host)))

(defmethod withdraw-bid ((store memory-store) id lane)
  (check-type id integer)
  (check-type lane %name)
  (and (%change-bidding store id (lambda (task) (task-without-bid task id lane)))
       t))

(defmethod award-task ((store memory-store) id lane)
  (check-type id integer)
  (check-type lane %name)
  (let ((now (store-now store)))
    (%change-bidding store id (lambda (task) (awarded-task task id lane now))
                     :now now :event :task-awarded :author lane)))
