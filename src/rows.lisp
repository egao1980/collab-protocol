(in-package #:collab-protocol)

;;; Records as rows: plain data that another store, a file or a journal can
;;; carry. A row is (KIND KEY VALUE); the kinds are described at STORE-RECORDS.
;;; The readers of a record copy its lists, so a row shares nothing with it.

(defparameter *row-kinds*
  '(:counter :host :lane :reservation :published :message :reader :readings :task))

(defun %set-plist (&rest plist)
  "PLIST without the keys whose value is NIL."
  (loop for (key value) on plist by #'cddr
        when value
          collect key and collect value))

(defun %row-value (kind record)
  "→ the VALUE of the row of RECORD, what a memory store keeps for KIND."
  (ecase kind
    ((:counter :published) record)
    (:host (%set-plist :os (host-os record) :arch (host-arch record)
                       :offers (host-offers record) :last-seen (host-last-seen record)))
    (:lane (%set-plist :host (announcement-host record) :repo (announcement-repo record)
                       :path (announcement-path record) :branch (announcement-branch record)
                       :pids (announcement-pids record) :state (announcement-state record)
                       :expires-at (announcement-expires-at record)
                       :ttl (%announcement-ttl record)))
    (:reservation (list :lane (reservation-lane record)
                        :expires-at (reservation-expires-at record)))
    (:message (%set-plist :time (message-time record) :topic (message-topic record)
                          :kind (message-kind record) :text (message-text record)
                          :author (message-author record) :host (message-host record)
                          :data (message-data record) :reply-to (message-reply-to record)
                          :key (message-key record) :expires-at (message-expires-at record)
                          :answered-by (message-answered-by record)
                          :replaced-by (message-replaced-by record)))
    (:reader (destructuring-bind (time seen releases) record
               (list :time time :seen seen :releases releases)))
    ;; kept newest first
    (:readings (loop for r in (reverse record)
                     collect (list (reading-lane r) (reading-host r) (reading-time r))))
    (:task (%set-plist :what (task-what record) :asker (task-asker record)
                       :asker-host (task-asker-host record) :item (task-item record)
                       :needs (task-needs record) :data (task-data record)
                       :state (task-state record) :taker (task-taker record)
                       :taker-host (task-taker-host record) :outcome (task-outcome record)
                       :log (task-log record) :ref (task-ref record)
                       :posted-at (task-posted-at record)))))

(defun %row-record (kind key value)
  "→ what a memory store keeps for the row (KIND KEY VALUE)."
  (flet ((record (class &rest initargs)
           (apply #'make-instance class (append initargs (copy-tree value)))))
    (ecase kind
      ((:counter :published) value)
      (:host (record 'host :id key))
      (:lane (record 'announcement :lane (first key) :item (second key)))
      (:reservation (record 'reservation :repo (first key) :version (second key)))
      (:message (record 'message :cursor key))
      (:reader (destructuring-bind (&key time seen releases) value
                 (list time seen releases)))
      (:readings (reverse (loop for (lane host time) in value
                                collect (make-instance 'reading :lane lane :host host :time time))))
      (:task (record 'task :id key)))))
