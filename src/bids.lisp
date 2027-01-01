(in-package #:collab-protocol)

;;; What an op does to a task that asks for bids, apart from any store: a task
;;; in, a new task or the refusal out. A store finds the task, keeps the new
;;; one and posts the notice, all in one change, and signals the refusal after
;;; that.

(deftype %amount ()
  '(and (real 0) (satisfies %finite-real-p)))

(defun %criteria-p (x)
  (and (consp x)
       (null (set-difference x *criteria*))
       (equal x (remove-duplicates x))))

(defun make-call (now &key (by *criteria*) within)
  "→ the TASK-CALL of a task that asks for bids at NOW. BY: what counts, in
order, one or more of :FIT :COST :READY. WITHIN: seconds to the deadline."
  (check-type by (satisfies %criteria-p))
  (check-type within (or null %amount))
  (list* :by (copy-list by)
         (and within (list :until (+ now within)))))

(defun make-bid (lane now &key host offers fit cost within)
  "→ a BID of LANE at NOW. Arguments as for PLACE-BID, else TYPE-ERROR."
  (check-type lane string)
  (check-type host (or null string))
  (check-type offers %plain-list)
  (check-type fit (or null (integer 0 100)))
  (check-type cost (or null %amount))
  (check-type within (or null %amount))
  (make-instance 'bid :lane lane :host host :offers (copy-tree offers) :fit fit :cost cost
                      :ready-at (and within (+ now within)) :time now))

(defun %bidding-refusal (task id)
  (cond ((null task) (make-condition 'task-not-found :id id))
        ((not (eq :bidding (task-state task)))
         (make-condition 'task-takes-no-bids :id id :state (task-state task)))))

(defun %other-bids (task lane)
  (remove lane (task-bids task) :key #'bid-lane :test #'equal))

(defun task-with-bid (task id bid)
  "→ TASK, what the store has for ID or NIL, with BID in place of the earlier one
of its lane; or NIL and the refusal, a condition to signal."
  (let ((refusal (%bidding-refusal task id)))
    (if refusal
        (values nil refusal)
        (%copy-task task :bids (append (%other-bids task (bid-lane bid)) (list bid))))))

(defun task-without-bid (task id lane)
  "→ TASK (or NIL) of ID without the bid of LANE, NIL when it has none; second
value: the refusal, a condition to signal."
  (let ((refusal (%bidding-refusal task id)))
    (cond (refusal (values nil refusal))
          ((find lane (task-bids task) :key #'bid-lane :test #'equal)
           (%copy-task task :bids (%other-bids task lane))))))

(defun awarded-task (task id lane now)
  "→ TASK (or NIL) of ID, :TAKEN by the lane of the bid that CHOOSE-BID names, NIL
when no bid fits; second value: the refusal, a condition to signal. LANE asks for
it: the asker may at any time, another lane from the deadline on."
  (let* ((refusal (%bidding-refusal task id))
         (call (and task (task-call task)))
         (until (getf call :until)))
    (cond (refusal (values nil refusal))
          ((not (or (equal lane (task-asker task))
                    (and until (<= until now))))
           (values nil (make-condition 'bids-open :id id :asker (task-asker task) :until until)))
          (t (let ((bid (choose-bid (task-needs task) (task-bids task) :by (getf call :by))))
               (and bid
                    (%copy-task task :state :taken :taker (bid-lane bid)
                                     :taker-host (bid-host bid))))))))

(defun released-task (task)
  "→ TASK given back by its taker: :OPEN, or :BIDDING without the taker's bid when
it asks for bids."
  (if (task-call task)
      (%copy-task task :state :bidding :taker nil :taker-host nil
                       :bids (%other-bids task (task-taker task)))
      (%copy-task task :state :open :taker nil :taker-host nil)))

(defun task-notice (task event)
  "→ the topic, text, data and key of the notice a store posts when TASK got a bid
(EVENT :TASK-BID, to the asker) or was awarded (:TASK-AWARDED, to the winner)."
  (let ((id (task-id task)))
    (ecase event
      (:task-bid
       (let ((count (length (task-bids task))))
         (values (list :lane (task-asker task))
                 (format nil "Task ~D has ~D bid~:P." id count)
                 (list :event event :task id :bids count)
                 (format nil "task-~D-bids" id))))
      (:task-awarded
       (values (list :lane (task-taker task))
               (format nil "Task ~D is yours: your bid won." id)
               (list :event event :task id)
               nil)))))

(defmethod explain-task ((store collab-store) id lane &key host (offers nil offers-p))
  (check-type id integer)
  (check-type lane string)
  (check-type offers %plain-list)
  (let* ((task (or (find-task store id) (error 'task-not-found :id id)))
         (bids (task-bids task))
         (bid (find lane bids :key #'bid-lane :test #'equal))
         (known (and host (not offers-p) (not bid) (find-host store host)))
         (offers (cond (bid (bid-offers bid))
                       (offers-p offers)
                       (known (host-offers known)))))
    (multiple-value-bind (best grounds)
        (and bid (choose-bid (task-needs task) bids :by (getf (task-call task) :by)))
      (let ((lost-on (getf (find lane grounds :key #'second :test #'equal) :on)))
        (%set-plist :task id :state (task-state task) :taker (task-taker task)
                    :bid (and bid t)
                    :unmet (unmet-needs (task-needs task) offers)
                    :lost-to (and lost-on (bid-lane best))
                    :on lost-on)))))
