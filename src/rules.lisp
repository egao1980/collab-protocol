(in-package #:collab-protocol)

;;; Which offers meet the needs of a task, and which bid gets it. Both are
;;; Datalog rules; the Lisp here turns needs, offers and bids into facts and
;;; reads the answer.

(defun %finite-real-p (x)
  "True when X is a real that compares with others: no infinity, no NaN."
  (typecase x
    (rational t)
    (float (<= most-negative-double-float x most-positive-double-float))))

(defmacro %define-rules (name rules documentation)
  "NAME is a function → the program of RULES without facts, made once."
  (let ((program (gensym "PROGRAM")))
    `(let ((,program nil))
       (defun ,name ()
         ,documentation
         ;; two threads may both make it: they are equal
         (or ,program
             (setf ,program (logic:make-program
                             :backend (logic-backend-datalog:make-datalog-backend)
                             :rules ,rules)))))))

;;; Needs. ?N is a need, ?C one limit of it ((:at-least 8 :at-most 16) has
;;; two), ?V a number that stands for a value: equal values have the same one.

(%define-rules %needs-rules
               '((rule (:met ?n) :- (:needed ?n ?v) (:offered ?n ?v))
                 (rule (:met ?n) :- (:limit ?c ?n ?kind) (not (:broken ?n)))
                 (rule (:broken ?n) :- (:limit ?c ?n ?kind) (not (:holds ?c)))
                 (rule (:holds ?c) :- (:limit ?c ?n :at-least) (:bound ?c ?m) (:amount ?n ?x) (>= ?x ?m))
                 (rule (:holds ?c) :- (:limit ?c ?n :at-most) (:bound ?c ?m) (:amount ?n ?x) (<= ?x ?m))
                 (rule (:holds ?c) :- (:limit ?c ?n :one-of) (:among ?c ?v) (:item ?n ?v))
                 (rule (:holds ?c) :- (:limit ?c ?n :has) (:offered ?n ?v) (not (:lacking ?c)))
                 (rule (:lacking ?c) :- (:limit ?c ?n :has) (:among ?c ?v) (not (:item ?n ?v)))
                 (rule (:unmet ?n) :- (:needed ?n ?v) (not (:met ?n))))
               "→ the rules that say which needs are not met.")

(defun %limits (need)
  "→ NEED, a plist of limits, or NIL when it is a plain value."
  (and (consp need)
       (evenp (length need))
       (loop for (kind operand) on need by #'cddr
             always (case kind
                      ((:at-least :at-most) (%finite-real-p operand))
                      ((:one-of :has) (listp operand))))
       need))

(defun %needs-facts (needs offers)
  (let ((values (make-hash-table :test #'equal))
        (facts '())
        (limit 0))
    (labels ((fact (&rest fact) (push fact facts))
             (id (value)
               (or (gethash value values)
                   (setf (gethash value values) (hash-table-count values))))
             (offered (n value)
               (fact :offered n (id value))
               (when (%finite-real-p value) (fact :amount n value))
               (dolist (item (if (consp value) value (list value)))
                 (fact :item n (id item))))
             (limited (n kind operand)
               (let ((c (incf limit)))
                 (fact :limit c n kind)
                 (if (listp operand)
                     (dolist (value operand) (fact :among c (id value)))
                     (fact :bound c operand)))))
      (loop for (key need) on needs by #'cddr
            for n from 0
            do (fact :needed n (id need))
               (loop for (kind operand) on (%limits need) by #'cddr
                     do (limited n kind operand))
               (multiple-value-bind (value found) (%plist-value offers key)
                 (when found (offered n value)))))
    facts))

(defun unmet-needs (needs offers)
  "→ the NEEDS that OFFERS do not meet, in order, each as (:KEY key :NEED need
:OFFERED value), without :OFFERED when OFFERS do not have the key. NEEDS and
OFFERS are plists of plain data. A need is met by an EQUAL value, or is one or
more limits:

  (:at-least 8) (:at-most 64) (:at-least 8 :at-most 64)   a number in the range
  (:one-of (\"sbcl\" \"ccl\"))   the value, or an item of an offered list, is among these
  (:has (\"metal\" \"cuda\"))    all of these are items of the offered list, or the value"
  (check-type needs list)
  (check-type offers list)
  (when needs
    (loop for binding in (logic:query (%needs-rules) '(:unmet ?n)
                                      :assume (%needs-facts needs offers)
                                      :budget :unlimited)
          for n = (* 2 (cdr (first binding)))
          for key = (nth n needs)
          collect (multiple-value-bind (value found) (%plist-value offers key)
                    (list* :key key :need (copy-tree (nth (1+ n) needs))
                           (and found (list :offered (copy-tree value))))))))

(defun fits-p (needs offers)
  "True when OFFERS meet all NEEDS (see UNMET-NEEDS). No needs fit any offers."
  (null (unmet-needs needs offers)))

;;; The award. The criteria are stages: a bid is left after a stage when it was
;;; left before and has the least score of those. :UNKNOWN comes after every
;;; number, and text after text, in the order of LOGIC:TERM<.

(defconstant +stages+ 5 "The three criteria of a call, then the time of the bid and the lane.")

(defun %left (stage)
  (ecase stage (0 :left-0) (1 :left-1) (2 :left-2) (3 :left-3) (4 :left-4) (5 :left-5)))

(%define-rules %award-rules
               (loop for stage from 1 to +stages+
                     for before = (%left (1- stage))
                     collect `(rule (,(%left stage) ?b) :-
                                    (,before ?b) (:score ,stage ?b ?least)
                                    (aggregate :min ?least ?x (,before ?a) (:score ,stage ?a ?x))))
               "→ the rules that say which bids are left after each criterion.")

(defun %score (criterion bid)
  "→ what BID has for CRITERION, the least is the best."
  (or (ecase criterion
        (:fit (and (bid-fit bid) (- (bid-fit bid))))
        (:cost (bid-cost bid))
        (:ready (bid-ready-at bid))
        (:time (bid-time bid))
        (:lane (bid-lane bid))
        ((nil) 0))
      :unknown))

(defun choose-bid (needs bids &key (by *criteria*))
  "→ the bid of BIDS that gets a task with NEEDS, or NIL when none fits; second
value: for each other bid (:LANE lane :UNMET needs) as UNMET-NEEDS gives them, or
(:LANE lane :ON criterion), on what it lost.

The bids whose offers meet NEEDS are compared by each criterion of BY in order:
:FIT, the most; :COST, the least; :READY, the earliest. A bid that does not say
comes after those that do. Then the earlier bid (:TIME), then the name of the
lane (:LANE). So the order of BIDS does not matter."
  (let* ((criteria (append by '(:time :lane)))
         (unmet (loop for bid in bids collect (unmet-needs needs (bid-offers bid))))
         (program (logic:copy-program
                   (%award-rules)
                   :budget :unlimited
                   :facts (loop for bid in bids
                                for missing in unmet
                                for b from 0
                                unless missing
                                  collect (list (%left 0) b)
                                  and append (loop for stage from 1 to +stages+
                                                   collect (list :score stage b
                                                                 (%score (nth (1- stage) criteria)
                                                                         bid)))))))
    (flet ((left-p (b stage)
             (logic:holds-p program (list (%left stage) b) :budget :unlimited)))
      (loop with best = nil
            for bid in bids
            for missing in unmet
            for b from 0
            for lost = (and (not missing)
                            (loop for stage from 1 to +stages+
                                  unless (left-p b stage)
                                    return (nth (1- stage) criteria)))
            if missing
              collect (list :lane (bid-lane bid) :unmet missing) into grounds
            else if lost
                   collect (list :lane (bid-lane bid) :on lost) into grounds
            else do (setf best bid)
            finally (return (values best grounds))))))
