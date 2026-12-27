(in-package #:collab-protocol)

;;; Pure helpers: plain data, topics, kinds, needs, versions, paths.

(defun %plain-atom-p (x)
  (or (null x) (eq x t) (numberp x) (stringp x) (keywordp x)))

(defun plain-data-p (x)
  "True when X is plain data: NIL, T, a number, a string, a keyword, or a
proper list of plain data. Never calls anything found in X; dotted and
circular lists are refused."
  (let ((path (make-hash-table :test #'eq)))
    (labels ((walk (x)
               (cond ((atom x) (%plain-atom-p x))
                     (t
                      (let ((spine '()))
                        (unwind-protect
                             (loop for tail = x then (cdr tail)
                                   do (cond ((null tail) (return t))
                                            ((atom tail) (return nil))
                                            ((gethash tail path) (return nil))
                                            (t (setf (gethash tail path) t)
                                               (push tail spine)
                                               (unless (walk (car tail))
                                                 (return nil)))))
                          (dolist (cell spine)
                            (remhash cell path))))))))
      (walk x))))

(deftype %plain-data ()
  '(satisfies plain-data-p))

(deftype %plain-list ()
  '(and list (satisfies plain-data-p)))

(defun topicp (x)
  "True when X is a board topic: :EVERYONE, or (:REPO name), (:LANE name),
(:HOST id) with a string name."
  (or (eq x :everyone)
      (and (consp x)
           (member (car x) '(:repo :lane :host))
           (consp (cdr x))
           (stringp (cadr x))
           (null (cddr x)))))

(deftype topic ()
  "A board topic: :EVERYONE, (:REPO name), (:LANE name) or (:HOST id)."
  '(satisfies topicp))

(deftype board-kind ()
  "The kind of a board message. A question is open until an answer names it. Work to hand
over is a task (POST-TASK), not a message."
  '(member :notice :question :answer :warning))

(defun %topic-list-p (x)
  (and (listp x)
       (handler-case (every #'topicp x)
         (type-error () nil))))

(deftype %topic-list ()
  '(and list (satisfies %topic-list-p)))

(defun %plist-value (plist key)
  "→ the value of KEY in PLIST and T, or NIL and NIL."
  (loop for tail on plist by #'cddr
        when (and (consp (cdr tail)) (eql (car tail) key))
          do (return-from %plist-value (values (cadr tail) t)))
  (values nil nil))

(defun fits-p (needs offers)
  "True when every key of the NEEDS plist is in the OFFERS plist with an
EQUAL value. No needs fit any offers."
  (check-type needs list)
  (check-type offers list)
  (loop for (key value) on needs by #'cddr
        always (multiple-value-bind (offered found) (%plist-value offers key)
                 (and found (equal offered value)))))

;;; Versions: dot-separated decimal numbers.

(defun %parse-version (string)
  "→ the list of integers of a version STRING, or NIL when malformed."
  (when (and (stringp string) (plusp (length string)))
    (loop with start = 0
          for dot = (position #\. string :start start)
          for part = (subseq string start (or dot (length string)))
          unless (and (plusp (length part)) (every #'digit-char-p part))
            do (return nil)
          collect (parse-integer part)
          while dot
          do (setf start (1+ dot)))))

(defun version-string-p (x)
  "True when X is a version string: dot-separated decimal numbers, such as
\"0.4.0\". Reservations take only these."
  (and (%parse-version x) t))

(deftype version-string ()
  "A string of dot-separated decimal numbers (VERSION-STRING-P)."
  '(and string (satisfies version-string-p)))

(defun %format-version (parts)
  (format nil "~{~D~^.~}" parts))

(defun next-version (version)
  "→ the version after VERSION at the same bump level: one added to the last
non-zero part, the parts after it zero. \"0.3.1\" → \"0.3.2\", \"0.4.0\" →
\"0.5.0\", \"0.0.0\" → \"0.0.1\". A malformed VERSION signals TYPE-ERROR."
  (check-type version version-string)
  (let* ((parts (coerce (%parse-version version) 'vector))
         (index (or (position-if #'plusp parts :from-end t)
                    (1- (length parts)))))
    (incf (aref parts index))
    (loop for i from (1+ index) below (length parts)
          do (setf (aref parts i) 0))
    (%format-version (coerce parts 'list))))

(defun version< (a b)
  "True when version string A comes before B in numeric order, part by part;
a missing part counts as zero (\"0.4\" and \"0.4.0\" are equal). The order
LIST-RESERVATIONS sorts by. A malformed version signals TYPE-ERROR."
  (check-type a version-string)
  (check-type b version-string)
  (loop for x = (%parse-version a) then (rest x)
        for y = (%parse-version b) then (rest y)
        while (or x y)
        do (let ((p (or (first x) 0))
                 (q (or (first y) 0)))
             (cond ((< p q) (return t))
                   ((> p q) (return nil))))
        finally (return nil)))

;;; Checkout paths: plain strings, "/" separated.

(defun %path-key (path)
  "PATH without trailing slashes (\"/\" stays \"/\")."
  (let ((end (length path)))
    (loop while (and (> end 1) (char= (char path (1- end)) #\/))
          do (decf end))
    (subseq path 0 end)))

(defun same-path-p (a b)
  "True when checkout paths A and B (strings) are the same, trailing / ignored.
The rule ANNOUNCE warns CHECKOUT-SHARED by."
  (check-type a string)
  (check-type b string)
  (string= (%path-key a) (%path-key b)))

(defun path-inside-p (path root)
  "True when PATH is ROOT or inside it, on a component boundary (strings,
trailing / ignored): /w/r1/src is inside /w/r1, /w/r10 is not. The rule
WHO matches :PATH by."
  (check-type path string)
  (check-type root string)
  (let ((p (%path-key path))
        (r (%path-key root)))
    (or (string= p r)
        (and (plusp (length r))
             (> (length p) (length r))
             (string= r p :end2 (length r))
             (or (char= (char r (1- (length r))) #\/)
                 (char= (char p (length r)) #\/))))))
