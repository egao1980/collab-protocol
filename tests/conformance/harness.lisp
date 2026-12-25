(in-package #:collab-protocol/conformance)

(defvar *store-factory* nil
  "Function (&key clock lease) → a fresh, empty store. CLOCK is a function
of no arguments returning the time in seconds; LEASE is the default time to
live in seconds.")

(defun conformance-system ()
  "The ASDF system that holds the store cases."
  (asdf:find-system "collab-protocol/conformance"))

(defun run-conformance (factory &key (systems '()) (style :spec))
  "Run the store cases (and SYSTEMS, more test systems) with FACTORY as
*STORE-FACTORY*. → true when every case passed."
  (let ((*store-factory* factory))
    (rove:run (cons (conformance-system) systems) :style style)))

(defvar *sink* nil
  "Holds results so that a call under SIGNALS cannot be dropped.")

(defun fresh-store (&key (lease 60) (start 1000))
  "→ a fresh store on a hand-driven clock, and a function (SECONDS) that
moves that clock forward. The clock starts at START."
  (unless *store-factory*
    (error "collab-protocol/conformance: bind *STORE-FACTORY* first"))
  (let* ((now start)
         (store (funcall *store-factory*
                         :clock (lambda () now)
                         :lease lease)))
    (values store (lambda (seconds) (incf now seconds)))))

(defun lanes (announcements)
  (mapcar #'c:announcement-lane announcements))

(defun texts (messages)
  (mapcar #'c:message-text messages))

(defun ids (tasks)
  (mapcar #'c:task-id tasks))

(defmacro capture-warnings ((var type &optional (result (gensym "RESULT"))) form &body body)
  "Run FORM, muffling and collecting each warning of TYPE into VAR (in
order), then BODY with VAR and RESULT (FORM's first value) bound."
  `(let* ((,var '())
          (,result (handler-bind ((,type (lambda (w)
                                           (setf ,var (append ,var (list w)))
                                           (muffle-warning w))))
                     ,form)))
     (declare (ignorable ,result))
     ,@body))
