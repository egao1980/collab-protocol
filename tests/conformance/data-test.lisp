(in-package #:collab-protocol/conformance)

;;; Pure helpers: plain data, topics, needs matching, next version.

(deftest plain-data-accepts-strings-numbers-keywords-and-lists
  (ok (c:plain-data-p nil))
  (ok (c:plain-data-p t))
  (ok (c:plain-data-p 42))
  (ok (c:plain-data-p 1/2))
  (ok (c:plain-data-p "text"))
  (ok (c:plain-data-p :os))
  (ok (c:plain-data-p '(:os "darwin" :lisps ("sbcl" "ccl") :cores 8))))

(deftest plain-data-refuses-functions-objects-and-other-symbols
  (ng (c:plain-data-p (lambda () t)))
  (ng (c:plain-data-p (list :hook #'car)))
  (ng (c:plain-data-p 'cl:car))
  (ng (c:plain-data-p (make-hash-table)))
  (ng (c:plain-data-p #(1 2 3)))
  (ng (c:plain-data-p '(1 . 2))))

(deftest topics-are-everyone-or-a-repo-lane-or-host
  (ok (c:topicp :everyone))
  (ok (c:topicp '(:repo "json-protocol")))
  (ok (c:topicp '(:lane "fix-42")))
  (ok (c:topicp '(:host "mac")))
  (ok (typep '(:repo "x") 'c:topic))
  (ng (c:topicp :nowhere))
  (ng (c:topicp '(:repo)))
  (ng (c:topicp '(:repo :x)))
  (ng (c:topicp '(:team "a")))
  (ng (c:topicp '(:repo "x" "y"))))

(deftest board-kinds-are-notice-question-warning
  (ok (typep :notice 'c:board-kind))
  (ok (typep :question 'c:board-kind))
  (ok (typep :warning 'c:board-kind))
  (ng (typep :order 'c:board-kind)))

(deftest fits-p-is-plain-equality-on-every-need
  (ok (c:fits-p '() '()))
  (ok (c:fits-p '() '(:os "darwin")))
  (ok (c:fits-p '(:os "darwin") '(:os "darwin" :arch "arm64")))
  (ok (c:fits-p '(:os "darwin" :lisp "ccl") '(:lisp "ccl" :os "darwin")))
  (ng (c:fits-p '(:os "darwin") '(:os "windows")))
  (ng (c:fits-p '(:os "darwin") '()))
  (ng (c:fits-p '(:os "darwin" :lisp "ccl") '(:os "darwin")))
  (ok (c:fits-p '(:lisps ("sbcl")) '(:lisps ("sbcl"))))
  (ng (c:fits-p '(:lisp "sbcl") '(:lisps ("sbcl" "ccl")))))

(deftest needs-can-be-ranges-choices-and-lists
  (flet ((fits (needs offers) (and (c:fits-p needs offers) t)))
    (ok (fits '(:cores (:at-least 8)) '(:cores 8)))
    (ok (not (fits '(:cores (:at-least 8)) '(:cores 7.5))))
    (ok (fits '(:cores (:at-least 8 :at-most 16)) '(:cores 16)))
    (ok (not (fits '(:cores (:at-least 8 :at-most 16)) '(:cores 17))))
    (ok (not (fits '(:cores (:at-least 8)) '(:cores "many"))) "no number")
    (ok (not (fits '(:cores (:at-least 8)) '())) "not offered")
    (ok (fits '(:lisp (:one-of ("sbcl" "ccl"))) '(:lisp "ccl")))
    (ok (fits '(:lisps (:one-of ("abcl" "ccl"))) '(:lisps ("sbcl" "ccl"))) "any of several")
    (ok (not (fits '(:lisp (:one-of ("sbcl"))) '(:lisp "SBCL"))))
    (ok (fits '(:devices (:has ("metal"))) '(:devices ("cpu" "metal"))))
    (ok (fits '(:devices (:has ("metal"))) '(:devices "metal")))
    (ok (not (fits '(:devices (:has ("metal" "cuda"))) '(:devices ("cpu" "metal")))) "all of them")
    (ok (not (fits '(:devices (:has ())) '())) "has nothing, but the key is needed")))

(deftest needs-of-older-records-mean-what-they-meant
  (flet ((fits (needs offers) (and (c:fits-p needs offers) t)))
    (ok (fits '(:tags ("a" "b")) '(:tags ("a" "b"))) "a list is one value")
    (ok (not (fits '(:tags ("a")) '(:tags ("a" "b")))))
    (ok (fits '(:cores (:at-least 8)) '(:cores (:at-least 8))) "equal always fits")
    (ok (fits '(:gpu nil) '(:gpu nil)))
    (ok (not (fits '(:gpu nil) '())))
    (ok (not (fits '(:cores 8) '(:cores 8.0))))
    (ok (fits '(:x (:at-least "b")) '(:x (:at-least "b"))) "no range: a list like another")
    (ok (not (fits '(:x (:at-least 1 :colour 2)) '(:x 3))))
    (ok (not (fits '(:os "linux") '(:os "macos" :os "linux"))) "the first value of a key counts")))

(deftest unmet-needs-says-what-is-missing
  (ok (null (c:unmet-needs '() '(:os "linux"))))
  (ok (null (c:unmet-needs '(:os "linux") '(:os "linux" :cores 2))))
  (ok (equal '((:key :cores :need (:at-least 8) :offered 2) (:key :gpu :need "metal"))
             (c:unmet-needs '(:os "linux" :cores (:at-least 8) :gpu "metal")
                            '(:cores 2 :os "linux")))
      "in the order of the needs"))

(deftest choose-bid-gives-its-grounds
  (flet ((bid (lane &rest more)
           (c:data-bid (list* :lane lane :time 1 more))))
    (let ((bids (list (bid "a" :cost 3 :offers '(:os "linux"))
                      (bid "b" :cost 2 :offers '(:os "linux"))
                      (bid "c" :cost 1 :offers '(:os "windows"))
                      (bid "d" :cost 2 :offers '(:os "linux")))))
      (dolist (bids (list bids (reverse bids)))
        (multiple-value-bind (best grounds) (c:choose-bid '(:os "linux") bids :by '(:cost))
          (ok (equal "b" (c:bid-lane best)))
          (ok (equal '((:lane "a" :on :cost)
                       (:lane "c" :unmet ((:key :os :need "linux" :offered "windows")))
                       (:lane "d" :on :lane))
                     (sort grounds #'string< :key #'second))))))
    (ok (null (c:choose-bid '() '())))))

(deftest next-version-keeps-the-bump-level
  (ok (equal "0.3.2" (c:next-version "0.3.1")))
  (ok (equal "0.5.0" (c:next-version "0.4.0")))
  (ok (equal "2.0.0" (c:next-version "1.0.0")))
  (ok (equal "0.3.11" (c:next-version "0.3.10")))
  (ok (equal "1.2.4.6" (c:next-version "1.2.4.5")))
  (ok (equal "0.0.1" (c:next-version "0.0.0")))
  (ok (signals (setf *sink* (c:next-version "1.x.0")) 'type-error))
  (ok (signals (setf *sink* (c:next-version "")) 'type-error)))

(deftest version-strings-are-dot-separated-decimals
  (ok (c:version-string-p "0.4.0"))
  (ok (c:version-string-p "12"))
  (ok (typep "1.2.3.4" 'c:version-string))
  (ng (c:version-string-p "1.x.0"))
  (ng (c:version-string-p "1..0"))
  (ng (c:version-string-p ""))
  (ng (c:version-string-p 4))
  (ng (typep "v1" 'c:version-string)))

(deftest version<-is-numeric-part-by-part
  (ok (c:version< "0.9.0" "0.10.0"))
  (ok (c:version< "0.4" "0.4.1"))
  (ng (c:version< "0.4" "0.4.0"))
  (ng (c:version< "0.4.0" "0.4"))
  (ng (c:version< "1.0.0" "0.99.0"))
  (ok (signals (setf *sink* (c:version< "1.x" "1.0")) 'type-error)))

(deftest checkout-paths-ignore-trailing-slashes
  (ok (c:same-path-p "/w/r1" "/w/r1/"))
  (ok (c:same-path-p "/" "/"))
  (ng (c:same-path-p "/w/r1" "/w/r10"))
  (ok (c:path-inside-p "/w/r1/src" "/w/r1"))
  (ok (c:path-inside-p "/w/r1/" "/w/r1"))
  (ok (c:path-inside-p "/w/r1" "/"))
  (ng (c:path-inside-p "/w/r10" "/w/r1"))
  (ng (c:path-inside-p "/w" "/w/r1"))
  (ok (signals (setf *sink* (c:path-inside-p nil "/w")) 'type-error)))
