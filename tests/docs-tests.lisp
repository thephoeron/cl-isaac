;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/docs-tests.lisp

(in-package :cl-isaac/test)

;;; The documentation can't fall behind the API: every external symbol of
;;; CL-ISAAC has an entry in docs/, and every entry has an example.
;;;
;;; An entry is a "## " or "### " heading whose section holds a "**Kind:**"
;;; line; the heading names its symbols, separated by commas. A section runs
;;; to the next heading of either level. (Whether each example gives what
;;; the page shows is checked by running each page's examples in a fresh
;;; image, which isn't a self-test.)

(defsuite docs :parent all :documentation "The API docs cover every exported symbol.")

(defun docs-heading-names (line)
  "The symbol names a \"## \" or \"### \" heading LINE lists, upcased, or
NIL when LINE isn't such a heading."
  (let ((start (cond ((and (>= (length line) 4) (string= "### " line :end2 4)) 4)
                     ((and (>= (length line) 3) (string= "## " line :end2 3)) 3))))
    (when start
      (loop for item in (uiop:split-string (subseq line start) :separator ",")
            for name = (string-trim " `" item)
            when (plusp (length name)) collect (string-upcase name)))))

(defun docs-entries ()
  "An alist of (name . has-example) for every entry in docs/*.md."
  (let ((entries '()))
    (dolist (path (uiop:directory-files (asdf:system-relative-pathname :cl-isaac "docs/") "*.md"))
      (let ((names nil) (text '()))
        (flet ((finish ()
                 (let ((body (format nil "~{~A~%~}" (reverse text))))
                   (when (search "**Kind:**" body)
                     (dolist (name names)
                       (push (cons name (and (search "```lisp" body) t)) entries))))))
          (dolist (line (uiop:read-file-lines path :external-format uiop:*utf-8-external-format*))
            (let ((heading (and (plusp (length line)) (char= #\# (char line 0))
                                (or (docs-heading-names line) :heading))))
              (cond (heading (finish)
                             (setf names (if (listp heading) heading nil) text '()))
                    (t (push line text)))))
          (finish))))
    entries))

(defun exported-names ()
  (let ((names '()))
    (do-external-symbols (s :cl-isaac) (push (symbol-name s) names))
    (sort names #'string<)))

(deftest every-export-has-an-entry
    (:suite docs :claim "every exported symbol of CL-ISAAC has an entry in docs/")
  (let ((entries (docs-entries)))
    (expect-equal '()
                  (remove-if (lambda (name) (assoc name entries :test #'string=)) (exported-names))
                  :description "exported symbols with no entry")))

(deftest every-entry-has-an-example
    (:suite docs :claim "every documented export's entry has a Lisp example")
  (let ((entries (docs-entries)))
    (expect-equal '()
                  (remove-if (lambda (name) (cdr (assoc name entries :test #'string=))) (exported-names))
                  :description "exported symbols whose entry has no example")))
