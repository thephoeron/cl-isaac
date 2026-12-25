;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/test-suite.lisp

(in-package :cl-isaac/test)

;;; The cl-falsify suites for CL-ISAAC.  Run them with
;;; (asdf:test-system :cl-isaac), or (cl-falsify:run 'cl-isaac/test:all).

(defsuite all :documentation "Every test of CL-ISAAC.")
(defsuite isaac32 :parent all :documentation "The ISAAC-32 generator.")
(defsuite isaac64 :parent all :documentation "The ISAAC-64 generator.")
(defsuite api :parent all :documentation "Seeding and output functions.")

(defparameter +mask32+ #xFFFFFFFF)
(defparameter +mask64+ #xFFFFFFFFFFFFFFFF)

(defun windows-p ()
  "True on Windows, whose random sources differ from other systems'."
  #+(or windows win32 mswindows) t
  #-(or windows win32 mswindows) nil)
