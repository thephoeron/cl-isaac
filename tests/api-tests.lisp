;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/api-tests.lisp

(in-package :cl-isaac/test)

(deftest cl-random-seed (:suite api :claim "INIT-COMMON-LISP-RANDOM-SEED returns a context of the asked-for width")
  (expect (typep (init-common-lisp-random-seed) 'isaac-ctx))
  (expect (typep (init-common-lisp-random-seed :is64 t) 'isaac64-ctx)))

(deftest cl-random-seed-follows-random-state
    (:suite api :claim "INIT-COMMON-LISP-RANDOM-SEED is decided by *RANDOM-STATE*, so it repeats when the state does")
  (let ((state (make-random-state nil)))
    (flet ((first-word (is64)
             (let ((*random-state* (make-random-state state)))
               (if is64
                   (rand64 (init-common-lisp-random-seed :is64 t))
                   (rand32 (init-common-lisp-random-seed))))))
      (expect-equal (first-word nil) (first-word nil))
      (expect-equal (first-word t) (first-word t)))))

(deftest kernel-seed (:suite api :claim "INIT-KERNEL-SEED returns a context of the asked-for width")
  (expect (typep (init-kernel-seed) 'isaac-ctx))
  (expect (typep (init-kernel-seed :is64 t) 'isaac64-ctx)))

(deftest kernel-seed-differs (:suite api :claim "Two kernel seeds give different streams")
  (expect (/= (rand32 (init-kernel-seed)) (rand32 (init-kernel-seed))))
  (expect (/= (rand64 (init-kernel-seed :is64 t)) (rand64 (init-kernel-seed :is64 t)))))

(deftest self-seed (:suite api :claim "INIT-SELF-SEED returns a context of the asked-for width")
  (expect (typep (init-self-seed :count 3) 'isaac-ctx))
  (expect (typep (init-self-seed :count 3 :is64 t) 'isaac64-ctx)))

(deftest jenkins-output-files (:suite api :claim "JENKINS-OUTPUT and JENKINS-OUTPUT-64 write two blocks in Jenkins' layout")
  (let ((p32 (merge-pathnames "cl-isaac-jenkins-32.txt" (uiop:temporary-directory)))
        (p64 (merge-pathnames "cl-isaac-jenkins-64.txt" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (jenkins-output p32)
           (jenkins-output-64 p64)
           (flet ((lines (p) (uiop:read-file-lines p)))
             ;; 512 words, 8 to a line: 64 lines of 64 hex digits, or of 128 for ISAAC-64
             (expect-equal 64 (length (lines p32)))
             (expect (every (lambda (l) (= 64 (length l))) (lines p32)))
             (expect-equal 64 (length (lines p64)))
             (expect (every (lambda (l) (= 128 (length l))) (lines p64)))))
      (uiop:delete-file-if-exists p32)
      (uiop:delete-file-if-exists p64))))

(deftest self-seed-count (:suite api :claim "INIT-SELF-SEED refuses a COUNT that isn't positive, which would leave its seed all zeros")
  (dolist (count '(0 -1 -1/2 "3"))
    (expect-signals type-error (init-self-seed :count count))
    (expect-signals type-error (init-self-seed :count count :is64 t)))
  ;; A fractional COUNT is rounded up, as before: 1/2 means one round.
  (expect (typep (init-self-seed :count 1/2) 'isaac-ctx)))
