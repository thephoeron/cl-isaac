;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/weak-state-tests.lisp

;;;; Tests that the secure seeds never hand out the first block of output,
;;;; the only output that Aumasson (2006) shows his weak states bias.
;;;; Author: Claude (Anthropic).  Maintainer: "the Phoeron" Colin J.E. Lupton.

(in-package :cl-isaac/test)

(defsuite weak-states :parent all
  :documentation "The secure seeds skip the first block of output.")

(defun words (ctx count is64)
  "The next COUNT words from CTX."
  (loop repeat count collect (if is64 (rand64 ctx) (rand32 ctx))))

(defun null-seed-after-first-block (is64)
  "A null-seeded context whose first block has been drawn."
  (let ((ctx (init-null-seed :is64 is64)))
    (words ctx 256 is64)
    ctx))

(defun without-planted-device ()
  "The reason to skip a test that seeds from a planted device, or NIL."
  (and (windows-p) "Windows never reads a device file."))

(deftest discard-first-block (:suite weak-states
                              :claim "%DISCARD-FIRST-BLOCK hands out the second block first, and returns its context")
  (dolist (is64 '(nil t))
    (let* ((ctx (init-null-seed :is64 is64))
           (result (cl-isaac::%discard-first-block ctx)))
      (expect (eq ctx result))
      ;; 600 words cross into the third block too.
      (expect-equal (words (null-seed-after-first-block is64) 600 is64)
                    (words ctx 600 is64)))))

(deftest reference-seeds-keep-first-block (:suite weak-states
                                           :claim "The null seed still starts with the first block, Jenkins' reference output")
  (expect-equal #x182600F3 (rand32 (init-null-seed)))
  (expect-equal #x9D39247E33776D41 (rand64 (init-null-seed :is64 t))))

(deftest kernel-seed-skips-first-block (:suite weak-states :skip (without-planted-device)
                                        :claim "A kernel seed of all zeros hands out the null seed's second block first")
  (call-with-planted-device
   (lambda ()
     (dolist (is64 '(nil t))
       (expect-equal (words (null-seed-after-first-block is64) 600 is64)
                     (words (init-kernel-seed :is64 is64) 600 is64))))))

(deftest self-seed-skips-first-block (:suite weak-states :skip (without-planted-device)
                                      :claim "A self seed hands out the second block after its final scramble first")
  (call-with-planted-device
   (lambda ()
     ;; From all zeros, every kernel seed gives the same first word, so
     ;; with a COUNT of 1 the self seed's seed is 256 copies of it.
     (dolist (is64 '(nil t))
       (let* ((word (first (words (null-seed-after-first-block is64) 1 is64)))
              (expected (if is64 (make-isaac64-ctx) (make-isaac-ctx))))
         (fill (if is64 (isaac64-ctx-randrsl expected) (isaac-ctx-randrsl expected)) word)
         (if is64 (scramble64 expected) (scramble expected))
         (words expected 256 is64)
         (expect-equal (words expected 600 is64)
                       (words (init-self-seed :is64 is64) 600 is64)))))))
