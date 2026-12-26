;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/BENCHMARK; Base: 10 -*- file: benchmark/benchmark.lisp

;; Copyright (c) 2026, the CL-ISAAC Authors
;; BSD license: you can do anything you want with it (but no warranty).

;;; Measures how fast CL-ISAAC generates words: whole blocks from
;;; GENERATE-NEXT-ISAAC-BLOCK and GENERATE-NEXT-ISAAC64-BLOCK, and single
;;; words from RAND32 and RAND64. Each figure is the best of three runs.
;;;
;;; Run it from the repository's root directory, for example:
;;;
;;;   sbcl --non-interactive --load benchmark/benchmark.lisp
;;;
;;; The environment variable BLOCKS sets how many 256-word blocks each run
;;; makes (default 400000).

(require "asdf")

(asdf:load-asd (merge-pathnames "../cl-isaac.asd" *load-truename*))
(asdf:load-system "cl-isaac")

(defpackage #:cl-isaac/benchmark
  (:use #:common-lisp)
  (:documentation "Measures how fast CL-ISAAC generates words."))

(in-package #:cl-isaac/benchmark)

(defun best-seconds (function)
  "Return the fewest seconds that calling FUNCTION took over three calls."
  (loop repeat 3
        minimize (let ((start (get-internal-real-time)))
                   (funcall function)
                   (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second 1.0d0))))

(defun block-rate (generate ctx blocks)
  "Return millions of words a second for BLOCKS calls of GENERATE on CTX."
  (/ (* blocks 256)
     (best-seconds (lambda () (dotimes (i blocks) (funcall generate ctx))))
     1d6))

(defun word-rate (rand ctx words)
  "Return millions of calls a second for WORDS calls of RAND on CTX."
  (/ words
     (best-seconds (lambda () (dotimes (i words) (funcall rand ctx))))
     1d6))

(defun run (&optional (blocks (parse-integer (or (uiop:getenv "BLOCKS") "400000"))))
  "Print CL-ISAAC's speed in millions of words a second, making BLOCKS
256-word blocks in each run."
  (format t "~&~A ~A, ~A ~A~%"
          (lisp-implementation-type) (lisp-implementation-version)
          (software-type) (machine-type))
  (format t "ISAAC-32 blocks: ~,1F million words/s~%"
          (block-rate #'isaac:generate-next-isaac-block
                      (isaac:init-null-seed) blocks))
  (format t "ISAAC-64 blocks: ~,1F million words/s~%"
          (block-rate #'isaac:generate-next-isaac64-block
                      (isaac:init-null-seed :is64 t) blocks))
  (format t "RAND32: ~,1F million calls/s~%"
          (word-rate #'isaac:rand32 (isaac:init-null-seed) (* blocks 256)))
  (format t "RAND64: ~,1F million calls/s~%"
          (word-rate #'isaac:rand64 (isaac:init-null-seed :is64 t) (* blocks 256))))

(run)
(uiop:quit 0)
