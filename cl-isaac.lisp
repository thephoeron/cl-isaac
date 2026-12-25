;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC; Base: 10 -*- file: cl-isaac.lisp

;; Copyright (c) 2008 Doug Hoyte, HCSW
;; Copyright (c) 2014--2022, "the Phoeron" Colin J.E. Lupton
;; BSD license: you can do anything you want with it (but no warranty).

(in-package #:cl-isaac)

;; Update Seed and Output functions to handle both 32 and 64 bit ISAAC algorithms

;;; Aumasson (2006, IACR ePrint 2006/438) found sets of weak states in which
;;; the first block of output after seeding is biased, and in one of them
;;; the state can be recovered from that block.  His analysis covers only
;;; that first block, made while the registers A and B are still 0, so the
;;; seeds meant for security throw it away.  The reference seeds keep it,
;;; since they must match Jenkins' output.

(defun %discard-first-block (ctx)
  "Replace the first block of output of the newly seeded context CTX with the
next one, so that the first block is never handed out, and return CTX."
  (etypecase ctx
    (isaac-ctx (generate-next-isaac-block ctx)
               (setf (isaac-ctx-randcnt ctx) 256))
    (isaac64-ctx (generate-next-isaac64-block ctx)
                 (setf (isaac64-ctx-randcnt ctx) 256)))
  ctx)

(defun init-kernel-seed (&key (is64 nil))
  "Return a context seeded by the operating system, or signal an error.  If :is64 t, use ISAAC-64 context.

The seed comes from ProcessPrng or BCryptGenRandom on Windows, and from
getentropy or /dev/urandom elsewhere.  Signals an error if the source fails, or
if there is none that this Lisp can use, and so does INIT-SELF-SEED, which
calls it.  The first block of output after seeding is thrown away; see
%DISCARD-FIRST-BLOCK."
  (let ((ctx (if is64
                 (handler-case (make-isaac64-ctx) (error () nil))
                 (make-isaac-ctx))))
    (cond ((and is64 ctx)
           (%randomize-words (isaac64-ctx-randrsl ctx) 8)
           (%discard-first-block (scramble64 ctx)))
          (t
           (%randomize-words (isaac-ctx-randrsl ctx) 4)
           (%discard-first-block (scramble ctx))))))

(defun init-common-lisp-random-seed (&key (is64 nil))
  "Initialize random seed from CL:RANDOM.  If :is64 t, use ISAAC-64 context.

Not for cryptographic use: CL:RANDOM is not a cryptographic generator, and
on some implementations (SBCL among them) the initial *RANDOM-STATE* is the
same every time the image starts, so this seed repeats from run to run
unless *RANDOM-STATE* has been seeded first, e.g. with (MAKE-RANDOM-STATE T).
Use INIT-KERNEL-SEED or INIT-SELF-SEED where unpredictability matters."
  (let ((ctx (if is64
                 (handler-case (make-isaac64-ctx) (error () nil))
                 (make-isaac-ctx))))
    (if (and is64 ctx)
        (progn
          (loop for i from 0 below 256 do
                (setf (aref (isaac64-ctx-randrsl ctx) i)
                      (random (ash 1 64))))
          (scramble64 ctx))
        (progn
          (loop for i from 0 below 256 do
                (setf (aref (isaac-ctx-randrsl ctx) i)
                      (random (ash 1 32))))
          (scramble ctx)))))

(defun init-self-seed (&key (count 1) (is64 nil))
  "Initialize cryptographically strong self-seed starting with a kernel-seed as first round, and then performing a scramble on the bits and modular addition between the resulting values and a new kernel-seed on each additional count. :count n (default: 1), a real number, instructs the self-seed to repeat n times. If :is64 t, use ISAAC-64 context.  The first block of output after the final scramble is thrown away; see %DISCARD-FIRST-BLOCK."
  (let ((ctx (if is64
                 (handler-case (make-isaac64-ctx) (error () nil))
                 (make-isaac-ctx))))
    (cond ((and is64 ctx)
           (loop for i from 0 below count
                 when (> i 0)
                   do (loop for x from 0 below 256
                            do (progn
                                 (scramble64 ctx)
                                 (setf (aref (isaac64-ctx-randrsl ctx) x)
                                       (mod (+ (aref (isaac64-ctx-randrsl ctx) x)
                                               (rand-bits-64 (init-kernel-seed :is64 t) 64))
                                            (ash 1 64)))))
                 when (= i 0)
                   do (loop for j from 0 below 256
                            do (setf (aref (isaac64-ctx-randrsl ctx) j)
                                     (rand-bits-64 (init-kernel-seed :is64 t) 64))))
           (%discard-first-block (scramble64 ctx)))
          (ctx
           (loop for i from 0 below count
                 when (> i 0)
                   do (loop for x from 0 below 256
                            do (progn
                                 (scramble ctx)
                                 (setf (aref (isaac-ctx-randrsl ctx) x)
                                       (mod (+ (aref (isaac-ctx-randrsl ctx) x)
                                               (rand-bits (init-kernel-seed) 32))
                                            (ash 1 32)))))
                 when (= i 0)
                   do (loop for j from 0 below 256
                            do (setf (aref (isaac-ctx-randrsl ctx) j)
                                     (rand-bits (init-kernel-seed) 32))))
           (%discard-first-block (scramble ctx)))
          (t nil))))

(defun init-null-seed (&key (is64 nil))
  "Initialize null seed, useful for testing but not production.  If :is64 t, use ISAAC-64 context."
  (let ((ctx (if is64
                 (handler-case (make-isaac64-ctx) (error () nil))
                 (make-isaac-ctx))))
    (if (and is64 ctx)
        (scramble64 ctx)
        (scramble ctx))))

(defun jenkins-output (filename)
  "Output ISAAC-32 block context to FILENAME using null seed.  Output is the same as Jenkins' randvect.txt"
  (let ((ctx (init-null-seed)))
    (with-open-file (o filename :direction :output :if-exists :supersede)
      (loop for i from 0 below 2 do
        (generate-next-isaac-block ctx)
        (loop for j from 0 below 256 do
          (format o "~(~8,'0x~)" (aref (isaac-ctx-randrsl ctx) j))
          (if (= 7 (logand j 7)) (terpri o)))))))

(defun jenkins-output-64 (filename)
  "Output ISAAC-64 block context to FILENAME using null seed."
  (let ((ctx (init-null-seed :is64 t)))
    (with-open-file (o filename :direction :output :if-exists :supersede)
      (loop for i from 0 below 2 do
            (generate-next-isaac64-block ctx)
            (loop for j from 0 below 256 do
                  (format o "~(~16,'0x~)" (aref (isaac64-ctx-randrsl ctx) j))
                  (if (= 7 (logand j 7)) (terpri o)))))))

(defun test-self-seed-64 (filename)
  "Output ISAAC-64 block context to FILENAME using self-seed."
  (let ((ctx (init-self-seed :count 3 :is64 t)))
    (with-open-file (o filename :direction :output :if-exists :supersede)
      (loop for i from 0 below 2 do
            (generate-next-isaac64-block ctx)
            (loop for j from 0 below 256 do
                  (format o "~(~16,'0x~)" (aref (isaac64-ctx-randrsl ctx) j))
                  (if (= 7 (logand j 7)) (terpri o)))))))

;; EOF
