;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC; Base: 10 -*- file: isaac-64.lisp

;; Copyright (c) 2008 Doug Hoyte, HCSW
;; Copyright (c) 2014-2026, the CL-ISAAC Authors
;; BSD license: you can do anything you want with it (but no warranty).

(in-package #:cl-isaac)

;; Checked against Bob Jenkins' reference isaac64.c (https://burtleburtle.net/bob/c/isaac64.c).

(defstruct (isaac64-ctx (:copier nil))
  (randcnt 0 :type (unsigned-byte 64))
  (randrsl (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
           :type (simple-array (unsigned-byte 64) (256)))
  (randmem (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
           :type (simple-array (unsigned-byte 64) (256)))
  (a 0 :type (unsigned-byte 64))
  (b 0 :type (unsigned-byte 64))
  (c 0 :type (unsigned-byte 64)))

(defun copy-isaac64-ctx (ctx)
  "Return a copy of the ISAAC-64 context CTX that shares no state with it.
The copier DEFSTRUCT would make is shallow, so the copy and CTX would share
their RANDRSL and RANDMEM arrays and disturb each other's output."
  (let ((new (copy-structure ctx)))
    (setf (isaac64-ctx-randrsl new) (copy-seq (isaac64-ctx-randrsl ctx))
          (isaac64-ctx-randmem new) (copy-seq (isaac64-ctx-randmem ctx)))
    new))

(deftype %word64 ()
  "A 64-bit ISAAC-64 word."
  '(unsigned-byte 64))

(deftype %block64 ()
  "A block of 256 ISAAC-64 words, as in RANDRSL and RANDMEM."
  '(simple-array (unsigned-byte 64) (256)))

(defun generate-next-isaac64-block (ctx)
  "Fill the RANDRSL of the ISAAC-64 context CTX with its next block of 256
words, as Jenkins' isaac64() in isaac64.c does, and return NIL.  RANDCNT is
not changed."
  (declare (type isaac64-ctx ctx)
           (optimize (speed 3)))
  (let* ((mem (isaac64-ctx-randmem ctx))
         (rsl (isaac64-ctx-randrsl ctx))
         (a (isaac64-ctx-a ctx))
         ;; C and B are 64-bit registers that wrap, as in isaac64.c (++cc; bb += cc).
         (c (logand #xFFFFFFFFFFFFFFFF (1+ (isaac64-ctx-c ctx))))
         (b (logand #xFFFFFFFFFFFFFFFF (+ (isaac64-ctx-b ctx) c))))
    (declare (type %block64 mem rsl)
             (type %word64 a b c))
    ;; One step of isaac64.c's rngstep, for the word at index I.  MIX is
    ;; how A is mixed with itself: step 0 is ~(a ^ (a << 21)), and the NOT
    ;; matters.  ind() indexes 8-byte words, so the table lookups shift by
    ;; 3 and 11, not by 2 and 10 as in ISAAC-32.
    (macrolet ((isaac64-step (i mix)
                 `(let ((x (aref mem ,i)))
                    (declare (type %word64 x))
                    (setf a (logand #xFFFFFFFFFFFFFFFF
                                    (+ ,mix (aref mem (logand (+ ,i 128) #xFF)))))
                    (let ((y (logand #xFFFFFFFFFFFFFFFF
                                     (+ (aref mem (logand (ash x -3) #xFF)) a b))))
                      (declare (type %word64 y))
                      (setf (aref mem ,i) y
                            b (logand #xFFFFFFFFFFFFFFFF
                                      (+ (aref mem (logand (ash y -11) #xFF)) x))
                            (aref rsl ,i) b)))))
      (loop for i of-type (integer 0 256) from 0 below 256 by 4
            do (isaac64-step (logand i #xFF)
                             (logxor a (logand #xFFFFFFFFFFFFFFFF (ash a 21)) #xFFFFFFFFFFFFFFFF))
               (isaac64-step (logand (+ i 1) #xFF) (logxor a (ash a -5)))
               (isaac64-step (logand (+ i 2) #xFF)
                             (logxor a (logand #xFFFFFFFFFFFFFFFF (ash a 12))))
               (isaac64-step (logand (+ i 3) #xFF) (logxor a (ash a -33)))))
    (setf (isaac64-ctx-a ctx) a
          (isaac64-ctx-b ctx) b
          (isaac64-ctx-c ctx) c)
    nil))

(defun rand64 (ctx)
  "Return the next 64-bit word from the ISAAC-64 context CTX.  Words come
from RANDRSL from the top down, and a new block is generated when it runs
out."
  (declare (type isaac64-ctx ctx)
           (optimize (speed 3)))
  (let ((count (isaac64-ctx-randcnt ctx)))
    (cond ((zerop count)
           (generate-next-isaac64-block ctx)
           (setf (isaac64-ctx-randcnt ctx) 255)
           (aref (isaac64-ctx-randrsl ctx) 255))
          (t
           (setf (isaac64-ctx-randcnt ctx) (1- count))
           (aref (isaac64-ctx-randrsl ctx) (1- count))))))

(defun rand-bits-64 (ctx n)
  "Return a random integer of at most N bits from the ISAAC-64 context CTX,
built from as many 64-bit words as it needs.  Returns 0 when N is 0 or less."
  (let ((v 0))
    (loop while (> n 0) do
      (setq v (logior (ash v (min n 64))
                      (logand (1- (ash 1 (min n 64)))
                              (rand64 ctx))))
      (decf n (min n 64)))
    v))

(defmacro incf-wrap64 (a b)
  "Add B to the place A, modulo 2^64."
  `(setf ,a (logand #xFFFFFFFFFFFFFFFF (+ ,a ,b))))

(defmacro decf-wrap64 (a b)
  "Subtract B from the place A, modulo 2^64."
  `(setf ,a (logand #xFFFFFFFFFFFFFFFF (- ,a ,b))))

(defmacro mix64 (a b c d e f g h)
  "Mix the eight 64-bit places A to H, as the mix() macro in Jenkins'
isaac64.c does when seeding."
  `(progn
     (decf-wrap64 ,a ,e) (setf ,f (logxor ,f (logand #xFFFFFFFFFFFFFFFF (ash ,h -9)))) (incf-wrap64 ,h ,a)
     (decf-wrap64 ,b ,f) (setf ,g (logxor ,g (logand #xFFFFFFFFFFFFFFFF (ash ,a 9)))) (incf-wrap64 ,a ,b)
     (decf-wrap64 ,c ,g) (setf ,h (logxor ,h (logand #xFFFFFFFFFFFFFFFF (ash ,b -23)))) (incf-wrap64 ,b ,c)
     (decf-wrap64 ,d ,h) (setf ,a (logxor ,a (logand #xFFFFFFFFFFFFFFFF (ash ,c 15)))) (incf-wrap64 ,c ,d)
     (decf-wrap64 ,e ,a) (setf ,b (logxor ,b (logand #xFFFFFFFFFFFFFFFF (ash ,d -14)))) (incf-wrap64 ,d ,e)
     (decf-wrap64 ,f ,b) (setf ,c (logxor ,c (logand #xFFFFFFFFFFFFFFFF (ash ,e 20)))) (incf-wrap64 ,e ,f)
     (decf-wrap64 ,g ,c) (setf ,d (logxor ,d (logand #xFFFFFFFFFFFFFFFF (ash ,f -17)))) (incf-wrap64 ,f ,g)
     (decf-wrap64 ,h ,d) (setf ,e (logxor ,e (logand #xFFFFFFFFFFFFFFFF (ash ,g 14)))) (incf-wrap64 ,g ,h)))

(defun scramble64 (ctx)
  "Seed the ISAAC-64 context CTX from the words in its RANDRSL, as Jenkins'
randinit(TRUE) in isaac64.c does, generate its first block, set RANDCNT to
256 and return CTX."
  (declare (type isaac64-ctx ctx)
           (optimize (speed 3)))
  (let ((rsl (isaac64-ctx-randrsl ctx))
        (mem (isaac64-ctx-randmem ctx))
        ;; The golden ratio
        (a #x9e3779b97f4a7c13) (b #x9e3779b97f4a7c13)
        (c #x9e3779b97f4a7c13) (d #x9e3779b97f4a7c13)
        (e #x9e3779b97f4a7c13) (f #x9e3779b97f4a7c13)
        (g #x9e3779b97f4a7c13) (h #x9e3779b97f4a7c13))
    (declare (type %block64 rsl mem)
             (type %word64 a b c d e f g h))
    (loop repeat 4 do (mix64 a b c d e f g h))
    ;; Each pass adds the words of FROM to A to H, mixes them, and stores
    ;; them in RANDMEM: first from the seed, then from RANDMEM itself.
    (macrolet ((pass (from)
                 `(loop for i of-type (integer 0 256) from 0 below 256 by 8
                        do (incf-wrap64 a (aref ,from (logand i #xFF)))
                           (incf-wrap64 b (aref ,from (logand (+ i 1) #xFF)))
                           (incf-wrap64 c (aref ,from (logand (+ i 2) #xFF)))
                           (incf-wrap64 d (aref ,from (logand (+ i 3) #xFF)))
                           (incf-wrap64 e (aref ,from (logand (+ i 4) #xFF)))
                           (incf-wrap64 f (aref ,from (logand (+ i 5) #xFF)))
                           (incf-wrap64 g (aref ,from (logand (+ i 6) #xFF)))
                           (incf-wrap64 h (aref ,from (logand (+ i 7) #xFF)))
                           (mix64 a b c d e f g h)
                           (setf (aref mem (logand i #xFF)) a
                                 (aref mem (logand (+ i 1) #xFF)) b
                                 (aref mem (logand (+ i 2) #xFF)) c
                                 (aref mem (logand (+ i 3) #xFF)) d
                                 (aref mem (logand (+ i 4) #xFF)) e
                                 (aref mem (logand (+ i 5) #xFF)) f
                                 (aref mem (logand (+ i 6) #xFF)) g
                                 (aref mem (logand (+ i 7) #xFF)) h))))
      (pass rsl)
      (pass mem))
    (generate-next-isaac64-block ctx)
    (setf (isaac64-ctx-randcnt ctx) 256)
    ctx))

;; EOF
