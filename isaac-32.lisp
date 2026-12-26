;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC; Base: 10 -*- file: isaac-32.lisp

;; Copyright (c) 2008 Doug Hoyte, HCSW
;; Copyright (c) 2014--2026, the CL-ISAAC Authors
;; BSD license: you can do anything you want with it (but no warranty).

(in-package #:cl-isaac)

(defstruct (isaac-ctx (:copier nil))
  (randcnt 0 :type (unsigned-byte 32))
  (randrsl (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (256)))
  (randmem (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (256)))
  (a 0 :type (unsigned-byte 32))
  (b 0 :type (unsigned-byte 32))
  (c 0 :type (unsigned-byte 32)))

(defun copy-isaac-ctx (ctx)
  "Return a copy of the ISAAC context CTX that shares no state with it.
The copier DEFSTRUCT would make is shallow, so the copy and CTX would share
their RANDRSL and RANDMEM arrays and disturb each other's output."
  (let ((new (copy-structure ctx)))
    (setf (isaac-ctx-randrsl new) (copy-seq (isaac-ctx-randrsl ctx))
          (isaac-ctx-randmem new) (copy-seq (isaac-ctx-randmem ctx)))
    new))

(deftype %word32 ()
  "A 32-bit ISAAC-32 word."
  '(unsigned-byte 32))

(deftype %block32 ()
  "A block of 256 ISAAC-32 words, as in RANDRSL and RANDMEM."
  '(simple-array (unsigned-byte 32) (256)))

(defun generate-next-isaac-block (ctx)
  "Fill the RANDRSL of the ISAAC-32 context CTX with its next block of 256
words, as Jenkins' isaac() in rand.c does, and return NIL.  RANDCNT is not
changed."
  (declare (type isaac-ctx ctx)
           (optimize (speed 3)))
  (let* ((mem (isaac-ctx-randmem ctx))
         (rsl (isaac-ctx-randrsl ctx))
         (a (isaac-ctx-a ctx))
         ;; C and B are 32-bit registers that wrap, as in rand.c (++cc; bb += cc).
         (c (logand #xFFFFFFFF (1+ (isaac-ctx-c ctx))))
         (b (logand #xFFFFFFFF (+ (isaac-ctx-b ctx) c))))
    (declare (type %block32 mem rsl)
             (type %word32 a b c))
    ;; One step of rand.c's rngstep, for the word at index I.
    (macrolet ((isaac-step (i shift)
                 `(let ((x (aref mem ,i)))
                    (declare (type %word32 x))
                    (setf a (logand #xFFFFFFFF
                                    (+ (logxor a (logand #xFFFFFFFF (ash a ,shift)))
                                       (aref mem (logand (+ ,i 128) #xFF)))))
                    (let ((y (logand #xFFFFFFFF
                                     (+ (aref mem (logand (ash x -2) #xFF)) a b))))
                      (declare (type %word32 y))
                      (setf (aref mem ,i) y
                            b (logand #xFFFFFFFF
                                      (+ (aref mem (logand (ash y -10) #xFF)) x))
                            (aref rsl ,i) b)))))
      (loop for i of-type (integer 0 256) from 0 below 256 by 4
            do (isaac-step (logand i #xFF) 13)
               (isaac-step (logand (+ i 1) #xFF) -6)
               (isaac-step (logand (+ i 2) #xFF) 2)
               (isaac-step (logand (+ i 3) #xFF) -16)))
    (setf (isaac-ctx-a ctx) a
          (isaac-ctx-b ctx) b
          (isaac-ctx-c ctx) c)
    nil))

(defun rand32 (ctx)
  "Return the next 32-bit word from the ISAAC-32 context CTX.  Words come
from RANDRSL from the top down, and a new block is generated when it runs
out."
  (declare (type isaac-ctx ctx)
           (optimize (speed 3)))
  (let ((count (isaac-ctx-randcnt ctx)))
    (cond ((zerop count)
           (generate-next-isaac-block ctx)
           (setf (isaac-ctx-randcnt ctx) 255)
           (aref (isaac-ctx-randrsl ctx) 255))
          (t
           (setf (isaac-ctx-randcnt ctx) (1- count))
           (aref (isaac-ctx-randrsl ctx) (1- count))))))

(defun rand-bits (ctx n)
  "Return a random integer of at most N bits from the ISAAC-32 context CTX,
built from as many 32-bit words as it needs.  Returns 0 when N is 0 or less."
  (let ((v 0))
    (loop while (> n 0) do
      (setq v (logior (ash v (min n 32))
                      (logand (1- (ash 1 (min n 32)))
                              (rand32 ctx))))
      (decf n (min n 32)))
    v))

(defmacro incf-wrap32 (a b)
  "Add B to the place A, modulo 2^32."
  `(setf ,a (logand #xFFFFFFFF (+ ,a ,b))))

(defmacro mix (a b c d e f g h)
  "Mix the eight 32-bit places A to H, as the mix() macro in Jenkins' rand.c
does when seeding."
  `(progn
     (setf ,a (logxor ,a (logand #xFFFFFFFF (ash ,b 11)))) (incf-wrap32 ,d ,a) (incf-wrap32 ,b ,c)
     (setf ,b (logxor ,b (logand #xFFFFFFFF (ash ,c -2)))) (incf-wrap32 ,e ,b) (incf-wrap32 ,c ,d)
     (setf ,c (logxor ,c (logand #xFFFFFFFF (ash ,d 8)))) (incf-wrap32 ,f ,c) (incf-wrap32 ,d ,e)
     (setf ,d (logxor ,d (logand #xFFFFFFFF (ash ,e -16)))) (incf-wrap32 ,g ,d) (incf-wrap32 ,e ,f)
     (setf ,e (logxor ,e (logand #xFFFFFFFF (ash ,f 10)))) (incf-wrap32 ,h ,e) (incf-wrap32 ,f ,g)
     (setf ,f (logxor ,f (logand #xFFFFFFFF (ash ,g -4)))) (incf-wrap32 ,a ,f) (incf-wrap32 ,g ,h)
     (setf ,g (logxor ,g (logand #xFFFFFFFF (ash ,h 8)))) (incf-wrap32 ,b ,g) (incf-wrap32 ,h ,a)
     (setf ,h (logxor ,h (logand #xFFFFFFFF (ash ,a -9)))) (incf-wrap32 ,c ,h) (incf-wrap32 ,a ,b)))

(defun scramble (ctx)
  "Seed the ISAAC-32 context CTX from the words in its RANDRSL, as Jenkins'
randinit(ctx, TRUE) does, generate its first block, set RANDCNT to 256 and
return CTX."
  (declare (type isaac-ctx ctx)
           (optimize (speed 3)))
  (let ((rsl (isaac-ctx-randrsl ctx))
        (mem (isaac-ctx-randmem ctx))
        ;; The golden ratio
        (a #x9e3779b9) (b #x9e3779b9) (c #x9e3779b9) (d #x9e3779b9)
        (e #x9e3779b9) (f #x9e3779b9) (g #x9e3779b9) (h #x9e3779b9))
    (declare (type %block32 rsl mem)
             (type %word32 a b c d e f g h))
    (loop repeat 4 do (mix a b c d e f g h))
    ;; Each pass adds the words of FROM to A to H, mixes them, and stores
    ;; them in RANDMEM: first from the seed, then from RANDMEM itself.
    (macrolet ((pass (from)
                 `(loop for i of-type (integer 0 256) from 0 below 256 by 8
                        do (incf-wrap32 a (aref ,from (logand i #xFF)))
                           (incf-wrap32 b (aref ,from (logand (+ i 1) #xFF)))
                           (incf-wrap32 c (aref ,from (logand (+ i 2) #xFF)))
                           (incf-wrap32 d (aref ,from (logand (+ i 3) #xFF)))
                           (incf-wrap32 e (aref ,from (logand (+ i 4) #xFF)))
                           (incf-wrap32 f (aref ,from (logand (+ i 5) #xFF)))
                           (incf-wrap32 g (aref ,from (logand (+ i 6) #xFF)))
                           (incf-wrap32 h (aref ,from (logand (+ i 7) #xFF)))
                           (mix a b c d e f g h)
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
    (generate-next-isaac-block ctx)
    (setf (isaac-ctx-randcnt ctx) 256)
    ctx))

;; EOF
