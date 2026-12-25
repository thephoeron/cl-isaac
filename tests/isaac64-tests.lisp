;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/isaac64-tests.lisp

(in-package :cl-isaac/test)

(deftest null-seed-64 (:suite isaac64 :claim "INIT-NULL-SEED returns a primed ISAAC-64 context")
  (let ((ctx (init-null-seed :is64 t)))
    (expect (typep ctx 'isaac64-ctx))
    (expect-equal 256 (isaac64-ctx-randcnt ctx))))

(deftest generate-block-64 (:suite isaac64 :claim "GENERATE-NEXT-ISAAC64-BLOCK returns NIL and fills RANDRSL with 64-bit words")
  (let ((ctx (init-null-seed :is64 t)))
    (expect (null (generate-next-isaac64-block ctx)))
    (expect (every (lambda (w) (typep w '(unsigned-byte 64))) (isaac64-ctx-randrsl ctx)))))

(deftest rand64-words (:suite isaac64 :trials 20 :claim "RAND64 returns 64-bit words, across block boundaries")
  (with-factors ((n (integers 1 1000)))
    (let ((ctx (init-null-seed :is64 t)))
      (expect (every (lambda (w) (typep w '(unsigned-byte 64)))
                     (loop repeat n collect (rand64 ctx)))))))

(deftest rand64-order (:suite isaac64 :claim "RAND64 reads RANDRSL from the top down, as Jenkins' reference isaac64 code does")
  (let* ((ctx (init-null-seed :is64 t))
         (block (copy-seq (isaac64-ctx-randrsl ctx))))
    (expect-equal (reverse (coerce block 'list))
                  (loop repeat 256 collect (rand64 ctx)))
    (let ((next (rand64 ctx)))
      (expect-equal (aref (isaac64-ctx-randrsl ctx) 255) next
                    :description "the 257th word comes from a new block"))))

(deftest rand-bits-64-width (:suite isaac64 :trials 50 :claim "RAND-BITS-64 returns an integer of at most N bits")
  (with-factors ((n (integers 0 300)))
    (let ((v (rand-bits-64 (init-null-seed :is64 t) n)))
      (expect (<= 0 v))
      (expect (<= (integer-length v) n)))))

(deftest incf-wrap64-wraps (:suite isaac64 :trials 50 :claim "INCF-WRAP64 adds modulo 2^64")
  (with-factors ((a (integers 0 +mask64+)) (b (integers 0 +mask64+)))
    (let ((x a))
      (cl-isaac::incf-wrap64 x b)
      (expect-equal (mod (+ a b) (ash 1 64)) x))))

(deftest mix64-words (:suite isaac64 :trials 20 :claim "MIX64 keeps all eight words within 64 bits")
  (with-factors ((ws (list-of (integers 0 +mask64+) :min-length 8 :max-length 8)))
    (destructuring-bind (a b c d e f g h) ws
      (mix64 a b c d e f g h)
      (expect (every (lambda (w) (typep w '(unsigned-byte 64))) (list a b c d e f g h))))))

(deftest scramble-64 (:suite isaac64 :claim "SCRAMBLE64 returns its context, primed")
  (let ((ctx (make-isaac64-ctx)))
    (expect (eq ctx (scramble64 ctx)))
    (expect-equal 256 (isaac64-ctx-randcnt ctx))))

(deftest registers-wrap-64 (:suite isaac64 :trials 20 :claim "B and C wrap at 2^64 instead of signalling a type error")
  (with-factors ((b (integers (- +mask64+ 1000) +mask64+)) (c (integers (- +mask64+ 1000) +mask64+)))
    (let ((ctx (init-null-seed :is64 t)))
      (setf (isaac64-ctx-b ctx) b (isaac64-ctx-c ctx) c)
      (expect-no-signal (generate-next-isaac64-block ctx))
      (expect (typep (isaac64-ctx-b ctx) '(unsigned-byte 64)))
      (expect-equal (mod (1+ c) (ash 1 64)) (isaac64-ctx-c ctx)))))

(deftest copy-is-independent-64 (:suite isaac64 :claim "COPY-ISAAC64-CTX makes a copy that shares no state")
  (let* ((ctx (init-null-seed :is64 t))
         (copy (copy-isaac64-ctx ctx))
         (from-ctx (loop repeat 600 collect (rand64 ctx)))
         (from-copy (loop repeat 600 collect (rand64 copy))))
    (expect-equal from-ctx from-copy)
    (expect (not (eq (isaac64-ctx-randrsl ctx) (isaac64-ctx-randrsl copy))))
    (expect (not (eq (isaac64-ctx-randmem ctx) (isaac64-ctx-randmem copy))))))
