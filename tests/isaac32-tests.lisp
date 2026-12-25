;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/isaac32-tests.lisp

(in-package :cl-isaac/test)

(deftest null-seed-32 (:suite isaac32 :claim "INIT-NULL-SEED returns a primed ISAAC-32 context")
  (let ((ctx (init-null-seed)))
    (expect (typep ctx 'isaac-ctx))
    (expect-equal 256 (isaac-ctx-randcnt ctx))))

(deftest generate-block-32 (:suite isaac32 :claim "GENERATE-NEXT-ISAAC-BLOCK returns NIL and fills RANDRSL with 32-bit words")
  (let ((ctx (init-null-seed)))
    (expect (null (generate-next-isaac-block ctx)))
    (expect (every (lambda (w) (typep w '(unsigned-byte 32))) (isaac-ctx-randrsl ctx)))))

(deftest rand32-words (:suite isaac32 :trials 20 :claim "RAND32 returns 32-bit words, across block boundaries")
  (with-factors ((n (integers 1 1000)))
    (let ((ctx (init-null-seed)))
      (expect (every (lambda (w) (typep w '(unsigned-byte 32)))
                     (loop repeat n collect (rand32 ctx)))))))

(deftest rand32-order (:suite isaac32 :claim "RAND32 reads RANDRSL from the top down, as Jenkins' rand() macro does")
  (let* ((ctx (init-null-seed))
         (block (copy-seq (isaac-ctx-randrsl ctx))))
    (expect-equal (reverse (coerce block 'list))
                  (loop repeat 256 collect (rand32 ctx)))
    (let ((next (rand32 ctx)))
      (expect-equal (aref (isaac-ctx-randrsl ctx) 255) next
                    :description "the 257th word comes from a new block"))))

(deftest rand-bits-width (:suite isaac32 :trials 50 :claim "RAND-BITS returns an integer of at most N bits")
  (with-factors ((n (integers 0 300)))
    (let ((v (rand-bits (init-null-seed) n)))
      (expect (<= 0 v))
      (expect (<= (integer-length v) n)))))

(deftest incf-wrap32-wraps (:suite isaac32 :trials 50 :claim "INCF-WRAP32 adds modulo 2^32")
  (with-factors ((a (integers 0 +mask32+)) (b (integers 0 +mask32+)))
    (let ((x a))
      (cl-isaac::incf-wrap32 x b)
      (expect-equal (mod (+ a b) (ash 1 32)) x))))

(deftest mix-words (:suite isaac32 :trials 20 :claim "MIX keeps all eight words within 32 bits")
  (with-factors ((ws (list-of (integers 0 +mask32+) :min-length 8 :max-length 8)))
    (destructuring-bind (a b c d e f g h) ws
      (mix a b c d e f g h)
      (expect (every (lambda (w) (typep w '(unsigned-byte 32))) (list a b c d e f g h))))))

(deftest scramble-32 (:suite isaac32 :claim "SCRAMBLE returns its context, primed")
  (let ((ctx (make-isaac-ctx)))
    (expect (eq ctx (scramble ctx)))
    (expect-equal 256 (isaac-ctx-randcnt ctx))))

(deftest registers-wrap-32 (:suite isaac32 :trials 20 :claim "B and C wrap at 2^32 instead of signalling a type error")
  (with-factors ((b (integers (- +mask32+ 1000) +mask32+)) (c (integers (- +mask32+ 1000) +mask32+)))
    (let ((ctx (init-null-seed)))
      (setf (isaac-ctx-b ctx) b (isaac-ctx-c ctx) c)
      (expect-no-signal (generate-next-isaac-block ctx))
      (expect (typep (isaac-ctx-b ctx) '(unsigned-byte 32)))
      (expect-equal (mod (1+ c) (ash 1 32)) (isaac-ctx-c ctx)))))

(deftest copy-is-independent-32 (:suite isaac32 :claim "COPY-ISAAC-CTX makes a copy that shares no state")
  (let* ((ctx (init-null-seed))
         (copy (copy-isaac-ctx ctx))
         (from-ctx (loop repeat 600 collect (rand32 ctx)))
         (from-copy (loop repeat 600 collect (rand32 copy))))
    (expect-equal from-ctx from-copy)
    (expect (not (eq (isaac-ctx-randrsl ctx) (isaac-ctx-randrsl copy))))
    (expect (not (eq (isaac-ctx-randmem ctx) (isaac-ctx-randmem copy))))))
