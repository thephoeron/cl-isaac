;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/known-answer-tests.lisp

(in-package :cl-isaac/test)

;;; Known answers from Bob Jenkins' reference code (public domain).
;;;
;;; tests/data/randvect.txt is https://burtleburtle.net/bob/rand/randvect.txt,
;;; fetched 2026-12-12: the output of rand.c's main(), which seeds with all
;;; zeros, calls randinit(TRUE) and prints the next two blocks, 512 words.
;;; Compiled from https://burtleburtle.net/bob/c/rand.c, rand.c prints
;;; exactly this file.

(defsuite known-answers :parent all :documentation "Output checked against Jenkins' reference.")

(defun data-file (name)
  (asdf:system-relative-pathname :cl-isaac (format nil "tests/data/~a" name)))

(defun read-hex-words (path width)
  "The hex words of WIDTH digits in the file at PATH, in order."
  (with-open-file (s path :element-type 'character)
    (loop for line = (read-line s nil) while line
          for text = (string-right-trim '(#\Return #\Space #\Tab) line)
          append (loop for i from 0 below (length text) by width
                       collect (parse-integer text :start i :end (+ i width) :radix 16)))))

(deftest isaac32-matches-randvect
    (:suite known-answers :claim "ISAAC-32 seeded with zeros gives Jenkins' randvect.txt, all 512 words")
  (let ((expected (read-hex-words (data-file "randvect.txt") 8))
        (ctx (init-null-seed)))
    (expect-equal 512 (length expected))
    (expect-equal expected
                  (loop repeat 2
                        do (generate-next-isaac-block ctx)
                        append (coerce (isaac-ctx-randrsl ctx) 'list)))))

(deftest isaac32-rand32-matches-randvect
    (:suite known-answers :claim "RAND32 hands out each randvect.txt block from its last word to its first")
  (let ((expected (read-hex-words (data-file "randvect.txt") 8))
        (ctx (init-null-seed)))
    ;; Skip the block that INIT-NULL-SEED primed, as rand.c's main() does.
    (loop repeat 256 do (rand32 ctx))
    (expect-equal (append (reverse (subseq expected 0 256))
                          (reverse (subseq expected 256)))
                  (loop repeat 512 collect (rand32 ctx)))))

;;; tests/data/isaac64-vect.txt is the output of main() in
;;; https://burtleburtle.net/bob/c/isaac64.c, fetched 2026-12-12 and compiled
;;; with gcc on x86-64 Linux: the same all-zero seed and randinit(TRUE), then
;;; two blocks of 256 64-bit words, four to a line.

(deftest isaac64-matches-reference
    (:suite known-answers :claim "ISAAC-64 seeded with zeros gives Jenkins' isaac64.c output, all 512 words")
  (let ((expected (read-hex-words (data-file "isaac64-vect.txt") 16))
        (ctx (init-null-seed :is64 t)))
    (expect-equal 512 (length expected))
    (expect-equal expected
                  (loop repeat 2
                        do (generate-next-isaac64-block ctx)
                        append (coerce (isaac64-ctx-randrsl ctx) 'list)))))

(deftest isaac64-rand64-matches-reference
    (:suite known-answers :claim "RAND64 hands out each reference block from its last word to its first")
  (let ((expected (read-hex-words (data-file "isaac64-vect.txt") 16))
        (ctx (init-null-seed :is64 t)))
    (loop repeat 256 do (rand64 ctx))
    (expect-equal (append (reverse (subseq expected 0 256))
                          (reverse (subseq expected 256)))
                  (loop repeat 512 collect (rand64 ctx)))))
