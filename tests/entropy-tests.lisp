;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC/TEST; Base: 10 -*- file: tests/entropy-tests.lisp

;;;; Tests of the operating system's random sources in entropy.lisp.
;;;; Author: Claude (Anthropic).  Maintainer: "the Phoeron" Colin J.E. Lupton.

(in-package :cl-isaac/test)

(defsuite entropy :parent all :documentation "Random octets from the operating system.")

(defun without-foreign-calls ()
  "The reason to skip a test of foreign calls on this Lisp, or NIL."
  #+(or sbcl ccl lispworks) nil
  #-(or sbcl ccl lispworks) "CL-ISAAC makes no foreign calls on this Lisp.")

(defun without-windows-calls ()
  "The reason to skip a test of Windows' random functions, or NIL."
  (if (windows-p) (without-foreign-calls) "Only Windows has these functions."))

(defun without-getentropy ()
  "The reason to skip a test of getentropy, or NIL."
  (cond ((windows-p) "Windows has no getentropy.")
        ((without-foreign-calls))
        ((not (cl-isaac::%symbol-address "getentropy")) "This C library has no getentropy.")))

(defun filled-p (octets)
  "True if every whole run of 256 OCTETS looks random: over 100 distinct values.
The expected number is about 162, and random octets fall to 100 with a
chance far below 1 in 10^20."
  (loop for start from 0 to (- (length octets) 256) by 256
        always (< 100 (length (remove-duplicates (subseq octets start (+ start 256)))))))

(defun fill-from (source count)
  "COUNT octets from SOURCE alone, or NIL if it is absent."
  (cl-isaac::%fill-from-source source (cl-isaac::%make-octets count)))

(defun call-with-planted-device (function)
  "Call FUNCTION with a file of zeros in place of the random device and no
random functions to find, then delete the file."
  (let ((path (merge-pathnames "cl-isaac-planted-device.bin" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
             (write-sequence (cl-isaac::%make-octets 2048) out))
           (let ((cl-isaac::*random-device* path)
                 (cl-isaac::*unix-random-sources* '())
                 (cl-isaac::*windows-random-sources* '()))
             (funcall function)))
      (uiop:delete-file-if-exists path))))

(deftest random-octets (:suite entropy :claim "%RANDOM-OCTETS fills all of any number of octets")
  (dolist (count '(0 1 255 256 257 1024 2048))
    (expect-equal count (length (cl-isaac::%random-octets count))))
  (expect (filled-p (cl-isaac::%random-octets 2048))))

(deftest randomize-words (:suite entropy :claim "%RANDOMIZE-WORDS sets every bit position of its words")
  (loop for (width mask) in (list (list 4 +mask32+) (list 8 +mask64+))
        for words = (make-array 256 :element-type (list 'unsigned-byte (* 8 width))
                                    :initial-element 0)
        do (expect-equal mask (reduce #'logior (cl-isaac::%randomize-words words width)))
           (expect-equal 0 (reduce #'logand words))))

(deftest getentropy (:suite entropy :skip (without-getentropy)
                     :claim "getentropy fills the octets, past its limit of 256 for one call")
  (expect (filled-p (fill-from '(:getentropy "getentropy") 2048))))

(deftest getentropy-failure (:suite entropy :skip (without-getentropy)
                             :claim "A request that getentropy refuses is a failure, not an absence")
  (expect-equal :failed
                (cl-isaac::%call-random-source :getentropy
                                               (cl-isaac::%symbol-address "getentropy")
                                               (cl-isaac::%make-octets 257))))

(deftest process-prng (:suite entropy :skip (without-windows-calls)
                       :claim "ProcessPrng fills the octets")
  (expect (filled-p (fill-from (first cl-isaac::*windows-random-sources*) 2048))))

(deftest bcrypt-gen-random (:suite entropy :skip (without-windows-calls)
                            :claim "BCryptGenRandom fills the octets")
  (expect (filled-p (fill-from (second cl-isaac::*windows-random-sources*) 2048))))

(deftest process-prng-missing (:suite entropy :skip (without-windows-calls)
                               :claim "BCryptGenRandom is used where ProcessPrng or its library is missing")
  (dolist (missing '((:process-prng "NoSuchFunction" "bcryptprimitives.dll")
                     (:process-prng "ProcessPrng" "no-such-library.dll")))
    (expect (null (fill-from missing 256)))
    (let ((cl-isaac::*windows-random-sources*
            (list missing (second cl-isaac::*windows-random-sources*))))
      (expect (filled-p (cl-isaac::%random-octets 2048))))))

(deftest windows-libraries (:suite entropy :skip (without-windows-calls)
                            :claim "The Windows libraries are loaded from the system directory")
  (let ((directory (map 'string #'code-char (cl-isaac::%windows-system-directory))))
    (expect (search "system32" (string-downcase directory)))
    (expect (uiop:directory-exists-p (uiop:ensure-directory-pathname directory)))))

(deftest failure-is-not-hidden (:suite entropy :skip (without-foreign-calls)
                                :claim "A source that is there but fails signals an error; the next is not tried")
  ;; Each function works, but its result means failure for the kind given.
  (let ((cl-isaac::*unix-random-sources* '((:process-prng "getentropy")))
        (cl-isaac::*windows-random-sources*
          '((:getentropy "ProcessPrng" "bcryptprimitives.dll")
            (:bcrypt-gen-random "BCryptGenRandom" "bcrypt.dll"))))
    (unless (or (windows-p) (null (without-getentropy)))
      (skip-trial "This C library has no getentropy."))
    (expect-signals error (init-kernel-seed))
    (expect-signals error (init-kernel-seed :is64 t))))

(deftest source-outcomes (:suite entropy :claim "Each function's result is read by its own convention")
  (flet ((outcome (kind result &optional (errno 0))
           (cl-isaac::%random-source-outcome kind result errno)))
    (expect-equal :filled (outcome :getentropy 0))
    (expect-equal :failed (outcome :getentropy #xFFFFFFFF 5))
    ;; ENOSYS, from a Linux kernel older than getrandom
    (expect-equal (if (member :linux *features*) :absent :failed)
                  (outcome :getentropy #xFFFFFFFF 38))
    (expect-equal :filled (outcome :process-prng 1))
    (expect-equal :failed (outcome :process-prng 0))
    (expect-equal :filled (outcome :bcrypt-gen-random 0))
    (expect-equal :failed (outcome :bcrypt-gen-random #xC000000D))))

(deftest device-fallback (:suite entropy :skip (and (windows-p) "Windows has no random device.")
                          :claim "The device is read where there is no random function")
  (let ((cl-isaac::*unix-random-sources* '((:getentropy "no_such_function"))))
    (expect (filled-p (cl-isaac::%random-octets 2048)))
    (expect (typep (init-kernel-seed) 'isaac-ctx))
    (let ((cl-isaac::*random-device* "/no/such/device"))
      (expect-signals error (init-kernel-seed)))))

(deftest planted-device (:suite entropy :claim "A file in the device's place is never read on Windows")
  (call-with-planted-device
   (lambda ()
     (flet ((zero-seed-p ()
              ;; The kernel seed skips its first block; see weak-state-tests.lisp.
              (= (rand32 (cl-isaac::%discard-first-block (init-null-seed)))
                 (rand32 (init-kernel-seed)))))
       (cond ((not (windows-p))
              ;; The control: the file would decide the seed if it were read.
              (expect (zero-seed-p)))
             ((member :abcl *features*)
              (expect (not (zero-seed-p))))
             (t
              (expect-signals error (init-kernel-seed))))))))
