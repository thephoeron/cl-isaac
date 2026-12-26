;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-ISAAC; Base: 10 -*- file: entropy.lisp

;;;; Random octets from the operating system, for INIT-KERNEL-SEED.
;;;; Copyright (c) 2026, the CL-ISAAC Authors
;;;; Author: Claude (Anthropic).  Maintainer: "the Phoeron" Colin J.E. Lupton.
;;;; BSD license: you can do anything you want with it (but no warranty).

(in-package #:cl-isaac)

;;; Where the octets come from:
;;;
;;;   Windows            ProcessPrng, or BCryptGenRandom where that is missing
;;;   Linux, BSD, macOS  getentropy, or /dev/urandom where that is missing
;;;
;;; LispWorks, SBCL and Clozure CL call these through their own foreign
;;; function interfaces.  ABCL uses java.security.SecureRandom on Windows.
;;; Every other case on Unix reads the device, and on Windows is an error.
;;;
;;; A source is passed over only when it is absent.  One that is present
;;; and fails signals an error, so that a failure is never hidden.  Function
;;; addresses are looked up on every request and never kept, because they
;;; are not valid in a saved image that is started again.

(defparameter *windows-random-sources*
  '((:process-prng "ProcessPrng" "bcryptprimitives.dll")
    (:bcrypt-gen-random "BCryptGenRandom" "bcrypt.dll"))
  "The random functions to look for on Windows, best first.
Each is a list of a source keyword, the function's name and its library,
which is loaded only from the Windows system directory.")

(defparameter *unix-random-sources*
  '((:getentropy "getentropy"))
  "The random functions to look for in the C library on Unix, best first.")

(defparameter *random-device* "/dev/urandom"
  "The device read on Unix when no function in *UNIX-RANDOM-SOURCES* is there.")

(defconstant +random-request-limit+ 256
  "The most octets asked of a random function at once: getentropy's limit.")

(defconstant +linux-enosys+ 38
  "The errno Linux gives for a system call that the kernel doesn't have.")

(defun %windows-p ()
  "True on Windows.  Checked at run time, since ABCL's fasls run on any system."
  (and (intersection '(:windows :win32 :mswindows) *features*) t))

(defun %make-octets (count)
  "A new vector of COUNT octets, all zero."
  (make-array count :element-type '(unsigned-byte 8) :initial-element 0))

(defun %c-string (string)
  "The octets of STRING, which must be ASCII, with a terminating zero."
  (let ((octets (%make-octets (1+ (length string)))))
    (map-into octets #'char-code string)))

;;; Calling foreign functions.  Each Lisp defines %SYMBOL-ADDRESS,
;;; %CALL-FOREIGN and %ERRNO.  Four argument shapes cover every function
;;; used here: (octets), (octets word), (word octets) and
;;; (word octets word word).

#+sbcl
(defun %symbol-address (name)
  "The address of the foreign function NAME in this process, or NIL."
  (let ((address (sb-sys:find-foreign-symbol-address name)))
    (and address (plusp address) address)))

#+sbcl
(defun %errno ()
  "The C library's errno."
  (sb-alien:get-errno))

#+sbcl
(defun %call-foreign (address before octets &rest after)
  "Call the function at ADDRESS with a pointer to OCTETS and return a word.
The word BEFORE, unless NIL, goes ahead of the pointer; the words AFTER
follow it.  OCTETS holds whatever the function wrote there."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (sb-sys:with-pinned-objects (octets)
    (let ((function (sb-sys:int-sap address))
          (pointer (sb-sys:vector-sap octets)))
      (macrolet ((call (&rest arguments)
                   `(sb-alien:alien-funcall
                     (sb-alien:sap-alien
                      function
                      (function sb-alien:unsigned
                                ,@(loop for argument in arguments
                                        collect (if (eq argument 'pointer)
                                                    'sb-sys:system-area-pointer
                                                    'sb-alien:unsigned))))
                     ,@arguments)))
        (destructuring-bind (&optional first second) after
          (cond ((and before second) (call before pointer first second))
                (before (call before pointer))
                (first (call pointer first))
                (t (call pointer))))))))

#+ccl
(defun %symbol-address (name)
  "The address of the foreign function NAME in this process, or NIL."
  (let ((pointer (ccl:foreign-symbol-address name)))
    (and pointer (ccl:%ptr-to-int pointer))))

#+ccl
(defun %errno ()
  "The C library's errno, which Clozure CL gives as a negative number."
  (abs (ccl::%get-errno)))

#+ccl
(defun %call-foreign (address before octets &rest after)
  "Call the function at ADDRESS with a pointer to OCTETS and return a word.
The word BEFORE, unless NIL, goes ahead of the pointer; the words AFTER
follow it.  OCTETS holds whatever the function wrote there."
  (let ((function (ccl:%int-to-ptr address))
        (count (length octets)))
    (ccl:%stack-block ((pointer count))
      (dotimes (i count)
        (setf (ccl:%get-unsigned-byte pointer i) (aref octets i)))
      (macrolet ((call (&rest arguments)
                   (let ((word #+64-bit-target :unsigned-doubleword
                               #-64-bit-target :unsigned-fullword))
                     `(ccl:ff-call function
                                   ,@(loop for argument in arguments
                                           collect (if (eq argument 'pointer) :address word)
                                           collect argument)
                                   ,word))))
        (destructuring-bind (&optional first second) after
          (let ((result (cond ((and before second) (call before pointer first second))
                              (before (call before pointer))
                              (first (call pointer first))
                              (t (call pointer)))))
            (dotimes (i count result)
              (setf (aref octets i) (ccl:%get-unsigned-byte pointer i)))))))))

#+lispworks
(fli:define-foreign-funcallable %call-octets
    ((pointer :pointer))
  :result-type :uintptr
  :documentation "Call a foreign function of (octets).")

#+lispworks
(fli:define-foreign-funcallable %call-octets-word
    ((pointer :pointer) (first :uintptr))
  :result-type :uintptr
  :documentation "Call a foreign function of (octets word).")

#+lispworks
(fli:define-foreign-funcallable %call-word-octets
    ((before :uintptr) (pointer :pointer))
  :result-type :uintptr
  :documentation "Call a foreign function of (word octets).")

#+lispworks
(fli:define-foreign-funcallable %call-word-octets-word-word
    ((before :uintptr) (pointer :pointer) (first :uintptr) (second :uintptr))
  :result-type :uintptr
  :documentation "Call a foreign function of (word octets word word).")

#+lispworks
(defun %symbol-address (name)
  "The address of the foreign function NAME in this process, or NIL."
  (and (fli:foreign-symbol-defined-p name :functionp t)
       (fli:pointer-address (fli:make-pointer :symbol-name name :functionp t))))

#+lispworks
(defun %errno ()
  "The C library's errno, or 0 on Windows, where LispWorks has no access to it."
  #+mswindows 0
  #-mswindows (lispworks:errno-value))

#+lispworks
(defun %call-foreign (address before octets &rest after)
  "Call the function at ADDRESS with a pointer to OCTETS and return a word.
The word BEFORE, unless NIL, goes ahead of the pointer; the words AFTER
follow it.  OCTETS holds whatever the function wrote there."
  (let ((function (fli:make-pointer :address address :functionp t))
        (count (length octets)))
    (fli:with-dynamic-foreign-objects ((pointer (:unsigned :char) :nelems count))
      (fli:replace-foreign-array pointer octets :start1 0 :end1 count)
      (destructuring-bind (&optional first second) after
        (let ((result (cond ((and before second)
                             (%call-word-octets-word-word function before pointer first second))
                            (before (%call-word-octets function before pointer))
                            (first (%call-octets-word function pointer first))
                            (t (%call-octets function pointer)))))
          (fli:replace-foreign-array octets pointer :start2 0 :end2 count)
          result)))))

#-(or sbcl ccl lispworks)
(defun %symbol-address (name)
  "NIL: CL-ISAAC makes no foreign calls on this Lisp."
  (declare (ignore name))
  nil)

#-(or sbcl ccl lispworks)
(defun %errno ()
  "Always 0: CL-ISAAC makes no foreign calls on this Lisp."
  0)

#-(or sbcl ccl lispworks)
(defun %call-foreign (address before octets &rest after)
  "Signal an error: CL-ISAAC makes no foreign calls on this Lisp."
  (declare (ignore address before octets after))
  (error "CL-ISAAC can't call foreign functions on ~A." (lisp-implementation-type)))

;;; Finding the functions

(defun %windows-system-directory ()
  "The Windows system directory as a list of octets, or NIL if it can't be had."
  (let ((address (%symbol-address "GetSystemDirectoryA"))
        (octets (%make-octets 1024)))
    (when address
      (let ((length (ldb (byte 32 0) (%call-foreign address nil octets (length octets)))))
        (when (< 0 length (length octets))
          (coerce (subseq octets 0 length) 'list))))))

(defun %library-function-address (name library)
  "The address of the function NAME in the Windows LIBRARY, or NIL.
LIBRARY is loaded by its full path in the system directory, so that a file
of the same name elsewhere is never loaded in its place."
  (let ((directory (%windows-system-directory))
        (load-library (%symbol-address "LoadLibraryA"))
        (get-address (%symbol-address "GetProcAddress")))
    (when (and directory load-library get-address)
      (let* ((path (concatenate '(simple-array (unsigned-byte 8) (*))
                                directory (%c-string (format nil "\\~A" library))))
             (module (%call-foreign load-library nil path)))
        (unless (zerop module)
          (let ((address (%call-foreign get-address module (%c-string name))))
            (unless (zerop address)
              address)))))))

(defun %random-source-address (source)
  "The address of SOURCE's function, or NIL when it is absent."
  (destructuring-bind (name &optional library) (rest source)
    (if library
        (%library-function-address name library)
        (%symbol-address name))))

;;; Filling octets

(defun %random-source-outcome (kind result errno)
  "What RESULT, the C int that the KIND of random function returned, means.
One of :FILLED, :ABSENT (the kernel lacks the system call) or :FAILED."
  (ecase kind
    (:getentropy (cond ((zerop result) :filled)
                       ((and (= errno +linux-enosys+) (member :linux *features*)) :absent)
                       (t :failed)))
    (:process-prng (if (zerop result) :failed :filled))
    (:bcrypt-gen-random (if (zerop result) :filled :failed))))

(defun %call-random-source (kind address octets)
  "Fill OCTETS from the KIND of random function at ADDRESS.
Return its outcome, as from %RANDOM-SOURCE-OUTCOME."
  (let* ((count (length octets))
         (result (ecase kind
                   ((:getentropy :process-prng) (%call-foreign address nil octets count))
                   ;; No algorithm handle, and BCRYPT_USE_SYSTEM_PREFERRED_RNG.
                   (:bcrypt-gen-random (%call-foreign address 0 octets count 2))))
         (errno (%errno)))
    (%random-source-outcome kind (ldb (byte 32 0) result) errno)))

(defun %fill-from-source (source octets)
  "Fill OCTETS from SOURCE and return them, or NIL when SOURCE is absent.
Signal an error when SOURCE is present but fails."
  (let ((address (%random-source-address source)))
    (when address
      (loop for start from 0 below (length octets) by +random-request-limit+
            for part = (%make-octets (min +random-request-limit+ (- (length octets) start)))
            do (ecase (%call-random-source (first source) address part)
                 (:filled (replace octets part :start1 start))
                 (:absent (return nil))
                 (:failed (error "The operating system's ~A failed." (second source))))
            finally (return octets)))))

(defun %fill-from-device (octets)
  "Fill OCTETS from *RANDOM-DEVICE* and return them, or NIL if it can't be read."
  (ignore-errors
    (with-open-file (device *random-device* :element-type '(unsigned-byte 8))
      (and (= (length octets) (read-sequence octets device))
           octets))))

#+abcl
(defun %fill-from-secure-random (octets)
  "Fill OCTETS from Java's SecureRandom and return them."
  (let ((bytes (java:jnew-array "byte" (length octets))))
    (java:jcall "nextBytes" (java:jnew "java.security.SecureRandom") bytes)
    (dotimes (i (length octets) octets)
      (setf (aref octets i) (logand #xFF (java:jarray-ref bytes i))))))

(defun %fill-from-operating-system (octets)
  "Fill OCTETS from the first source this system has and return them.
Return NIL when it has none that CL-ISAAC can use.  The device is never
tried on Windows, where any user might be able to create a file of its name."
  (if (%windows-p)
      (or (some (lambda (source) (%fill-from-source source octets)) *windows-random-sources*)
          #+abcl (%fill-from-secure-random octets))
      (or (some (lambda (source) (%fill-from-source source octets)) *unix-random-sources*)
          (%fill-from-device octets))))

(defun %random-octets (count)
  "COUNT random octets from the operating system, or an error if there are none."
  (or (%fill-from-operating-system (%make-octets count))
      (error "CL-ISAAC found no operating system source of random numbers for ~A on ~A."
             (lisp-implementation-type)
             (if (%windows-p) "Windows" "this system"))))

(defun %randomize-words (words width)
  "Fill the vector WORDS with random words of WIDTH octets each and return it."
  (let ((octets (%random-octets (* width (length words)))))
    (dotimes (i (length words) words)
      (setf (aref words i)
            (loop for j from 0 below width
                  sum (ash (aref octets (+ j (* i width))) (* 8 j)))))))

;;; EOF
