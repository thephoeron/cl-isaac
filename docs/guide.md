# Guide

Getting started with CL-ISAAC, what to watch for, and some common
questions.

## Getting started

Load CL-ISAAC with Quicklisp, or list `cl-isaac` in your system's
`:depends-on`:

```lisp
(ql:quickload "cl-isaac")
```

The package is `cl-isaac`, with the nickname `isaac`. Make a seeded
context, then draw from it. Kernel-seeded output differs on every run, so
the results here are only shapes.

A random 128-bit session ID, as 32 hexadecimal digits:

```lisp
(defparameter *isaac-ctx* (isaac:init-kernel-seed))
(format nil "~32,'0x" (isaac:rand-bits *isaac-ctx* 128))
;; e.g. "078585213B0EF01B1B9BECB291EF38F0"
```

A random 512-bit token from ISAAC-64:

```lisp
(defparameter *isaac64-ctx* (isaac:init-kernel-seed :is64 t))
(format nil "~128,'0x" (isaac:rand-bits-64 *isaac64-ctx* 512))
```

A random integer below some bound N that isn't a power of 2 needs
rejection, or the low values come up more often:

```lisp
(defun isaac-below (ctx n)
  "A uniformly random integer from 0 to N - 1, for N > 0."
  (let ((bits (integer-length (1- n))))
    (loop for v = (isaac:rand-bits ctx bits)
          when (< v n) return v)))
```

## Things to know

- **Windows.** `init-kernel-seed` and `init-self-seed` work on LispWorks,
  SBCL, Clozure CL and ABCL. On any other Lisp they signal an error there.
- **`init-common-lisp-random-seed` is not for security.** It seeds from
  `cl:random`, and on SBCL, among others, the initial `*random-state*` is
  the same at every start.
- **Contexts aren't thread-safe.** Drawing from one context changes it.
  Give each thread its own context, or hold a lock around every use of a
  shared one, for example with Bordeaux Threads' `bt2:with-lock-held`.
- **Copy with `copy-isaac-ctx` or `copy-isaac64-ctx`.** They copy the
  state arrays too. `copy-structure` doesn't, so a context copied with it
  shares state with the original.
- **ISAAC's security.** ISAAC has had less study than standard
  cryptographic generators. In 2006 Jean-Philippe Aumasson described sets
  of weak states and a distinguishing attack; Jenkins' ISAAC page
  (<https://burtleburtle.net/bob/rand/isaac.html>) answers that the weak
  states exist but the overall bias does not. Where security matters, also
  consider a generator from a maintained cryptography library.
- **Version 2.0.0 changed ISAAC-64's output** to match Jenkins' reference.
  A saved 64-bit seed from an earlier version gives different numbers now.

## FAQ

**Q)** My Common Lisp implementation already uses the Mersenne Twister.
What are the advantages of ISAAC?

**A1)** The Mersenne Twister is not a cryptographic PRNG: after seeing
624 of its outputs, someone can predict all the following ones. That makes
it unsuitable for things like web session IDs unless its output goes
through a cryptographic hash.

**A2)** CL-ISAAC is written in portable ANSI Common Lisp, apart from
asking the operating system for its seed, so it should perform similarly on
every architecture your Lisp compiler targets. An early measurement found
it roughly as fast as CMUCL 19d's Mersenne Twister on x86.

**Q)** How "random" can I expect these values to be?

**A)** Bob Jenkins' ISAAC page
(<https://burtleburtle.net/bob/rand/isaac.html>) says that ISAAC has no
cycles shorter than 2^40 values, that its expected cycle length is 2^8295
values, and that no efficient method is known for deducing its internal
state from its results. Flaws in CL-ISAAC itself are the library's own.
