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
- **ISAAC's security.** No practical attack on ISAAC is known, but it has
  no proof of security and little published cryptanalysis. See
  [Security](#security).
- **Version 2.0.0 changed ISAAC-64's output** to match Jenkins' reference.
  A saved 64-bit seed from an earlier version gives different numbers now.

## Security

ISAAC was published in 1996 with no proof of security, and it has had far
less cryptanalysis than standard generators. No practical attack on it is
known. Where security matters, also consider a generator from a maintained
cryptography library.

- **Weak states.** Jean-Philippe Aumasson
  ([IACR ePrint 2006/438](https://eprint.iacr.org/2006/438)) found sets of
  internal states in which the first word of the state array repeats
  elsewhere in it. From such a state, the first block of output after
  seeding, 256 words, is biased, and when all 256 words of the state are
  equal, the whole state can be recovered from that block. Over all states
  the biases cancel out, so they don't tell ISAAC's output apart from
  random numbers, and Jenkins' ISAAC page
  (<https://burtleburtle.net/bob/rand/isaac.html>) adds that the output
  alone doesn't show whether the generator is in a weak state. The
  analysis covers only ISAAC-32, and only the first block, made while the
  registers `a` and `b` are still 0.
- **What CL-ISAAC does about them.** Since 2.1.1, `init-kernel-seed` and
  `init-self-seed` throw away that first block, so it is never handed out.
  `init-null-seed`, `init-common-lisp-random-seed` and `scramble` keep it,
  so that their output still matches Jenkins' reference code. To do the
  same with a context you seed yourself, call `generate-next-isaac-block`
  (or `generate-next-isaac64-block`) once after `scramble`, before drawing
  from it.
- **Other attacks.** Marina Pudovkina (2001) published a state-recovery
  attack that needs about 2^4121 operations. Souradyuti Paul and Bart
  Preneel (Asiacrypt 2006) published a distinguishing attack, but
  Aumasson showed that it was made against an incorrect version of ISAAC.
- **ISAAC+.** Aumasson's paper proposes a modified algorithm, ISAAC+, and
  says itself that it offers little more security. CL-ISAAC doesn't
  implement it, since its output would no longer match Jenkins'.

### Post-quantum security

No quantum cryptanalysis of ISAAC has been published, as far as we know.
Generic quantum search, with Grover's algorithm, halves the effective
length of the seed: from 8,192 bits for an ISAAC-32 kernel seed, and
16,384 for ISAAC-64, to about 4,096 and 8,192, still far out of reach.
Structural quantum attacks, such as those built on Simon's algorithm, need
to query a keyed function in superposition, which a generator with a
secret seed and classical output doesn't offer.

But ISAAC has no proof of security and little published cryptanalysis,
classical or quantum, so it can't be called post-quantum secure: only not
known to be broken, by either.

## FAQ

**Q)** My Common Lisp implementation already uses the Mersenne Twister.
What are the advantages of ISAAC?

**A1)** The Mersenne Twister is not a cryptographic PRNG: after seeing
624 of its outputs, someone can predict all the following ones. That makes
it unsuitable for things like web session IDs unless its output goes
through a cryptographic hash.

**A2)** CL-ISAAC is written in portable ANSI Common Lisp, apart from
asking the operating system for its seed, and its speed depends on the
Lisp. On SBCL 2.6.11 on x86-64 Linux, version 2.1.2 generates about 290
million ISAAC-32 words a second, about seven tenths as many as Jenkins'
`rand.c` compiled with `gcc -O3`, and about 430 million ISAAC-64 words,
about as many as his `isaac64.c`. Where 64-bit words don't fit in a fixnum,
as in Clozure CL, ISAAC-64 makes bignums and is far slower than ISAAC-32.
The [benchmark](https://github.com/thephoeron/cl-isaac/tree/master/benchmark)
gives the full results and how to reproduce them, on your own machine too.

**Q)** How "random" can I expect these values to be?

**A)** Bob Jenkins' ISAAC page
(<https://burtleburtle.net/bob/rand/isaac.html>) says that ISAAC has no
cycles shorter than 2^40 values, that its expected cycle length is 2^8295
values, and that no efficient method is known for deducing its internal
state from its results. For the published attacks, see
[Security](#security). Flaws in CL-ISAAC itself are the library's own.

In 1998 Jenkins offered a $1000 prize for solving a challenge he set on
breaking ISAAC. His page's text dates from about 2007, so whether the
prize still stands isn't known.
