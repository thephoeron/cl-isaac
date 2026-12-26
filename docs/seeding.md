# Seeding

Functions that return a seeded context, ready to draw from, and two that
write Jenkins' reference output to a file.

Every `init-` function takes the keyword argument `:is64`. When it is
true, the function returns an ISAAC-64 context (`isaac64-ctx`, see
[ISAAC-64](isaac-64.md)); otherwise an ISAAC-32 context (`isaac-ctx`, see
[ISAAC-32](isaac-32.md)). ISAAC-64 runs on every implementation; it is
fastest where 64-bit words don't need bignums.

Which seed to use:

| Function | Seed comes from | Use it for |
|---|---|---|
| `init-kernel-seed` | The operating system's random numbers | Anything that must be unpredictable |
| `init-self-seed` | Many kernel-seeded contexts | The same, with more mixing |
| `init-common-lisp-random-seed` | `cl:random` | Simulations and tests; never for security |
| `init-null-seed` | All zeros | Tests, and comparing with Jenkins' reference |

`init-kernel-seed` and `init-self-seed` never fall back to a weaker source.
They signal an error if the operating system's fails.

---

## Seeded contexts

### init-kernel-seed

**Kind:** function.

**Syntax:** `(init-kernel-seed &key is64)` → context

A new context seeded from the operating system: 256 words (1,024 bytes,
or 2,048 for ISAAC-64), then passed to `scramble` or `scramble64`. The
first block of output is then thrown away, unused; see
[Security](guide.md#security).

| System | Lisp | Source | If that is absent |
|---|---|---|---|
| Windows | LispWorks, SBCL, Clozure CL | `ProcessPrng` (Windows 8 and later) | `BCryptGenRandom` |
| Windows | ABCL | Java's `SecureRandom` | |
| Linux, BSD, macOS | LispWorks, SBCL, Clozure CL | `getentropy` | `/dev/urandom` |
| Linux, BSD, macOS | Any other | `/dev/urandom` | |

A source is passed over only when the system doesn't have it. On Windows
the libraries are loaded only from the system directory, and no device
path is opened, since a file of that name could belong to anyone. On
Linux, `getentropy` waits until the kernel's random number generator is
ready, which `/dev/urandom` may not do early in the system's start.

The BSDs, and Windows versions without `ProcessPrng`, haven't been tested.

**Signals:** `simple-error` when the source fails, or when there is none
that this Lisp can use, as on Windows with a Lisp not in the table.

```lisp
(isaac-ctx-p (init-kernel-seed))
=> T
(isaac64-ctx-p (init-kernel-seed :is64 t))
=> T
```

Two kernel seeds give different output, except with a chance of 1 in 2^32
for one word:

```lisp
(/= (rand32 (init-kernel-seed)) (rand32 (init-kernel-seed)))
=> T
```

### init-self-seed

**Kind:** function.

**Syntax:** `(init-self-seed &key (count 1) is64)` → context

A new context whose seed is drawn from other contexts. In the first round,
each of the 256 seed words is a word drawn from a new context from
`init-kernel-seed`. Each further round, up to COUNT rounds in all, rounded
up, goes
through the 256 seed words in turn: it scrambles the context, which
replaces the seed with a block of the context's output, and then adds a
word from a new kernel-seeded context to one seed word, modulo the word
size. The seed is then passed to `scramble` or `scramble64`, and the
first block of output is thrown away, unused.

With the default COUNT of 1, every seed word already comes from the
kernel; each further round costs 256 more kernel seeds and 256 more
scrambles. A COUNT above 3 is recommended as a balance of speed and
cryptographic strength.

**Signals:** `type-error` unless COUNT is a positive real number, since
with no rounds the seed would stay all zeros; otherwise what
`init-kernel-seed` signals.

```lisp
(isaac-ctx-p (init-self-seed))
=> T
(isaac64-ctx-p (init-self-seed :count 2 :is64 t))
=> T
(init-self-seed :count 0)
;; signals TYPE-ERROR
```

### init-common-lisp-random-seed

**Kind:** function.

**Syntax:** `(init-common-lisp-random-seed &key is64)` → context

A new context seeded with 256 words from `cl:random`, using the current
`*random-state*`, then passed to `scramble` or `scramble64`.

Not for cryptographic use. `cl:random` isn't a cryptographic generator,
and on some implementations (SBCL among them) the initial
`*random-state*` is the same every time the image starts, so the seed
repeats from run to run unless `*random-state*` was seeded first, for
example with `(make-random-state t)`.

The same random state gives the same context:

```lisp
(let ((state (make-random-state t)))
  (= (rand32 (let ((*random-state* (make-random-state state)))
               (init-common-lisp-random-seed)))
     (rand32 (let ((*random-state* (make-random-state state)))
               (init-common-lisp-random-seed)))))
=> T
```

### init-null-seed

**Kind:** function.

**Syntax:** `(init-null-seed &key is64)` → context

A new context seeded with all zeros. It gives the same output every time,
the output of Jenkins' reference code, so it is for tests and comparisons,
never for production.

```lisp
(format nil "~8,'0x" (rand32 (init-null-seed)))
=> "182600F3"
(format nil "~16,'0x" (rand64 (init-null-seed :is64 t)))
=> "9D39247E33776D41"
```

---

## Reference output

### jenkins-output

**Kind:** function.

**Syntax:** `(jenkins-output filename)` → NIL

Write to FILENAME the two blocks of ISAAC-32 output that follow a null
seed, 512 words in lower-case hexadecimal, eight words to a line. The file
is the same as Jenkins' `randvect.txt`
(<https://burtleburtle.net/bob/rand/randvect.txt>). An existing file is
replaced. Returns NIL.

**Signals:** the file system's errors, of type `file-error`, and the same for a
wild pathname.

```lisp
(let ((path (merge-pathnames "randvect.txt" (uiop:temporary-directory))))
  (jenkins-output path)
  (prog1 (with-open-file (s path) (read-line s))
    (delete-file path)))
=> "f650e4c8e448e96d98db2fb4f5fad54f433f1afbedec154ad837048746ca4f9a"
(jenkins-output "*.txt")
;; signals FILE-ERROR
```

### jenkins-output-64

**Kind:** function.

**Syntax:** `(jenkins-output-64 filename)` → NIL

Write to FILENAME the two blocks of ISAAC-64 output that follow a null
seed, 512 words in lower-case hexadecimal, eight words to a line. The
words are the ones Jenkins' `isaac64.c` prints, in the same order, but his
program prints four to a line. An existing file is replaced. Returns NIL.

**Signals:** the file system's errors, of type `file-error`, and the same for a
wild pathname.

```lisp
(let ((path (merge-pathnames "isaac64.txt" (uiop:temporary-directory))))
  (jenkins-output-64 path)
  (prog1 (subseq (with-open-file (s path) (read-line s)) 0 16)
    (delete-file path)))
=> "12a8f216af9418c2"
(jenkins-output-64 "*.txt")
;; signals FILE-ERROR
```
