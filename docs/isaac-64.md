# ISAAC-64

The ISAAC-64 generator: its context, the functions that draw random
numbers from it, and the two operators it is seeded with.

ISAAC-64 works on 64-bit words. A context holds 256 words of results
(`randrsl`), 256 words of internal state (`randmem`), the three registers
`a`, `b` and `c`, and a count of results not yet handed out (`randcnt`).
Each call to `generate-next-isaac64-block` fills `randrsl` with 256 new
words; `rand64` hands them out one at a time, from the last to the first,
and generates the next block when they run out.

Output matches Bob Jenkins' reference `isaac64.c`
(<https://burtleburtle.net/bob/c/isaac64.c>) word for word: the test suite
checks 512 words against the output of his code.

The examples on this page share this context, seeded with all zeros so
that its output is the same on every run:

```lisp
(defparameter *ctx* (init-null-seed :is64 t))
```

---

## The context

### isaac64-ctx, isaac64-ctx-p

**Kind:** structure type and its predicate.

**Syntax:** `(isaac64-ctx-p object)` → boolean

`isaac64-ctx` is the type of an ISAAC-64 context, defined with `defstruct`.
Its slots, all typed:

| Slot | Type | Holds |
|---|---|---|
| `randcnt` | `(unsigned-byte 64)` | How many words of `randrsl` are still to be handed out |
| `randrsl` | `(simple-array (unsigned-byte 64) (256))` | The current block of results |
| `randmem` | `(simple-array (unsigned-byte 64) (256))` | The internal state |
| `a`, `b`, `c` | `(unsigned-byte 64)` | The registers |

`isaac64-ctx-p` returns true if OBJECT is an `isaac64-ctx`, and false
otherwise.

```lisp
(isaac64-ctx-p *ctx*)
=> T
(typep *ctx* 'isaac64-ctx)
=> T
(isaac64-ctx-p (init-null-seed))
=> NIL
```

### make-isaac64-ctx

**Kind:** function (the structure's constructor).

**Syntax:** `(make-isaac64-ctx &key randcnt randrsl randmem a b c)` → context

A new context, with every word of `randrsl` and `randmem` and every
register 0 unless given. A new context is not seeded: pass it to
`scramble64` first, or get a seeded one from one of the `init-` functions
(see [Seeding](seeding.md)).

**Signals:** on SBCL, at a safety above 0, a `type-error` when a value
doesn't fit its slot's type. Other implementations may not check.

```lisp
(let ((ctx (make-isaac64-ctx)))
  (list (isaac64-ctx-randcnt ctx) (length (isaac64-ctx-randrsl ctx))))
=> (0 256)
```

### copy-isaac64-ctx

**Kind:** function.

**Syntax:** `(copy-isaac64-ctx ctx)` → context

A copy of the context CTX that shares no state with it: `randrsl` and
`randmem` are copied too. The copy and CTX then give the same output, and
drawing from one doesn't change the other.

Before 2.0.0 this was the copier `defstruct` made, which copied only the
top level, so the copy and CTX shared their arrays.

Before 2.0.0, ISAAC-64's output also differed from Jenkins' from the first
word; see the [changelog](https://github.com/thephoeron/cl-isaac/blob/master/CHANGELOG.md).

```lisp
(let* ((ctx (init-null-seed :is64 t))
       (copy (copy-isaac64-ctx ctx)))
  (list (= (rand64 ctx) (rand64 copy))
        (eq (isaac64-ctx-randrsl ctx) (isaac64-ctx-randrsl copy))))
=> (T NIL)
```

### isaac64-ctx-randrsl, isaac64-ctx-randmem, isaac64-ctx-randcnt, isaac64-ctx-a, isaac64-ctx-b, isaac64-ctx-c

**Kind:** functions (the structure's slot readers), each with a `setf`
writer.

**Syntax:** `(isaac64-ctx-randrsl ctx)` → slot value, and so on for
each slot.

The value of the slot of the same name in the context CTX (see
`isaac64-ctx`). Writing a slot changes the generator's state, so it is
mainly for seeding by hand: fill `randrsl` with a seed, then call
`scramble64`.

**Signals:** on SBCL, at a safety above 0, a `type-error` when CTX isn't
an `isaac64-ctx` or a new value doesn't fit the slot's type.

```lisp
(let ((ctx (init-null-seed :is64 t)))
  (list (isaac64-ctx-randcnt ctx)
        (format nil "~16,'0x" (aref (isaac64-ctx-randrsl ctx) 255))
        (isaac64-ctx-c ctx)))
=> (256 "9D39247E33776D41" 1)
```

---

## Drawing random numbers

### generate-next-isaac64-block

**Kind:** function.

**Syntax:** `(generate-next-isaac64-block ctx)` → NIL

Run one round of ISAAC-64 on the context CTX: fill its `randrsl` with 256
new words and update `randmem` and the registers. Returns NIL. It doesn't
change `randcnt`, so words of the old block that `rand64` hadn't handed
out are lost to it; most code calls `rand64` or `rand-bits` instead.

```lisp
(let ((ctx (init-null-seed :is64 t)))
  (generate-next-isaac64-block ctx)
  (format nil "~16,'0x" (aref (isaac64-ctx-randrsl ctx) 0)))
=> "12A8F216AF9418C2"
```

That is the first word Jenkins' `isaac64.c` prints.

### rand64

**Kind:** function.

**Syntax:** `(rand64 ctx)` → integer

The next random 64-bit word from the context CTX, an integer from 0 to
2^64 − 1. Words are handed out from the end of `randrsl` to its start;
when none are left, `rand64` generates the next block first.

```lisp
(format nil "~16,'0x" (rand64 *ctx*))
=> "9D39247E33776D41"
(format nil "~16,'0x" (rand64 *ctx*))
=> "2AF7398005AAA5C7"
```

### rand-bits-64

**Kind:** function.

**Syntax:** `(rand-bits-64 ctx n)` → integer

A random integer from 0 to 2^N − 1, made from as many 64-bit words of the
context CTX as N needs: one word for N up to 64, two up to 128, and so on.
When N isn't a multiple of 64, the last word is cut to its low bits. An N
of 0 or less gives 0 and uses no word.

N is a bit count, unlike the argument of `cl:random`.

```lisp
(let ((ctx (init-null-seed :is64 t)))
  (list (rand-bits-64 ctx 1) (rand-bits-64 ctx 8) (isaac64-ctx-randcnt ctx)))
=> (1 199 254)
(let ((ctx (init-null-seed :is64 t)))
  (rand-bits-64 ctx 65)
  (isaac64-ctx-randcnt ctx))
=> 254
(format nil "~64,'0x" (rand-bits-64 (init-null-seed :is64 t) 256))
=> "9D39247E33776D412AF7398005AAA5C744DB0150246235479C15F73E62A76AE2"
```

---

## Seeding operators

### mix64

**Kind:** macro.

**Syntax:** `(mix64 a b c d e f g h)`

Mix the eight 64-bit words in the places A to H, as Jenkins' `mix()` in
`isaac64.c` does: a fixed series of shifts, exclusive ors, additions and
subtractions modulo 2^64, which writes each place. Each place should hold an integer
from 0 to 2^64 − 1. `scramble64` uses it; you need it only to seed a context
your own way.

```lisp
(let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8))
  (mix64 a b c d e f g h)
  (format nil "~{~16,'0x~^ ~}" (list a b c d e f g h)))
=> "FFFFFFFFFC01FFF8 0003FFFFF80007F8 FFFFC1E000D00805 FFFF81FE03FE03E9 F07BFFCBF7FD781B FFFC3E20072FE810 0000BE21FB31EC14 00008001FC01FC12"
```

### scramble64

**Kind:** function.

**Syntax:** `(scramble64 ctx)` → context

Seed the context CTX from the 256 words in its `randrsl`, as Jenkins'
`randinit(TRUE)` does: mix the seed into `randmem` in two passes,
generate the first block, and set `randcnt` to 256 so that `rand64`
starts on that block. Returns CTX.

A context whose `randrsl` is all zeros becomes the one `init-null-seed`
returns. `init-kernel-seed` and `init-self-seed` go on to throw that first
block away; see [Security](guide.md#security).

```lisp
(let ((ctx (make-isaac64-ctx)))
  (scramble64 ctx)
  (= (rand64 ctx) (rand64 (init-null-seed :is64 t))))
=> T
```
