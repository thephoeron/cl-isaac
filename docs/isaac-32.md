# ISAAC-32

The ISAAC-32 generator: its context, the functions that draw random
numbers from it, and the two operators it is seeded with.

ISAAC-32 works on 32-bit words. A context holds 256 words of results
(`randrsl`), 256 words of internal state (`randmem`), the three registers
`a`, `b` and `c`, and a count of results not yet handed out (`randcnt`).
Each call to `generate-next-isaac-block` fills `randrsl` with 256 new
words; `rand32` hands them out one at a time, from the last to the first,
and generates the next block when they run out.

Output matches Bob Jenkins' reference `rand.c`
(<https://burtleburtle.net/bob/c/rand.c>) word for word: the test suite
checks 512 words against his `randvect.txt`.

The examples on this page share this context, seeded with all zeros so
that its output is the same on every run:

```lisp
(defparameter *ctx* (init-null-seed))
```

---

## The context

### isaac-ctx, isaac-ctx-p

**Kind:** structure type and its predicate.

**Syntax:** `(isaac-ctx-p object)` → boolean

`isaac-ctx` is the type of an ISAAC-32 context, defined with `defstruct`.
Its slots, all typed:

| Slot | Type | Holds |
|---|---|---|
| `randcnt` | `(unsigned-byte 32)` | How many words of `randrsl` are still to be handed out |
| `randrsl` | `(simple-array (unsigned-byte 32) (256))` | The current block of results |
| `randmem` | `(simple-array (unsigned-byte 32) (256))` | The internal state |
| `a`, `b`, `c` | `(unsigned-byte 32)` | The registers |

`isaac-ctx-p` returns true if OBJECT is an `isaac-ctx`, and false
otherwise.

```lisp
(isaac-ctx-p *ctx*)
=> T
(typep *ctx* 'isaac-ctx)
=> T
(isaac-ctx-p (init-null-seed :is64 t))
=> NIL
```

### make-isaac-ctx

**Kind:** function (the structure's constructor).

**Syntax:** `(make-isaac-ctx &key randcnt randrsl randmem a b c)` → context

A new context, with every word of `randrsl` and `randmem` and every
register 0 unless given. A new context is not seeded: pass it to
`scramble` first, or get a seeded one from one of the `init-` functions
(see [Seeding](seeding.md)).

**Signals:** on SBCL, at a safety above 0, a `type-error` when a value
doesn't fit its slot's type. Other implementations may not check.

```lisp
(let ((ctx (make-isaac-ctx)))
  (list (isaac-ctx-randcnt ctx) (length (isaac-ctx-randrsl ctx))))
=> (0 256)
```

### copy-isaac-ctx

**Kind:** function.

**Syntax:** `(copy-isaac-ctx ctx)` → context

A copy of the context CTX that shares no state with it: `randrsl` and
`randmem` are copied too. The copy and CTX then give the same output, and
drawing from one doesn't change the other.

Before 2.0.0 this was the copier `defstruct` made, which copied only the
top level, so the copy and CTX shared their arrays.

```lisp
(let* ((ctx (init-null-seed))
       (copy (copy-isaac-ctx ctx)))
  (list (= (rand32 ctx) (rand32 copy))
        (eq (isaac-ctx-randrsl ctx) (isaac-ctx-randrsl copy))))
=> (T NIL)
```

### isaac-ctx-randrsl, isaac-ctx-randmem, isaac-ctx-randcnt, isaac-ctx-a, isaac-ctx-b, isaac-ctx-c

**Kind:** functions (the structure's slot readers), each with a `setf`
writer.

**Syntax:** `(isaac-ctx-randrsl ctx)` → slot value, and so on for each
slot.

The value of the slot of the same name in the context CTX (see
`isaac-ctx`). Writing a slot changes the generator's state, so it is
mainly for seeding by hand: fill `randrsl` with a seed, then call
`scramble`.

**Signals:** on SBCL, at a safety above 0, a `type-error` when CTX isn't
an `isaac-ctx` or a new value doesn't fit the slot's type.

```lisp
(let ((ctx (init-null-seed)))
  (list (isaac-ctx-randcnt ctx)
        (format nil "~8,'0x" (aref (isaac-ctx-randrsl ctx) 255))
        (isaac-ctx-c ctx)))
=> (256 "182600F3" 1)
```

---

## Drawing random numbers

### generate-next-isaac-block

**Kind:** function.

**Syntax:** `(generate-next-isaac-block ctx)` → NIL

Run one round of ISAAC-32 on the context CTX: fill its `randrsl` with 256
new words and update `randmem` and the registers. Returns NIL. It doesn't
change `randcnt`, so words of the old block that `rand32` hadn't handed
out are lost to it; most code calls `rand32` or `rand-bits` instead.

```lisp
(let ((ctx (init-null-seed)))
  (generate-next-isaac-block ctx)
  (format nil "~8,'0x" (aref (isaac-ctx-randrsl ctx) 0)))
=> "F650E4C8"
```

That is the first word of Jenkins' `randvect.txt`.

### rand32

**Kind:** function.

**Syntax:** `(rand32 ctx)` → integer

The next random 32-bit word from the context CTX, an integer from 0 to
2^32 − 1. Words are handed out from the end of `randrsl` to its start;
when none are left, `rand32` generates the next block first.

```lisp
(format nil "~8,'0x" (rand32 *ctx*))
=> "182600F3"
(format nil "~8,'0x" (rand32 *ctx*))
=> "300B4A8D"
```

### rand-bits

**Kind:** function.

**Syntax:** `(rand-bits ctx n)` → integer

A random integer from 0 to 2^N − 1, made from as many 32-bit words of the
context CTX as N needs: one word for N up to 32, two up to 64, and so on.
When N isn't a multiple of 32, the last word is cut to its low bits. An N
of 0 or less gives 0 and uses no word.

N is a bit count, unlike the argument of `cl:random`.

```lisp
(let ((ctx (init-null-seed)))
  (list (rand-bits ctx 1) (rand-bits ctx 8) (isaac-ctx-randcnt ctx)))
=> (1 141 254)
(let ((ctx (init-null-seed)))
  (rand-bits ctx 33)
  (isaac-ctx-randcnt ctx))
=> 254
(format nil "~32,'0x" (rand-bits (init-null-seed) 128))
=> "182600F3300B4A8D301B6622B08ACD21"
```

---

## Seeding operators

### mix

**Kind:** macro.

**Syntax:** `(mix a b c d e f g h)`

Mix the eight 32-bit words in the places A to H, as Jenkins' `mix()` in
`rand.c` does: a fixed series of shifts, exclusive ors and additions
modulo 2^32, which writes each place. Each place should hold an integer
from 0 to 2^32 − 1. `scramble` uses it; you need it only to seed a context
your own way.

```lisp
(let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8))
  (mix a b c d e f g h)
  (format nil "~{~8,'0x~^ ~}" (list a b c d e f g h)))
=> "04795161 04691D3B 40647E64 0000100F 40442D18 00102425 04691D36 4054695C"
```

### scramble

**Kind:** function.

**Syntax:** `(scramble ctx)` → context

Seed the context CTX from the 256 words in its `randrsl`, as Jenkins'
`randinit(TRUE)` does: mix the seed into `randmem` in two passes,
generate the first block, and set `randcnt` to 256 so that `rand32`
starts on that block. Returns CTX.

A context whose `randrsl` is all zeros becomes the one `init-null-seed`
returns. `init-kernel-seed` and `init-self-seed` go on to throw that first
block away; see [Security](guide.md#security).

```lisp
(let ((ctx (make-isaac-ctx)))
  (scramble ctx)
  (= (rand32 ctx) (rand32 (init-null-seed))))
=> T
```
