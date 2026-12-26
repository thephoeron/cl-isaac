# Benchmark

[`benchmark.lisp`](benchmark.lisp) measures how fast CL-ISAAC generates
words: whole blocks from its ISAAC-32 and ISAAC-64 generators, and single
words from `rand32` and `rand64`. It takes the best of three runs, and each
run makes 400,000 blocks of 256 words; to change the number of blocks, set
the environment variable `BLOCKS`. It loads CL-ISAAC from this repository
through ASDF. Run it from the repository's root directory, with SBCL for
example:

```sh
sbcl --non-interactive --load benchmark/benchmark.lisp
```

## Comparing with Jenkins' C code

The figures for Bob Jenkins' C reference code below were measured the same
way. His code is in the public domain and available from his site,
<https://burtleburtle.net/bob/rand/isaacafa.html>. To measure it yourself,
download these files from his site:
[`standard.h`](https://burtleburtle.net/bob/c/standard.h),
[`rand.h`](https://burtleburtle.net/bob/c/rand.h) and
[`rand.c`](https://burtleburtle.net/bob/c/rand.c) for ISAAC-32, and
[`isaac64.h`](https://burtleburtle.net/bob/c/isaac64.h) and
[`isaac64.c`](https://burtleburtle.net/bob/c/isaac64.c) for ISAAC-64. His
site may send them gzip-compressed.

His files have no timing loop of their own, so write a short C program that
does what `benchmark.lisp` does. For ISAAC-32, zero a `randctx`, call
`randinit` on it with a true flag, then call `isaac` on it 400,000 times,
timing those calls; repeat the timed part three times and keep the fastest.
Each call makes 256 words, so the speed in millions of words a second is
400,000 × 256 divided by the fastest time in seconds, divided by a million.
For ISAAC-64, do the same with `randinit` and `isaac64`, which take no
context and use global arrays instead. Read a word of the results after
timing, so that the compiler can't skip the work.

Compile your program together with his `.c` file, unchanged, using
`gcc -O3`. `isaac64.c` has a `main` of its own, which prints two blocks of
known answers, so compile it separately with `main` renamed (for example
`-Dmain=isaac64_known_answers`). Its header defines the arrays it shares
with your program, so recent GCC needs `-fcommon` for both files. GCC warns
about his pre-ANSI C; the warnings are expected.

The files used for the results below, downloaded on 2026-12-26, had these
SHA-256 sums:

```
d31649342b696d9ee4911a9daa5ad66b46d5c7187cdbbd87e0ffb89f4072bf12  standard.h
d0046600e411aacf58149676da497f6e9be7ad2ef4aceafd107867312def8c0a  rand.h
a4f988cd98b50c233f8512e2d5ee00d82280237dc7813f563c46662c38318bf4  rand.c
753b8b8db92b0a115f49d04e46f3926449b8015129fe8a3be012b1628d7344cf  isaac64.h
16fa7c1c56ce3412dcb9f9aed8eb0160c550282723f5d0558dbb6e34eceb325f  isaac64.c
```

## Results

CL-ISAAC 2.1.2, on 2026-12-26, on Linux 6.18 (x86-64) with two cores of an
Intel Xeon at 2.30 GHz, in millions of words a second. The C figures are the
lowest and highest of three runs of each program; the Lisp figures are from
two runs or more.

| Generator | ISAAC-32 | ISAAC-64 |
|---|---|---|
| Jenkins' C, GCC 13.3.0 `-O3` | 422–428 | 417–428 |
| CL-ISAAC, SBCL 2.6.11 | 284–298 | 420–434 |
| CL-ISAAC, Clozure CL 1.14 | 117–122 | 2.4 |

On SBCL, CL-ISAAC's ISAAC-32 makes about seven tenths as many words as
`rand.c`, and its ISAAC-64 about as many as `isaac64.c`. Clozure CL's
fixnums are too narrow for 64-bit words, so its ISAAC-64 makes bignums.
