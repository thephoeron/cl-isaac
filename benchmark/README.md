# Benchmark

These scripts measure how fast CL-ISAAC generates words, and how fast Bob
Jenkins' C reference code does on the same machine. Each takes the best of
three runs, and each run makes 400,000 blocks of 256 words. To change the
number of blocks, set the environment variable `BLOCKS`.

- [`benchmark.lisp`](benchmark.lisp) times CL-ISAAC's block generators,
  `rand32` and `rand64`. It loads CL-ISAAC from this repository through ASDF.
- [`rand-bench.c`](rand-bench.c) times Jenkins' ISAAC-32 code, `rand.c`.
- [`isaac64-bench.c`](isaac64-bench.c) times Jenkins' ISAAC-64 code,
  `isaac64.c`.

The C programs print a check value only so that the compiler can't skip the
work.

## Running it

From the repository's root directory, with SBCL for example:

```sh
sbcl --non-interactive --load benchmark/benchmark.lisp
```

Jenkins' code isn't in this repository. It is in the public domain and
available from his site, <https://burtleburtle.net/bob/rand/isaacafa.html>.
Download these five files from it, unchanged, into `benchmark/c/`, which Git
ignores:

| File | Used by |
|---|---|
| [`standard.h`](https://burtleburtle.net/bob/c/standard.h) | both |
| [`rand.h`](https://burtleburtle.net/bob/c/rand.h) | `rand-bench.c` |
| [`rand.c`](https://burtleburtle.net/bob/c/rand.c) | `rand-bench.c` |
| [`isaac64.h`](https://burtleburtle.net/bob/c/isaac64.h) | `isaac64-bench.c` |
| [`isaac64.c`](https://burtleburtle.net/bob/c/isaac64.c) | `isaac64-bench.c` |

Then build and run the two programs from `benchmark/`. The site may send the
files gzip-compressed, which is why `curl` needs `--compressed`.
`isaac64.c` has its own `main`, so it is compiled separately with `main`
renamed, and `-fcommon` lets both programs share the arrays that
`isaac64.h` defines. GCC warns about Jenkins' pre-ANSI C; the warnings are
expected.

```sh
cd benchmark
mkdir -p c
for f in standard.h rand.h rand.c isaac64.h isaac64.c; do
  curl -fsS --compressed -o c/$f https://burtleburtle.net/bob/c/$f
done
gcc -O3 -Ic -o rand-bench rand-bench.c c/rand.c
gcc -O3 -fcommon -Ic -Dmain=isaac64_known_answers -c -o isaac64.o c/isaac64.c
gcc -O3 -fcommon -Ic -o isaac64-bench isaac64-bench.c isaac64.o
./rand-bench
./isaac64-bench
```

The files used for the results below, downloaded on 2026-12-26, had these
SHA-256 sums:

```
d31649342b696d9ee4911a9daa5ad66b46d5c7187cdbbd87e0ffb89f4072bf12  standard.h
d0046600e411aacf58149676da497f6e9be7ad2ef4aceafd107867312def8c0a  rand.h
a4f988cd98b50c233f8512e2d5ee00d82280237dc7813f563c46662c38318bf4  rand.c
753b8b8db92b0a115f49d04e46f3926449b8015129fe8a3be012b1628d7344cf  isaac64.h
16fa7c1c56ce3412dcb9f9aed8eb0160c550282723f5d0558dbb6e34eceb325f  isaac64.c
```

The C programs use `clock_gettime`, so they need a POSIX system; they have
only been run on Linux.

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
