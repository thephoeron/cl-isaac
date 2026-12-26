/* benchmark/isaac64-bench.c: times Bob Jenkins' ISAAC-64 reference code,
   isaac64.c, the same way benchmark/benchmark.lisp times CL-ISAAC: the best
   of three runs, each making BLOCKS 256-word blocks (default 400000).
   Copyright (c) 2026, the CL-ISAAC Authors.
   BSD license: you can do anything you want with it (but no warranty).
   Build it as benchmark/README.md says. */

#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include "standard.h"
#include "isaac64.h"

static double now(void)
{
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec + t.tv_nsec / 1e9;
}

int main(void)
{
  const char *env = getenv("BLOCKS");
  long blocks = env ? atol(env) : 400000L, i;
  double best = 1e30;
  ub8 check = 0;
  int run;
  for (i = 0; i < RANDSIZ; ++i) randrsl[i] = 0;
  randinit(TRUE);
  for (run = 0; run < 3; ++run) {
    double start = now(), seconds;
    for (i = 0; i < blocks; ++i) isaac64();
    seconds = now() - start;
    if (seconds < best) best = seconds;
    check ^= randrsl[0];
  }
  printf("isaac64.c ISAAC-64 blocks: %.1f million words/s (check %016llx)\n",
         blocks * 256 / best / 1e6, (unsigned long long)check);
  return 0;
}
