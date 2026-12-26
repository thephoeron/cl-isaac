/* benchmark/rand-bench.c: times Bob Jenkins' ISAAC-32 reference code,
   rand.c, the same way benchmark/benchmark.lisp times CL-ISAAC: the best of
   three runs, each making BLOCKS 256-word blocks (default 400000).
   Copyright (c) 2026, the CL-ISAAC Authors.
   BSD license: you can do anything you want with it (but no warranty).
   Build it as benchmark/README.md says. */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "standard.h"
#include "rand.h"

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
  static randctx ctx;
  double best = 1e30;
  ub4 check = 0;
  int run;
  memset(&ctx, 0, sizeof ctx);
  randinit(&ctx, TRUE);
  for (run = 0; run < 3; ++run) {
    double start = now(), seconds;
    for (i = 0; i < blocks; ++i) isaac(&ctx);
    seconds = now() - start;
    if (seconds < best) best = seconds;
    check ^= ctx.randrsl[0];
  }
  printf("rand.c ISAAC-32 blocks: %.1f million words/s (check %08lx)\n",
         blocks * 256 / best / 1e6, (unsigned long)check);
  return 0;
}
