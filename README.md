# CL-ISAAC

[![Quicklisp](https://quickdocs.org/badge/cl-isaac.svg)](https://quickdocs.org/cl-isaac/)
[![BSD Simplified License](https://img.shields.io/badge/license-BSD%20Simplified-blue.svg)](./LICENSE)

Optimized Common Lisp library of Bob Jenkins' ISAAC-32 and ISAAC-64 algorithms, fast cryptographic random number generators: Indirection, Shift, Accumulate, Add, and Count. Available in Quicklisp.

The C reference implementations are available at:

http://burtleburtle.net/bob/rand/isaacafa.html

This Common Lisp version is roughly as fast as Jenkins' optimised *rand.c* when compiled with SBCL.

## CHANGELOG

All notable changes to this project are documented in [CHANGELOG.md](./CHANGELOG.md)

## ISSUES

If you find any bugs, please report them at: https://github.com/thephoeron/cl-isaac/issues

## USAGE

Make sure you have the latest Quicklisp distribution. Include CL-ISAAC as a dependency in your system definition, or evaluate `(ql:quickload "cl-isaac")` from the REPL.

Make a seeded context, then draw random numbers from it. A random 128-bit session ID, as 32 hexadecimal digits:

```lisp
(defparameter *isaac-ctx* (isaac:init-kernel-seed))
(format nil "~32,'0x" (isaac:rand-bits *isaac-ctx* 128))
;; e.g. "078585213B0EF01B1B9BECB291EF38F0"
```

A random 512-bit token from ISAAC-64, which runs on any implementation and is fastest where 64-bit words don't need bignums:

```lisp
(defparameter *isaac64-ctx* (isaac:init-kernel-seed :is64 t))
(format nil "~128,'0x" (isaac:rand-bits-64 *isaac64-ctx* 512))
```

**WARNING - Thread Safety**: Drawing from a context changes it. If your application is multi-threaded, give each thread its own context, or hold a lock around every use of a shared one, for example with Bordeaux Threads' `bt2:with-lock-held`.

## DOCUMENTATION

The API is documented in full in [docs/](./docs/README.md), also online at https://thephoeron.github.io/cl-isaac/:

- [Guide](./docs/guide.md): getting started, things to know, FAQ
- [Seeding](./docs/seeding.md): which seed to use, and Jenkins' reference output
- [ISAAC-32](./docs/isaac-32.md) and [ISAAC-64](./docs/isaac-64.md): contexts, and drawing random numbers from them

## FAQ

**Q)** My Common Lisp implementation already uses the Mersenne Twister, what are the advantages of ISAAC?

**A1)** The Mersenne Twister is not a cryptographic PRNG. This means that it is possible for someone to predict future values based on previously observed values (just over 600 of them). As such, MT is particularly undesirable for things like web session IDs. You can still use MT for crypto, but you must use a cryptographic hash function on the MT output.

**A2)** cl-isaac appears to be roughly as fast as the Mersenne Twister #'random of CMUCL 19d on x86 before even considering the above-mentioned hash function overhead requirement of MT.

**A3)** cl-isaac is not implemented as an x86 VOP like CMUCL's Mersenne Twister, but instead in 100% standard ANSI Common Lisp (except for the kernel seed interface). This should mean comparable performance on all architectures targeted by your lisp compiler. The non-x86 MT implementation is apparently an order-of-magnitude slower.

**Q)** How "random" can I expect these values to be?

**A)** Bob Jenkins' ISAAC page (<https://burtleburtle.net/bob/rand/isaac.html>) says that ISAAC has no cycles shorter than 2^40 values, that its expected cycle length is 2^8295 values, and that no efficient method is known for deducing its internal state from its results. No practical attack on ISAAC is known, but it has no proof of security and little published cryptanalysis. The [Security](./docs/guide.md#security) section of the guide covers the published attacks, what CL-ISAAC does about them, and post-quantum security.

Note that there is a $1000 prize you can win from Jenkins if you find a flaw in ISAAC (but all flaws in CL-ISAAC are of course mine).

## PLATFORM SUPPORT

This library supports and is tested on the following platforms and Lisp implementations.

### macOS

- [LispWorks][] 8.0.1 (64-bit)
- [Allegro CL][] 10.1
- [SBCL][] 2.3.4
- [ABCL][] 1.9.2
- [ECL][] 21.2.1
- [CLISP][] 2.49.92
- [CLASP CL][] 2.3.0-38-gd5637675b
- [Clozure CL][] 1.12.1

### Windows

- [LispWorks][] 8.1.2 (64-bit), on Windows 11
- [SBCL][] 2.3.2

### Linux

- [SBCL][] 2.3.4

### Continuous integration

GitHub Actions runs the test suite on seven implementations on Linux (Ubuntu 24.04, x86-64), each from its most recent binary release, and on some of them on Windows Server 2025 and macOS 15, whose random sources differ. Only SBCL's results decide whether a run passes; each of the others shows its own result. GCL isn't tested, because Quicklisp doesn't support it. No run has failures; the tests skipped are those of random functions that the system lacks or that CL-ISAAC doesn't call on that Lisp. Results for 2.1.1 on 2026-12-25:

| Implementation | System | Version (where it comes from) | Result |
|---|---|---|---|
| [SBCL][] | Linux | 2.6.11 (sbcl.org binary release) | passes: 44 tests, 4 skipped |
| [SBCL][] | Windows | 2.6.11 (sbcl.org installer) | passes: 43 tests, 5 skipped |
| [SBCL][] | macOS | 2.6.11 (Homebrew) | passes: 44 tests, 4 skipped |
| [Clozure CL][] | Linux | 1.14 (GitHub binary release, linuxx8664) | passes: 44 tests, 4 skipped |
| [Clozure CL][] | Windows | 1.14 (GitHub binary release, win64) | passes: 43 tests, 5 skipped |
| [Clozure CL][] | Windows | 1.14 (GitHub binary release, win32) | passes: 43 tests, 5 skipped |
| [ABCL][] | Linux | 1.9.2 (abcl.org binary release) | passes: 41 tests, 7 skipped |
| [ABCL][] | Windows | 1.9.2 (abcl.org binary release) | passes: 38 tests, 10 skipped |
| [ECL][] | Linux | 21.2.1 (Ubuntu's package; ECL publishes no Linux binaries) | passes: 41 tests, 7 skipped |
| [CLASP CL][] | Linux | 3.0.1-432-g90f0ff882 (the Clasp developers' nightly Ubuntu 24.04 package; its releases have no binaries) | passes: 41 tests, 7 skipped |
| [CLISP][] | Linux | 2.49.93+ (Ubuntu's package; CLISP's last release, 2.49, is from 2010) | passes: 41 tests, 7 skipped |
| CMUCL | Linux | 21f (common-lisp.net 32-bit x86 binary release) | passes: 41 tests, 7 skipped |

LispWorks isn't in CI, so its suite is run by hand: 2.1.1 passes on LispWorks 8.1.2 (64-bit) on Windows 11, with 43 tests passed and 5 skipped.

## SUPPORTING THIS PROJECT

You can support this project by [sponsoring the contributors](https://github.com/thephoeron/cl-isaac/graphs/contributors) through GitHub Sponsors.

## CONTRIBUTING

If you find any bugs or would like to see CL-ISAAC work on your platform, please create an issue on [the master GitHub repository](https://github.com/thephoeron/cl-isaac).

To contribute to CL-ISAAC, please fork and create a pull request.

## AUTHORS

- Doug Hoyte, HCSW: the original library, 2008, under his own copyright notice
- [@thephoeron][] ("the Phoeron" Colin J.E. Lupton, maintainer)
- [@yitzchak](https://github.com/yitzchak) (Tarn W. Burton)
- [@svetlyak40wt](https://github.com/svetlyak40wt) (Alexander Artemenko)
- Claude (Anthropic): the 2.0.x fixes and ISAAC-64 reference match, the cl-falsify test suite, CI, the API documentation, Windows seeding and the operating system's random sources in 2.1.0, and skipping the first block in 2.1.1, orchestrated by [@thephoeron][]

## LICENSE

This library is released under a BSD-like license, copyright 2008 Doug Hoyte, HCSW, and 2013&ndash;2026 the CL-ISAAC Authors.  Please see LICENSE file for more information.

[Parachute]: https://shinmera.github.io/parachute
[GitHubCopilotX]: https://github.com/features/preview/copilot-x
[@thephoeron]: https://github.com/thephoeron
[AliveExtension]: https://marketplace.visualstudio.com/items?itemName=rheller.alive
[BAPHOMET]: https://github.com/thephoeron/baphomet
[LispWorks]: https://www.lispworks.com/
[SBCL]: https://www.sbcl.org/
[Allegro CL]: https://franz.com/products/allegrocl/
[Clozure CL]: https://ccl.clozure.com/
[ABCL]: https://abcl.org/
[ECL]: https://common-lisp.net/project/ecl/
[CLISP]: https://clisp.sourceforge.io/
[CLASP CL]: https://github.com/clasp-developers/clasp