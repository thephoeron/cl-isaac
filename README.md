# CL-ISAAC

[![Quicklisp](https://quickdocs.org/badge/cl-isaac.svg)](https://quickdocs.org/cl-isaac/)
[![CI](https://github.com/thephoeron/cl-isaac/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/cl-isaac/actions/workflows/ci.yml)
[![BSD Simplified License](https://img.shields.io/badge/license-BSD%20Simplified-blue.svg)](./LICENSE)

Optimized Common Lisp library of Bob Jenkins' ISAAC-32 and ISAAC-64 algorithms, fast cryptographic random number generators: Indirection, Shift, Accumulate, Add, and Count. Available in Quicklisp.

Bob Jenkins' C reference implementations are at <https://burtleburtle.net/bob/rand/isaacafa.html>, and CL-ISAAC's output matches them word for word.

## CHANGELOG

All notable changes to this project are documented in [CHANGELOG.md](./CHANGELOG.md)

## USAGE

Make sure you have the latest Quicklisp distribution. Include CL-ISAAC as a dependency in your system definition, or evaluate `(ql:quickload "cl-isaac")` from the REPL.

Quicklisp's dist of 2026-12-26 has version 2.1.0. Two changes came after it: 2.1.1 throws away the first block after a secure seed, and 2.1.2 makes `init-self-seed` signal an error for a `:count` of zero or less, which used to give predictable output. To have them before the next dist, add [Ultralisp](https://ultralisp.org/), which follows this repository, to Quicklisp:

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
```

In a new session, the same `ql:quickload` loads the latest version. Quicklisp then takes any other library that Ultralisp has from there too. If you would rather not, clone this repository into `~/quicklisp/local-projects/`, and the same form loads your copy instead.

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

The [guide's FAQ](./docs/guide.md#faq) covers why to use ISAAC instead of the Mersenne Twister, how fast CL-ISAAC is, and how random its output is. No practical attack on ISAAC is known, but it has no proof of security and little published cryptanalysis: its [Security](./docs/guide.md#security) section covers the published attacks, what CL-ISAAC does about them, and post-quantum security.

## PLATFORM SUPPORT

GitHub Actions runs the test suite on seven implementations on Linux (Ubuntu 24.04, x86-64), and on some of them on Windows Server 2025 and macOS 15, whose random sources differ. Each comes from where the table says: the most recent binary release where there is one. Only SBCL's results decide whether a run passes; each of the others shows its own result. GCL isn't tested, because Quicklisp doesn't support it. No run has failures; the tests skipped are those of random functions that the system lacks or that CL-ISAAC doesn't call on that Lisp. Results for 2.1.2 on 2026-12-26:

| Implementation | System | Version (where it comes from) | Result |
|---|---|---|---|
| [SBCL][] | Linux | 2.6.11 (sbcl.org binary release) | passes: 45 tests, 4 skipped |
| [SBCL][] | Windows | 2.6.11 (sbcl.org installer) | passes: 44 tests, 5 skipped |
| [SBCL][] | macOS | 2.6.11 (Homebrew) | passes: 45 tests, 4 skipped |
| [Clozure CL][] | Linux | 1.14 (GitHub binary release, linuxx8664) | passes: 45 tests, 4 skipped |
| [Clozure CL][] | Windows | 1.14 (GitHub binary release, win64) | passes: 44 tests, 5 skipped |
| [Clozure CL][] | Windows | 1.14 (GitHub binary release, win32) | passes: 44 tests, 5 skipped |
| [ABCL][] | Linux | 1.9.2 (abcl.org binary release) | passes: 42 tests, 7 skipped |
| [ABCL][] | Windows | 1.9.2 (abcl.org binary release) | passes: 39 tests, 10 skipped |
| [ECL][] | Linux | 21.2.1 (Ubuntu's package; ECL publishes no Linux binaries) | passes: 42 tests, 7 skipped |
| [CLASP CL][] | Linux | 3.0.1-432-g90f0ff882 (the Clasp developers' nightly Ubuntu 24.04 package; its releases have no binaries) | passes: 42 tests, 7 skipped |
| [CLISP][] | Linux | 2.49.93+ (Ubuntu's package; CLISP's last release, 2.49, is from 2010) | passes: 42 tests, 7 skipped |
| CMUCL | Linux | 21f (common-lisp.net 32-bit x86 binary release) | passes: 42 tests, 7 skipped |

LispWorks isn't in CI, so its suite is run by hand: 2.1.2 passes on LispWorks 8.1.2 (64-bit) on Windows 11, with 44 tests passed and 5 skipped.

Other implementations, such as [Allegro CL][], aren't tested. On Linux, the BSDs and macOS they seed from `/dev/urandom`; on Windows, `init-kernel-seed` and `init-self-seed` signal an error there.

## SUPPORTING THIS PROJECT

You can support this project by [sponsoring its maintainer](https://github.com/sponsors/thephoeron) through GitHub Sponsors.

## CONTRIBUTING

If you find a bug, or would like CL-ISAAC to work on your platform, please [open an issue](https://github.com/thephoeron/cl-isaac/issues). To contribute, fork the repository and open a pull request.

## AUTHORS

- Doug Hoyte, HCSW: the original library, 2008, under his own copyright notice
- [@thephoeron][] ("the Phoeron" Colin J.E. Lupton, maintainer)
- [@yitzchak](https://github.com/yitzchak) (Tarn W. Burton)
- [@svetlyak40wt](https://github.com/svetlyak40wt) (Alexander Artemenko)
- Claude (Anthropic): the 2.0.x fixes and ISAAC-64 reference match, the cl-falsify test suite, CI, the API documentation, Windows seeding and the operating system's random sources in 2.1.0, and skipping the first block in 2.1.1, orchestrated by [@thephoeron][]

## LICENSE

This library is released under a BSD-like license, copyright 2008 Doug Hoyte, HCSW, and 2013&ndash;2026 the CL-ISAAC Authors.  Please see LICENSE file for more information.

[@thephoeron]: https://github.com/thephoeron
[LispWorks]: https://www.lispworks.com/
[SBCL]: https://www.sbcl.org/
[Allegro CL]: https://franz.com/products/allegrocl/
[Clozure CL]: https://ccl.clozure.com/
[ABCL]: https://abcl.org/
[ECL]: https://common-lisp.net/project/ecl/
[CLISP]: https://clisp.sourceforge.io/
[CLASP CL]: https://github.com/clasp-developers/clasp