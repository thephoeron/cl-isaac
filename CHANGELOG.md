# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog][], and this project adheres to [Semantic Versioning][].

## [Unreleased]

## [2.1.2] - 2026-12-26

### Fixed

- `init-self-seed` with a COUNT of 0 or less ran no rounds, so it returned the null seed's context after its first block: fully predictable. It now signals a `type-error` unless COUNT is a positive real number.
- The seeds no longer catch errors from making an ISAAC-64 context. Had one been caught, three seeds would have quietly returned an ISAAC-32 context, and `init-self-seed` would have returned `nil`.

### Changed

- The generators, `rand32`, `rand64` and the seeding scrambles have type declarations. On SBCL 2.6.11 on x86-64 Linux, ISAAC-32 is about 40% faster and ISAAC-64 about 60% faster; on Clozure CL 1.14, ISAAC-32 is about 2.4 times as fast. Output is unchanged.
- Every exported function and macro in `isaac-32.lisp` and `isaac-64.lisp` has a docstring.
- The README no longer lists platforms last tested on 1.0.x or makes speed claims that no longer hold; the guide's FAQ gives measured speeds instead. Jenkins' $1000 prize is described as what it was: for a challenge he set in 1998.
- A benchmark, in `benchmark/`, measures how fast CL-ISAAC generates words, and how fast Jenkins' C reference code does on the same machine, so the speeds in the guide's FAQ can be reproduced. His code isn't included: its README links to his files and says how to build them.
- `.gitignore` covers compiled files from LispWorks, ECL, CLISP, ABCL and Clasp.

### Removed

- `test-self-seed-64`, an unused internal function that wrote a file.

## [2.1.1] - 2026-12-25

### Security

- `init-kernel-seed` and `init-self-seed` throw away the first block of output after seeding. Aumasson (2006, IACR ePrint 2006/438) found sets of weak states in which that block is biased, and in one of which the state can be recovered from it; his analysis covers only that block. Their output differs from 2.1.0's, which was never reproducible. `init-null-seed`, `init-common-lisp-random-seed` and `scramble` are unchanged, so they still match Jenkins' reference output.

### Added

- A security section in the guide: the published attacks on ISAAC, what CL-ISAAC does about them, and what can and can't be said about post-quantum security.
- Tests that the secure seeds skip their first block.

### Fixed

- The guide credited Aumasson with a distinguishing attack. It was Paul and Preneel's, and Aumasson showed it was made against an incorrect version of ISAAC.
- The README's FAQ quoted an old claim from Jenkins' site that no way is known to break RC4. RC4 has since been broken, and RFC 7465 prohibits it in TLS.
- The copyright notices didn't match the commit history: they began in 2014, or 2023 in the docs, and ended in 2022 or 2023, and they named only "the Phoeron" Colin J.E. Lupton and Doug Hoyte. Each notice now gives the years its file has commits, held by the CL-ISAAC Authors, who are listed in the README. Doug Hoyte's 2008 notice is unchanged.

## [2.1.0] - 2026-12-24

### Added

- `init-kernel-seed` and `init-self-seed` work on Windows, on LispWorks, SBCL, Clozure CL and ABCL. The first three call `ProcessPrng`, or `BCryptGenRandom` where Windows lacks it, through their own foreign function interfaces, and ABCL uses Java's `SecureRandom`, so there are no new dependencies. Samuel Jimenez reported the problem and proposed a first solution in #5.
- Tests of every random source, and CI jobs on Windows (SBCL, ABCL, and Clozure CL in 64 and 32 bits) and macOS (SBCL).

### Changed

- On Linux, the BSDs and macOS, LispWorks, SBCL and Clozure CL seed from `getentropy`, which needs no device file, and on Linux waits until the kernel's random number generator is ready. They read `/dev/urandom` only where `getentropy` is absent. Other Lisps still read `/dev/urandom`.
- `/dev/arandom` is no longer tried.
- The test suite is in `tests/` instead of `test/`. Its system is still `cl-isaac/test`.
- The API docs show what each function returns and more of the errors signalled, and the README links to them instead of repeating part of them.

### Fixed

- The README named `bt2:with-lock`, which does not exist, instead of `bt2:with-lock-held`, and its 512-bit token was padded to 64 hexadecimal digits instead of 128.

### Security

- No device path is opened on Windows. `/dev/arandom` and `/dev/urandom` name ordinary files there, so a user able to create one could have chosen the seed.

## [2.0.3] - 2026-12-23

### Fixed

- The system definitions gave gitlab.common-lisp.net as the source repository and bug tracker, but development is on GitHub. `:source-control` and `:bug-tracker` now point there, and `:homepage` points to the GitHub Pages site. No code has changed.

## [2.0.2] - 2026-12-14

### Added

- GitHub Actions CI on seven implementations (SBCL, Clozure CL, ECL, ABCL, Clasp, CLISP and CMUCL), each from its most recent binary release. The test suite passes on all seven.

### Fixed

- The two API documentation self-tests failed on CLISP, which rejects `:external-format :utf-8`. They now read `docs/` with `uiop:*utf-8-external-format*`. (#19)

## [2.0.1] - 2026-12-12

### Added

- API documentation in `docs/`, in the style of [cl-falsify][]: one page per area, with an entry for every exported symbol giving its kind, syntax, arguments and values, the conditions it signals and an example checked on SBCL 2.6.11. A guide page keeps the getting-started recipes and FAQ, and adds notes on Windows, thread safety, copying contexts and ISAAC's security.
- A self-test that fails when an exported symbol has no entry in `docs/`, or its entry has no example.

### Changed

- `docs/README.md` is now the index of the API documentation. The Jekyll configuration is unchanged.

## [2.0.0] - 2026-12-12

### Changed

- **Breaking for saved 64-bit seeds:** ISAAC-64 now matches Bob Jenkins' reference `isaac64.c`. Before, its output differed from the first word, so every value it produces changes, and a saved ISAAC-64 seed replays to different numbers. ISAAC-32 output is unchanged.
- Unit tests migrated from [Parachute][] to [cl-falsify][], with known-answer tests for both algorithms against Jenkins' reference output.
- `CL-ISAAC` no longer uses `CL-USER`.
- Docstrings for `INIT-KERNEL-SEED` and `INIT-SELF-SEED` say that they signal an error on Windows, which has no `/dev/urandom` or `/dev/random`.
- The docstring for `INIT-COMMON-LISP-RANDOM-SEED` says that it is not for cryptographic use: on SBCL the initial `*RANDOM-STATE*` is the same at every start.

### Fixed

- Error "The value -1 is not of type (UNSIGNED-BYTE 64) when setting slot CL-ISAAC::RANDCNT of structure CL-ISAAC:ISAAC64-CTX".

  This error happened when you set optimization policy `SAFETY > 0` in SBCL.
  
  Closes issue https://github.com/thephoeron/cl-isaac/issues/12.
- ISAAC-64: step 0 of the mix was missing its NOT, and both table lookups used the wrong shift (`ind()` in `isaac64.c` indexes 8-byte words).
- Registers `B` and `C` now wrap at 32 or 64 bits as in Jenkins' code. Before, `B` grew past its slot type, which signalled a `TYPE-ERROR` on SBCL at `SAFETY > 0` and silently held a bignum elsewhere.
- `COPY-ISAAC-CTX` and `COPY-ISAAC64-CTX` now copy the state vectors, so a copy no longer shares state with the original.
- `JENKINS-OUTPUT-64` and the 64-bit self test are no longer limited to `:x86-64`, so they exist on every implementation.

### Removed

- The unused Prove suite in `t/`.

## [1.0.8] - 2023-06-21

### Added

- Support for [Parachute][] unit testing framework
- Package exports for all generated struct functions, for `ISAAC-CTX` and `ISAAC64-CTX`
- Fine-grained unit tests for ISAAC-32 and ISAAC-64 algorithms
- TRIVIAL-FEATURES to test system dependencies
- CHANGELOG.md file following [Keep a Changelog][] format

### Fixed

- Inline type declaration errors for SBCL on Windows and Linux when compiler restriction policies set type safety to 2 or 3

### Changed

- CL-ISAAC API unit tests migrated from [Prove][] to [Parachute][]
- Quick Recipes refactored for more idiomatic Common Lisp
- Function reference and quick recipes copied to project documentation and revised
- GitHub Pages config file updated with new template, project logo, and project metadata
- README.md updated to reflect changes for latest version

### Removed

- Support for [Prove][] unit testing framework

## [1.0.7] - 2022-08-14

### Changed

- Project metadata
- Copyright headers in all source-files
- README

## [1.0.6] - 2022-03-06

### Added

- 64-bit support for ECL and CLISP

### Fixed

- Use 8-bit mask for array index in ISAAC-64 algorithms to avoid overflow

## [1.0.4] - 2014-04-10

### Added

- function `INIT-SELF-SEED` to support stronger cryptographic randomization

## [1.0.3] - 2014-03-20

### Changed

- Available in the March 2014 Quicklisp update

[Prove]: https://github.com/fukamachi/prove
[Parachute]: https://github.com/Shinmera/parachute
[cl-falsify]: https://github.com/thephoeron/cl-falsify
[Keep a Changelog]: https://keepachangelog.com/en/1.0.0/
[Semantic Versioning]: https://semver.org/spec/v2.0.0.html
