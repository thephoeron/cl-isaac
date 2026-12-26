# CL-ISAAC API documentation

Optimized Common Lisp implementation of Bob Jenkins' ISAAC-32 and ISAAC-64
algorithms, fast cryptographic random number generators: Indirection,
Shift, Accumulate, Add, and Count.

The API of CL-ISAAC, one page per area. Every exported symbol of the
`cl-isaac` package (nickname `isaac`) has an entry on one of these pages.
Each entry gives:

- its **kind** (function, macro or structure type);
- its **syntax**: lambda list, and what a function returns (→);
- its **arguments and values**;
- the **conditions it signals**, where there are any;
- an **example**, run against the library.

A self-test checks that every exported symbol has an entry with an
example. Each reference page's examples run in order in a fresh image with
CL-ISAAC loaded, and the values (`=>`) and conditions (`;; signals`) shown
are what they gave on SBCL 2.6.11.

| Page | Covers |
|---|---|
| [Guide](guide.md) | Getting started, things to know (Windows, thread safety), security and post-quantum security, FAQ |
| [Seeding](seeding.md) | Making a seeded context: kernel, self, `cl:random` and null seeds; Jenkins' reference output |
| [ISAAC-32](isaac-32.md) | The 32-bit context, drawing numbers with `rand32` and `rand-bits`, the `mix` and `scramble` operators |
| [ISAAC-64](isaac-64.md) | The same for 64-bit words: `rand64`, `rand-bits-64`, `mix64` and `scramble64` |

Conventions used on every page:

- Symbols are written without a package prefix; they are all in
  `cl-isaac`. Examples run in a package that uses `cl-isaac`, except in
  the guide, whose examples write the `isaac:` prefix.
- Hexadecimal output is shown with `format`, so that it can be compared
  with Jenkins' reference files.
- Where an implementation behaves differently in a way that matters, the
  entry says so.

---

CL-ISAAC Algorithm Logo converted to PNG from the original GIF logo for the ISAAC algorithm on [Bob Jenkins' ISAAC-32 and ISAAC-64](http://burtleburtle.net/bob/rand/isaac.html) page.

Copyright &copy; 2008 Doug Hoyte, HCSW; &copy; 2013&ndash;2026, the [CL-ISAAC Authors](https://github.com/thephoeron/cl-isaac#authors). Released under the [BSD Simplified License](https://github.com/thephoeron/cl-isaac/blob/master/LICENSE).

API documentation written by Claude (Anthropic), orchestrated by "the Phoeron" Colin J.E. Lupton.

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
