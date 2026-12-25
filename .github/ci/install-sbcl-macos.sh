#!/bin/bash
# SBCL on macOS: Homebrew's current build, since sbcl.org's newest macOS
# binary is much older.
source "$(dirname "$0")/lib.sh"
brew install --quiet sbcl
make_runner "$(brew --prefix)/bin/sbcl" --non-interactive --no-userinit --load FILE
note "$(sbcl --version) on macOS (Homebrew)"
