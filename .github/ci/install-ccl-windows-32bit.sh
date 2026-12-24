#!/bin/bash
# 32-bit Clozure CL on Windows, whose foreign calls differ: the Windows x86 release archive from GitHub.
source "$(dirname "$0")/lib.sh"
V=1.14
SHA=c00e974d8ab8a91fc377ea3150b1e26f97fda94afb017bd8bf5dab79b65a0148
fetch "https://github.com/Clozure/ccl/releases/download/v$V/ccl-$V-windowsx86.zip" ccl.zip
check_sha ccl.zip "$SHA"
unzip -q ccl.zip -d "$LISP_HOME"
make_runner "$LISP_HOME/ccl/wx86cl.exe" --no-init --batch --load FILE --eval '(ccl:quit 1)'
note "32-bit Clozure CL $V on Windows (GitHub release)"
