#!/bin/bash
# SBCL on Windows: the x86-64 installer from sbcl.org's download page.
source "$(dirname "$0")/lib.sh"
V=2.6.11
SHA=6e95e95b6b86f479d91d72b58cd4d693d9cce734320f1875f8c88703364bc4e4
fetch "https://downloads.sourceforge.net/project/sbcl/sbcl/$V/sbcl-$V-x86-64-windows-binary.msi" sbcl.msi
check_sha sbcl.msi "$SHA"
# An administrative install only unpacks the files, here under LISP_HOME.
MSYS_NO_PATHCONV=1 msiexec.exe /a "$(cygpath -w sbcl.msi)" /qn TARGETDIR="$(cygpath -w "$LISP_HOME/sbcl")"
EXE=$(find "$LISP_HOME/sbcl" -iname sbcl.exe | head -1)
CORE=$(find "$LISP_HOME/sbcl" -iname sbcl.core | head -1)
make_runner env SBCL_HOME="$(cygpath -m "$(dirname "$CORE")")" "$EXE" --core "$(cygpath -m "$CORE")" --non-interactive --no-userinit --load FILE
note "SBCL $V on Windows (sbcl.org installer)"
