#!/bin/bash
# ABCL on Windows: the same release as on Linux, since it runs on Java.
exec bash "$(dirname "$0")/install-abcl.sh"
