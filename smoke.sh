#!/bin/sh
# The quick check for the inner loop: one QEMU boot, one line GREEN or RED (run-tests.lisp --smoke).
# Options go on to run-tests.lisp, such as --accel tcg.
exec sbcl --noinform --non-interactive --load "$(dirname "$0")/run-tests.lisp" --end-toplevel-options --smoke "$@"
