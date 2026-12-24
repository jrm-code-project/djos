# The quick check for the inner loop: one QEMU boot, one line GREEN or RED (run-tests.lisp --smoke).
# Options go on to run-tests.lisp, such as --accel tcg.
& sbcl --noinform --non-interactive --load "$PSScriptRoot\run-tests.lisp" --end-toplevel-options --smoke @args
exit $LASTEXITCODE
