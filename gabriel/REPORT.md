# Gabriel benchmarks: DJOS and SBCL

**DJOS takes 1.5 to 3 times as long as SBCL on 13 of these 19 benchmarks, 7 to 9 times on 3 (BROWSE,
TRIANGLE, TRAVERSE), and 29 to 173 times on 3 (FRPOLY bignum, PUZZLE, FFT).**

<!-- results -->
Measured 2026-12-23 01:58; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.116 | 0.255 | 2.2x | 0 | 2.7% / 0.4% |
| CTAK | 0.085 | 0.148 | 1.7x | 0 | 0.1% / 0.7% |
| TRTAK | 0.116 | 0.251 | 2.2x | 0 | 2.5% / 0.4% |
| TAKL | 0.765 | 1.66 | 2.2x | 563 | 2.0% / 2.3% |
| STAK | 0.490 | 0.836 | 1.7x | 0 | 0.6% / 0.9% |
| BOYER | 2.29 | 4.20 | 1.8x | 4,071,461 | 6.5% / 0.7% |
| BROWSE | 3.18 | 27.63 | 8.7x | 7,913,038 | 3.0% / 3.2% |
| DERIV | 0.607 | 0.938 | 1.5x | 3,919,986 | 1.6% / 0.4% |
| DDERIV | 0.703 | 1.02 | 1.5x | 4,159,993 | 1.4% / 0.0% |
| DESTRUCTIVE | 0.354 | 0.988 | 2.8x | 689,678 | 0.0% / 0.0% |
| DIV2 (iterative) | 0.344 | 0.639 | 1.9x | 1,919,996 | 0.2% / 0.3% |
| DIV2 (recursive) | 0.519 | 0.949 | 1.8x | 1,919,996 | 0.1% / 0.4% |
| FFT | 0.077 | 13.31 | 173x | 0 | 0.1% / 1.4% |
| FRPOLY (fixnum) | 0.452 | 1.30 | 2.9x | 674,270 | 1.7% / 0.0% |
| FRPOLY (bignum) | 1.23 | 35.25 | 29x | 2,652,921 | 0.8% / 1.8% |
| FRPOLY (float) | 0.699 | 1.44 | 2.1x | 674,269 | 1.3% / 0.3% |
| PUZZLE | 0.686 | 29.00 | 42x | 0 | 0.1% / 0.4% |
| TRIANGLE | 35.38 | 256.0 | 7.2x | 185,868 | 0.6% / 0.4% |
| TRAVERSE | 14.04 | 101.5 | 7.2x | 598,945 | 0.2% / 0.5% |
<!-- end of results -->

## What D176 changed

The table above is after decision D176 (docs/decisions/clc.md). The benchmarks it changed most, in milliseconds, measured the
same way on the same day:

| Benchmark | Before | After | DJOS / SBCL before | After |
| :--- | ---: | ---: | ---: | ---: |
| FFT | 110.5 | 13.31 | 1,447x | 173x |
| FRPOLY (float) | 54.75 | 1.44 | 79x | 2.1x |
| PUZZLE | 176.5 | 29.00 | 260x | 42x |
| TAK | 0.414 | 0.255 | 3.5x | 2.2x |
| TRTAK | 0.414 | 0.251 | 3.5x | 2.2x |
| DESTRUCTIVE | 1.57 | 0.988 | 4.5x | 2.8x |

Float `+`, `-`, `*` and comparisons use shared SSE routines, `1+`, `1-` and `zerop` are open-coded, and `aref` with
two subscripts no longer makes a list of them.

## What is still slow

- **FFT and PUZZLE.** Not profiled since. `aref` is a full call with one subscript and with two.
- **Bignums (FRPOLY bignum).** `+` took 35 and `*` 48 times SBCL's time in isolation; not profiled.
- **Not investigated:** BROWSE, TRIANGLE and TRAVERSE. Structure accessors are full calls that check their argument through
  more calls.

## How it was measured

- `sbcl --dynamic-space-size 4096 --noinform --non-interactive --load gabriel/compare.lisp` repeats it (three
  minutes) and replaces the first table only; the rest of this file is written by hand.
- Both systems compile the same `gabriel.lisp` and `bench.lisp` with their own `compile-file`, at default
  optimization settings, and run them one after the other, never side by side.
- A benchmark is repeated until a batch lasts at least 0.2 s, then five batches are timed. The times are the best batch
  of two passes; drift is the difference between the two passes' medians. SBCL's passes are before and
  after DJOS's.
- **DJOS runs in a 16 GiB QEMU guest and SBCL on Windows on the same machine** (AMD Ryzen AI 9 HX PRO 370), so the
  ratios include the cost of virtualization, which was not measured separately.
- DJOS's clock ticks once a millisecond, at most about 0.5% of a batch.
- FRPOLY, PUZZLE, TRIANGLE, DERIV and FFT were checked to compute the same results on both. FFT's
  input is all zeros, as in the original suite.
- cl-bench's FPRINT, FREAD and TPRINT, which time file and terminal output, are left out.
