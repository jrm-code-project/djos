# Gabriel benchmarks: DJOS and SBCL

**DJOS takes 1.4 to 2.8 times as long as SBCL on 15 of these 19 benchmarks, 5 times on PUZZLE, 8 times on BROWSE, and
about 25 times on 2 (FFT and FRPOLY bignum).**

<!-- results -->
Measured 2026-12-23 05:57; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.125 | 0.272 | 2.2x | 0 | 1.5% / 1.4% |
| CTAK | 0.093 | 0.156 | 1.7x | 0 | 0.9% / 0.0% |
| TRTAK | 0.127 | 0.276 | 2.2x | 0 | 0.6% / 1.4% |
| TAKL | 0.836 | 1.86 | 2.2x | 563 | 2.6% / 0.4% |
| STAK | 0.543 | 0.895 | 1.6x | 0 | 1.3% / 0.9% |
| BOYER | 2.53 | 4.58 | 1.8x | 4,071,461 | 1.4% / 1.0% |
| BROWSE | 3.54 | 26.88 | 7.6x | 7,913,038 | 0.9% / 2.3% |
| DERIV | 0.669 | 1.00 | 1.5x | 3,919,986 | 1.3% / 1.2% |
| DDERIV | 0.761 | 1.09 | 1.4x | 4,159,979 | 0.9% / 1.1% |
| DESTRUCTIVE | 0.391 | 1.01 | 2.6x | 689,669 | 4.0% / 0.0% |
| DIV2 (iterative) | 0.370 | 0.689 | 1.9x | 1,919,996 | 2.9% / 2.0% |
| DIV2 (recursive) | 0.585 | 1.09 | 1.9x | 1,919,996 | 1.9% / 0.7% |
| FFT | 0.086 | 2.10 | 24x | 0 | 0.4% / 3.7% |
| FRPOLY (fixnum) | 0.505 | 1.41 | 2.8x | 674,270 | 0.3% / 0.3% |
| FRPOLY (bignum) | 1.37 | 35.25 | 26x | 2,652,921 | 1.5% / 6.0% |
| FRPOLY (float) | 0.784 | 1.56 | 2.0x | 674,261 | 0.9% / 1.5% |
| PUZZLE | 0.739 | 3.86 | 5.2x | 0 | 1.7% / 1.2% |
| TRIANGLE | 39.20 | 90.50 | 2.3x | 185,868 | 6.1% / 0.8% |
| TRAVERSE | 15.36 | 26.00 | 1.7x | 598,945 | 0.7% / 4.6% |
<!-- end of results -->

## What D176, D177 and D181 changed

The table above is after all three decisions (docs/decisions/clc.md). DJOS's time divided by SBCL's, for the benchmarks that changed
most, each column a run of compare.lisp on the same day. Compare ratios, not times: in the D177 run both systems were about 40%
slower than in the others, for a reason not found.

| Benchmark | Before | D176 | D177 | D181 |
| :--- | ---: | ---: | ---: | ---: |
| FFT | 1,447x | 173x | 89x | 24x |
| PUZZLE | 260x | 42x | 25x | 5.2x |
| FRPOLY (float) | 79x | 2.1x | 2.0x | 2.0x |
| TRIANGLE | 7.7x | 7.2x | 2.4x | 2.3x |
| TRAVERSE | 7.4x | 7.2x | 1.8x | 1.7x |
| TAK | 3.5x | 2.2x | 2.2x | 2.2x |
| DESTRUCTIVE | 4.5x | 2.8x | 2.6x | 2.6x |

- **D176:** float `+`, `-`, `*` and comparisons use shared SSE routines, `1+`, `1-` and `zerop` are open-coded, and `aref`
  with two subscripts no longer makes a list of them.
- **D177:** `aref` with one subscript is open-coded for simple vectors, and a structure's accessors in the unit that defines it.
- **D181:** `/`, `eql` and `aref` with two subscripts are open-coded, and `sin` and `cos` no longer use rational arithmetic.

## What is still slow

- **FFT.** About 0.2 ms a transform, nearly all in the butterflies: ten float operations each, every one a call of a routine that
  finds the operands' types at run time. SBCL uses the declared types. `sin` and `cos` still take 0.5 microseconds.
- **PUZZLE.** 760,000 matrix references at 2.5 ns are about half of its time. The rest is not profiled.
- **Bignums (FRPOLY bignum).** `+` took 35 and `*` 48 times SBCL's time in isolation; not profiled.
- **BROWSE.** Not investigated.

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
