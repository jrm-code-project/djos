# Gabriel benchmarks: DJOS and SBCL

**DJOS takes 1.4 to 2.8 times as long as SBCL on 16 of these 19 benchmarks, 5 times on PUZZLE, 18 times on
FRPOLY bignum and about 25 times on FFT.**

<!-- results -->
Measured 2026-12-23 06:32; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.126 | 0.270 | 2.1x | 0 | 2.2% / 0.7% |
| CTAK | 0.093 | 0.165 | 1.8x | 0 | 0.7% / 0.0% |
| TRTAK | 0.127 | 0.281 | 2.2x | 0 | 1.5% / 0.7% |
| TAKL | 0.823 | 1.85 | 2.2x | 563 | 1.2% / 0.8% |
| STAK | 0.533 | 0.887 | 1.7x | 0 | 1.3% / 1.8% |
| BOYER | 2.55 | 4.75 | 1.9x | 4,071,461 | 1.2% / 1.6% |
| BROWSE | 3.50 | 9.81 | 2.8x | 7,913,038 | 0.0% / 5.9% |
| DERIV | 0.663 | 1.02 | 1.5x | 3,919,986 | 3.1% / 0.8% |
| DDERIV | 0.770 | 1.11 | 1.4x | 4,159,979 | 3.7% / 1.7% |
| DESTRUCTIVE | 0.387 | 0.980 | 2.5x | 689,669 | 1.8% / 5.1% |
| DIV2 (iterative) | 0.378 | 0.686 | 1.8x | 1,919,996 | 1.9% / 1.4% |
| DIV2 (recursive) | 0.572 | 1.04 | 1.8x | 1,919,996 | 1.1% / 3.7% |
| FFT | 0.085 | 2.30 | 27x | 0 | 0.7% / 0.7% |
| FRPOLY (fixnum) | 0.507 | 1.44 | 2.8x | 674,270 | 2.4% / 0.5% |
| FRPOLY (bignum) | 1.38 | 25.25 | 18x | 2,652,921 | 0.8% / 58.5% |
| FRPOLY (float) | 0.746 | 1.59 | 2.1x | 674,261 | 1.7% / 3.4% |
| PUZZLE | 0.740 | 3.69 | 5.0x | 0 | 1.3% / 1.7% |
| TRIANGLE | 39.03 | 92.00 | 2.4x | 185,868 | 1.9% / 1.1% |
| TRAVERSE | 15.36 | 26.00 | 1.7x | 598,945 | 2.6% / 1.4% |
<!-- end of results -->

## What D176, D177, D181 and D182 changed

The table above is after all four decisions (docs/decisions/clc.md). DJOS's time divided by SBCL's, for the benchmarks that changed
most, each column a run of compare.lisp on the same day. Compare ratios, not times: in the D177 run both systems were about 40%
slower than in the others, for a reason not found.

| Benchmark | Before | D176 | D177 | D181 | D182 |
| :--- | ---: | ---: | ---: | ---: | ---: |
| FFT | 1,447x | 173x | 89x | 24x | 27x |
| FRPOLY (bignum) | | | | 26x | 18x |
| BROWSE | | | | 7.6x | 2.8x |
| PUZZLE | 260x | 42x | 25x | 5.2x | 5.0x |
| FRPOLY (float) | 79x | 2.1x | 2.0x | 2.0x | 2.1x |
| TRIANGLE | 7.7x | 7.2x | 2.4x | 2.3x | 2.4x |
| TRAVERSE | 7.4x | 7.2x | 1.8x | 1.7x | 1.7x |
| TAK | 3.5x | 2.2x | 2.2x | 2.2x | 2.1x |
| DESTRUCTIVE | 4.5x | 2.8x | 2.6x | 2.6x | 2.5x |

- **D176:** float `+`, `-`, `*` and comparisons use shared SSE routines, `1+`, `1-` and `zerop` are open-coded, and `aref`
  with two subscripts no longer makes a list of them.
- **D177:** `aref` with one subscript is open-coded for simple vectors, and a structure's accessors in the unit that defines it.
- **D181:** `/`, `eql` and `aref` with two subscripts are open-coded, and `sin` and `cos` no longer use rational arithmetic.
- **D182:** `+`, `-`, `*` and the like with more than two arguments are open-coded, and so are `aref` and `char` of simple strings and
  `string` of a symbol. FFT did not change: run in turn, the compilers before and after it both gave 2.1 ms at best.

## What is still slow

- **FFT.** About 0.2 ms a transform, nearly all in the butterflies: ten float operations each, every one a call of a routine that
  finds the operands' types at run time. SBCL uses the declared types. `sin` and `cos` still take 0.5 microseconds.
- **PUZZLE.** 760,000 matrix references at 2.5 ns are about half of its time. The rest is not profiled.
- **Bignums (FRPOLY bignum).** 25,000 multiplications at about 0.5 microseconds are half of its time. Digits have 30 bits, so a product takes
  about four times the steps it would with 64. The drift of 58% is a slow stretch that comes once, before D182 too, and ends
  with a collection; its cause was not found.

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
