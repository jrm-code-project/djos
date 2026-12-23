# Gabriel benchmarks: DJOS and SBCL

**DJOS takes 1.4 to 2.8 times as long as SBCL on 16 of these 19 benchmarks, 5 times on PUZZLE, 18 times on
FRPOLY bignum and 15 times on FFT.**

<!-- results -->
Measured 2026-12-23 07:12; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.121 | 0.267 | 2.2x | 0 | 0.8% / 5.5% |
| CTAK | 0.090 | 0.151 | 1.7x | 0 | 0.5% / 2.9% |
| TRTAK | 0.121 | 0.267 | 2.2x | 0 | 0.3% / 1.8% |
| TAKL | 0.804 | 1.77 | 2.2x | 563 | 1.0% / 0.4% |
| STAK | 0.516 | 0.855 | 1.7x | 0 | 0.2% / 0.5% |
| BOYER | 2.45 | 4.39 | 1.8x | 4,071,461 | 6.3% / 0.7% |
| BROWSE | 3.38 | 9.22 | 2.7x | 7,913,038 | 3.9% / 2.3% |
| DERIV | 0.631 | 0.977 | 1.5x | 3,919,986 | 3.0% / 2.4% |
| DDERIV | 0.738 | 1.10 | 1.5x | 4,159,993 | 0.8% / 0.7% |
| DESTRUCTIVE | 0.377 | 0.953 | 2.5x | 689,669 | 4.1% / 1.2% |
| DIV2 (iterative) | 0.357 | 0.654 | 1.8x | 1,919,996 | 0.8% / 1.8% |
| DIV2 (recursive) | 0.554 | 1.04 | 1.9x | 1,919,996 | 1.9% / 0.4% |
| FFT | 0.083 | 1.20 | 15x | 0 | 0.9% / 60.3% |
| FRPOLY (fixnum) | 0.488 | 1.36 | 2.8x | 674,270 | 0.1% / 0.9% |
| FRPOLY (bignum) | 1.31 | 23.81 | 18x | 2,652,921 | 2.1% / 0.5% |
| FRPOLY (float) | 0.747 | 1.48 | 2.0x | 674,269 | 1.8% / 2.6% |
| PUZZLE | 0.709 | 3.64 | 5.1x | 0 | 7.3% / 0.4% |
| TRIANGLE | 37.04 | 86.75 | 2.3x | 185,868 | 0.8% / 0.0% |
| TRAVERSE | 14.76 | 25.50 | 1.7x | 598,945 | 1.7% / 6.1% |
<!-- end of results -->

## What D176 to D183 changed

The table above is after all five decisions (docs/decisions/clc.md). DJOS's time divided by SBCL's, for the benchmarks that changed
most, each column a run of compare.lisp on the same day. Compare ratios, not times: in the D177 run both systems were about 40%
slower than in the others, for a reason not found.

| Benchmark | Before | D176 | D177 | D181 | D182 | D183 |
| :--- | ---: | ---: | ---: | ---: | ---: | ---: |
| FFT | 1,447x | 173x | 89x | 24x | 27x | 15x |
| FRPOLY (bignum) | | | | 26x | 18x | 18x |
| BROWSE | | | | 7.6x | 2.8x | 2.7x |
| PUZZLE | 260x | 42x | 25x | 5.2x | 5.0x | 5.1x |
| FRPOLY (float) | 79x | 2.1x | 2.0x | 2.0x | 2.1x | 2.0x |
| TRIANGLE | 7.7x | 7.2x | 2.4x | 2.3x | 2.4x | 2.3x |
| TRAVERSE | 7.4x | 7.2x | 1.8x | 1.7x | 1.7x | 1.7x |
| TAK | 3.5x | 2.2x | 2.2x | 2.2x | 2.1x | 2.2x |
| DESTRUCTIVE | 4.5x | 2.8x | 2.6x | 2.6x | 2.5x | 2.5x |

- **D176:** float `+`, `-`, `*` and comparisons use shared SSE routines, `1+`, `1-` and `zerop` are open-coded, and `aref`
  with two subscripts no longer makes a list of them.
- **D177:** `aref` with one subscript is open-coded for simple vectors, and a structure's accessors in the unit that defines it.
- **D181:** `/`, `eql` and `aref` with two subscripts are open-coded, and `sin` and `cos` no longer use rational arithmetic.
- **D182:** `+`, `-`, `*` and the like with more than two arguments are open-coded, and so are `aref` and `char` of simple strings and
  `string` of a symbol. FFT did not change: run in turn, the compilers before and after it both gave 2.1 ms at best.
- **D183:** declared float variables are checked, and an expression of floats is computed in XMM registers.

## What is still slow

- **FFT.** About 0.12 ms a transform. DJOS does not store an array's float element type, so every element is tested, and each of
  a butterfly's six expressions and four stores is a section of its own. `sin` and `cos` take 0.5 microseconds. The drift
  of 60% is the slow stretch described under bignums.
- **PUZZLE.** 760,000 matrix references at 2.5 ns are about half of its time. The rest is not profiled.
- **Bignums (FRPOLY bignum).** 25,000 multiplications at about 0.5 microseconds are half of its time. Digits have 30 bits, so a product takes
  about four times the steps it would with 64. In some runs there
  is a slow stretch that comes once, before D182 too, and ends with a collection; its cause was not found.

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
