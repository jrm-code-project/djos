# Gabriel benchmarks: DJOS and SBCL

**DJOS takes 1.1 to 2.6 times as long as SBCL on 15 of these 19 benchmarks, 7 times on BROWSE, and 25 to 89 times
on 3 (PUZZLE, FRPOLY bignum, FFT).**

<!-- results -->
Measured 2026-12-23 03:45; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.159 | 0.353 | 2.2x | 0 | 0.7% / 1.7% |
| CTAK | 0.119 | 0.208 | 1.7x | 0 | 13.4% / 1.9% |
| TRTAK | 0.159 | 0.354 | 2.2x | 0 | 0.1% / 0.0% |
| TAKL | 1.07 | 2.32 | 2.2x | 563 | 0.6% / 3.0% |
| STAK | 0.679 | 1.13 | 1.7x | 0 | 0.6% / 5.5% |
| BOYER | 3.54 | 5.86 | 1.7x | 4,071,469 | 0.1% / 2.3% |
| BROWSE | 4.99 | 36.00 | 7.2x | 7,913,038 | 2.7% / 1.0% |
| DERIV | 1.13 | 1.27 | 1.1x | 3,919,987 | 3.5% / 2.7% |
| DDERIV | 1.32 | 1.39 | 1.1x | 4,159,979 | 0.1% / 0.6% |
| DESTRUCTIVE | 0.539 | 1.40 | 2.6x | 689,669 | 1.2% / 0.8% |
| DIV2 (iterative) | 0.552 | 0.879 | 1.6x | 1,919,996 | 1.4% / 0.9% |
| DIV2 (recursive) | 0.855 | 1.37 | 1.6x | 1,919,983 | 3.3% / 0.0% |
| FFT | 0.097 | 8.69 | 89x | 0 | 2.7% / 4.3% |
| FRPOLY (fixnum) | 0.694 | 1.83 | 2.6x | 674,270 | 19.5% / 0.4% |
| FRPOLY (bignum) | 1.87 | 51.00 | 27x | 2,652,772 | 0.7% / 1.0% |
| FRPOLY (float) | 0.980 | 1.98 | 2.0x | 674,261 | 0.1% / 0.8% |
| PUZZLE | 0.950 | 23.50 | 25x | 0 | 0.7% / 0.3% |
| TRIANGLE | 49.28 | 117.5 | 2.4x | 185,049 | 2.7% / 0.8% |
| TRAVERSE | 19.97 | 36.75 | 1.8x | 598,945 | 0.9% / 2.9% |
<!-- end of results -->

## What D176 and D177 changed

The table above is after both decisions (docs/decisions/clc.md). DJOS's time divided by SBCL's, for the benchmarks that changed
most, each column a run of compare.lisp on the same day. Compare ratios, not times: in the last run both systems were about 40%
slower than in the others, for a reason not found.

| Benchmark | Before | D176 | D177 |
| :--- | ---: | ---: | ---: |
| FFT | 1,447x | 173x | 89x |
| PUZZLE | 260x | 42x | 25x |
| FRPOLY (float) | 79x | 2.1x | 2.0x |
| TRIANGLE | 7.7x | 7.2x | 2.4x |
| TRAVERSE | 7.4x | 7.2x | 1.8x |
| TAK | 3.5x | 2.2x | 2.2x |
| DESTRUCTIVE | 4.5x | 2.8x | 2.6x |

- **D176:** float `+`, `-`, `*` and comparisons use shared SSE routines, `1+`, `1-` and `zerop` are open-coded, and `aref`
  with two subscripts no longer makes a list of them.
- **D177:** `aref` with one subscript is open-coded for simple vectors, and a structure's accessors in the unit that defines it.

## What is still slow

- **FFT and PUZZLE.** Not profiled. `aref` is still a call for arrays of floats and for two subscripts.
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
