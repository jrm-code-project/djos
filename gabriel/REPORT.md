# Gabriel benchmarks: DJOS and SBCL

**DJOS takes at most 1.9 times as long as SBCL on all 19 benchmarks, and at most 1.6 times on 15 of them.** BROWSE and FRPOLY
bignum are the closest to 2. Before D234 ten took more than twice as long, FFT 15 times and FRPOLY bignum 18 times.

<!-- results -->
Measured 2026-12-31 07:01; SBCL 2.6.8; QEMU accelerator whpx.

| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |
| :--- | ---: | ---: | ---: | ---: | ---: |
| TAK | 0.122 | 0.159 | 1.3x | 0 | 0.6% / 0.3% |
| CTAK | 0.091 | 0.140 | 1.5x | 0 | 0.3% / 0.3% |
| TRTAK | 0.123 | 0.158 | 1.3x | 0 | 2.1% / 0.3% |
| TAKL | 0.811 | 1.42 | 1.7x | 563 | 0.1% / 1.1% |
| STAK | 0.520 | 0.574 | 1.1x | 0 | 0.4% / 1.7% |
| BOYER | 2.44 | 3.58 | 1.5x | 4,071,461 | 5.6% / 0.0% |
| BROWSE | 3.49 | 6.16 | 1.8x | 7,913,038 | 0.5% / 2.0% |
| DERIV | 0.629 | 0.809 | 1.3x | 3,919,986 | 0.4% / 0.5% |
| DDERIV | 0.734 | 0.902 | 1.2x | 4,159,993 | 1.2% / 0.0% |
| DESTRUCTIVE | 0.374 | 0.637 | 1.7x | 689,678 | 1.9% / 0.6% |
| DIV2 (iterative) | 0.359 | 0.317 | 0.9x | 1,919,996 | 0.4% / 0.3% |
| DIV2 (recursive) | 0.544 | 0.664 | 1.2x | 1,919,996 | 1.6% / 0.9% |
| FFT | 0.082 | 0.095 | 1.2x | 0 | 0.8% / 0.0% |
| FRPOLY (fixnum) | 0.482 | 0.633 | 1.3x | 674,270 | 0.6% / 0.0% |
| FRPOLY (bignum) | 1.30 | 2.48 | 1.9x | 2,652,921 | 1.8% / 0.0% |
| FRPOLY (float) | 0.741 | 0.859 | 1.2x | 674,269 | 0.3% / 0.5% |
| PUZZLE | 0.714 | 0.840 | 1.2x | 0 | 0.2% / 0.0% |
| TRIANGLE | 37.46 | 54.50 | 1.5x | 185,868 | 0.0% / 0.5% |
| TRAVERSE | 14.80 | 21.25 | 1.4x | 598,945 | 0.9% / 1.2% |
<!-- end of results -->

## What D234 changed

DJOS's time divided by SBCL's before it (2026-12-23) and after. docs/decisions/clc.md describes the changes.

| Benchmark | Before | After | What helped most |
| :--- | ---: | ---: | :--- |
| FRPOLY (bignum) | 18x | 1.9x | sums and products of bignums digit by digit in place |
| FFT | 15x | 1.2x | loops on floats and vectors in registers |
| PUZZLE | 5.1x | 1.2x | the same, and a matrix's dimensions in its header |
| FRPOLY (fixnum) | 2.8x | 1.3x | tests as jumps, integer comparison without calls |
| BROWSE | 2.7x | 1.8x | `append`, `nconc` and `last` without argument lists |
| DESTRUCTIVE | 2.5x | 1.7x | `nconc` and `last`; no section for a store of an immediate |
| TRIANGLE | 2.3x | 1.5x | tests as jumps, operands in registers |
| TAK, TRTAK, TAKL | 2.2x | 1.3x, 1.3x, 1.7x | tests as jumps, arguments left where the caller pushed them |

Earlier runs of the same day gave FRPOLY bignum 1.97 to 2.3 times before its multiplication's last change, and BROWSE 1.9 to 2.0.

`bench.lisp` now uninterns the symbols BROWSE makes with GENTEMP, on both systems. With DJOS twice as fast, a batch
made enough of them, with their property lists, to exhaust the guest's heap in later benchmarks.

## What D176 to D183 changed

DJOS's time divided by SBCL's, for the benchmarks that changed most, each column a run of compare.lisp on the same day.
Compare ratios, not times: in the D177 run both systems were about 40% slower than in the others, for a reason not found.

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

- **BROWSE.** In a profile a fifth of its time is the kernel's zeroing of memory for new conses, another fifth is MATCH.
- **FRPOLY bignum.** The product of two bignums is a fifth of its time. Digits have 30 bits; with 60 there would be a quarter of the steps.
- **TAKL and DESTRUCTIVE** are loops over lists. Runs cover only loops with vectors or floats, so these load their variables from
  the frame in each iteration.
- **What the benchmarks don't show.** Double-floats and specialised arrays are not in them, and loops on these are not run in
  registers.

## How it was measured

- `sbcl --dynamic-space-size 4096 --noinform --non-interactive --load gabriel/compare.lisp` repeats it (five
  minutes) and replaces the first table only; the rest of this file is written by hand.
- Both systems compile the same `gabriel.lisp` and `bench.lisp` with their own `compile-file`, at default
  optimization settings, and run them one after the other, never side by side.
- A benchmark is repeated until a batch lasts at least 0.2 s, then five batches are timed. The times are the best batch
  of two passes; drift is the difference between the two passes' medians. SBCL's passes are before and
  after DJOS's.
- **DJOS runs in a 4 GiB QEMU guest and SBCL on Windows on the same machine** (AMD Ryzen AI 9 HX PRO 370), so the
  ratios include the cost of virtualization, which was not measured separately.
- DJOS's clock ticks once a millisecond, at most about 0.5% of a batch.
- FRPOLY, PUZZLE, TRIANGLE, DERIV and FFT were checked to compute the same results on both. FFT's
  input is all zeros, as in the original suite.
- cl-bench's FPRINT, FREAD and TPRINT, which time file and terminal output, are left out.
