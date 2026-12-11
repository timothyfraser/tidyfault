## Resubmission

This is tidyfault 0.2.1, a patch to 0.2.0. It fixes the issue Prof Ripley
reported on 2026-12-11 from the M1-SAN additional check (macOS arm64, R-devel
built with UBSan), which printed in tests/testthat.Rout:

    arithmetic.c:358:12: runtime error: signed integer overflow: 1073741824 * 4 cannot be represented in type 'int'

The tests still passed. The line came from a test that multiplied integer
columns on purpose (4^16 = 2^32) to show that an older evaluation path
overflowed. That test now counts in doubles and checks that the count exceeds
`.Machine$integer.max`. The fast path for functions not built by `formulate()`
(`quantify_binary_fast()`) now also uses doubles. The package's C++ code is not
involved: the report is in R's own arithmetic, reached from R code in a test.

The release also fixes a problem no CRAN check showed: on R 4.3.3 on Linux, two
tests that evaluate a chain of 500 gates stopped with "C stack usage is too
close to the limit" at the default 8 MB stack. When evaluating a tree runs out
of stack, the tree is now evaluated again with an explicit stack. Results are
identical and ordinary trees are as fast as before.

No test was removed, skipped or shortened; four tests were added, including one
that forces the fallback with `options(expressions = 300)`.

## R CMD check results

0 errors | 0 warnings | 1 note

* Days since last update: 0 (expected for a resubmission of a patch).

## Test environments

All on the submitted tarball, 2026-12-11:

* local: Windows 11 x64, R 4.5.2, `R CMD check --as-cran` with
  `_R_CHECK_CRAN_INCOMING_REMOTE_=true`: Status: OK apart from the note above.
  The full local test suite gives [ FAIL 0 | WARN 0 | SKIP 1 | PASS 7211 ].
* R-hub clang-ubsan and clang-asan: RUN_PENDING

## Reverse dependencies

There are none (`tools::package_dependencies("tidyfault", reverse = TRUE,
which = "all")` is empty).

## Method references

The cut-set algorithm is MOCUS (Fussell and Vesely, 1972); the Description cites
it and the Fault Tree Handbook (Vesely, Goldberg, Roberts and Haasl, 1981,
NUREG-0492). A journal article describing the package is in preparation and
will be added to the Description when it appears.
