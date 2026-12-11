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

All on 2026-12-11, on the submitted source (commit d7e193f):

* local: Windows 11 x64, R 4.5.2, `R CMD check --as-cran` on the tarball with
  `_R_CHECK_CRAN_INCOMING_REMOTE_=true`: Status: 1 NOTE (the one above).
  Tests: [ FAIL 0 | WARN 0 | SKIP 8 | PASS 6706 ]. With `--run-donttest` (on the
  previous commit, which differs only in NEWS.md): the same.
* GitHub Actions (R-CMD-check run 48878210012): ubuntu-latest with R-devel,
  R-release and R-oldrel-1; macos-latest and windows-latest with R-release:
  all Status: OK.
* Linux, small C stacks (GitHub Actions run 48878086764), 0.2.0 against 0.2.1:
  on R 4.3.3 with `ulimit -s 8192`, 0.2.0 fails one 500-gate test with "C stack
  usage is too close to the limit" and 0.2.1 passes; on R-release the full
  suite at `ulimit -s 2730` and the deep-tree tests at `ulimit -s 1536` fail
  twice in 0.2.0 and pass in 0.2.1.
* Sanitizers (GitHub Actions run 48882150329): R-devel built with clang
  ASan+UBSan, R itself instrumented (wch1/r-debug, RDcsan). On 0.2.0 the tests
  print the same "signed integer overflow: 1073741824 * 4" from
  R_integer_times; on 0.2.1 the full suite prints no runtime error and no
  AddressSanitizer report, [ FAIL 0 | WARN 0 | SKIP 8 | PASS 6706 ].

## Reverse dependencies

There are none (`tools::package_dependencies("tidyfault", reverse = TRUE,
which = "all")` is empty).

## Method references

The cut-set algorithm is MOCUS (Fussell and Vesely, 1972); the Description cites
it and the Fault Tree Handbook (Vesely, Goldberg, Roberts and Haasl, 1981,
NUREG-0492). A journal article describing the package is in preparation and
will be added to the Description when it appears.
