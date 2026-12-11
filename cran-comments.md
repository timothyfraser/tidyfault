## Submission

This updates tidyfault from 0.1.0 (on CRAN since 2026-10-24) to 0.2.0. Trees
can now hold NOT, XOR and voting gates and house events; event names no longer
have to be R names; the top-event probability is exact; minimal cut sets are
found bottom-up in C++ or, for very large trees, from a binary decision diagram;
each basic event can have its own life distribution. NEWS.md lists every change.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

All on the submitted tarball, 2026-12-10:

* local: Windows 11 x64, R 4.5.2, `R CMD check --as-cran --run-donttest` with
  `_R_CHECK_CRAN_INCOMING_REMOTE_=true` and `-Wall -Wextra -pedantic`:
  Status: OK.
* win-builder: R-devel (2026-12-09 r91045 ucrt): Status: OK.
* win-builder: R-release 4.6.2 (2026-10-29 ucrt): Status: OK.
* mac-builder: R 4.6.1 Patched (2026-07-27 r90311), aarch64-apple-darwin23:
  Status: OK.
* GitHub Actions (R-CMD-check run 48677150350): ubuntu-latest with R-devel,
  R-release and R-oldrel-1; macos-latest and windows-latest with R-release:
  all OK.
* R-hub (run 48674974549): clang-asan, clang-ubsan, intel and donttest all
  succeeded. Under valgrind the check gives Status: OK and the tests
  "ERROR SUMMARY: 0 errors"; the only valgrind reports come from the plotting
  examples and lie inside libpango, libfontconfig and libglib, not in
  tidyfault's code.

## Notes

* The tests take under 3 minutes on win-builder (159 s on R-release, 164 s on
  R-devel) and 41 s on mac-builder; on win-builder the examples take 15 s and
  the vignettes 19 s at most.

## Reverse dependencies

There are none (`tools::package_dependencies("tidyfault", reverse = TRUE,
which = "all")` is empty).

## Method references

The cut-set algorithm is MOCUS (Fussell and Vesely, 1972); the Description cites
it and the Fault Tree Handbook (Vesely, Goldberg, Roberts and Haasl, 1981,
NUREG-0492). A journal article describing the package is in preparation and
will be added to the Description when it appears.
