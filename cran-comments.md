## Update

This release addresses the NOTE on the CRAN check page:

* Removed the Rd cross-reference to the archived package `xsp`
  (and dropped it from Suggests).

It also fixes a bug where individuals with a constant signal were not removed
before computing periodograms/spectrograms (see NEWS.md), and contains
documentation and infrastructure housekeeping.

## R CMD check results

0 errors | 0 warnings | 0 notes  (R 4.6.1, Linux, --as-cran)

## Reverse dependencies

Checked `phase`, `damr`, `ggetho` and `scopr` (`R CMD check` on their current
CRAN versions against this version): no new problems.
