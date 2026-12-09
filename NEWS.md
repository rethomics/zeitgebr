# zeitgebr 0.3.8

## Bug fixes

* `periodogram()` and `spectrogram()` now actually remove individuals whose
  variable is constant. Previously they warned but kept them, so
  `periodogram()` returned rows with `NaN` power and `spectrogram()` failed
  with an error from WaveletComp ("time series seems to be constant").
  The warning now lists one removed individual per line.
* `spectrogram()` adds each individual's time origin back with a keyed join
  instead of relying on row order.

## Housekeeping

* Continuous integration moved from Travis CI to GitHub Actions.
* README: new CI badge, CRAN installation instructions, link to the CRAN
  reference manual (the PDF manual is no longer committed to the repository).
* Typo fixes in the documentation; removed dead code in `ls_periodogram()`.
* Tests now check the structure of `periodogram()` output for every method,
  and cover removal of constant individuals.

# zeitgebr 0.3.7

(Tagged on GitHub but never submitted to CRAN; its changes ship in 0.3.8.)

* Removed the Rd cross-reference to the archived package `xsp` and dropped it
  from `Suggests` (CRAN request).
* Documentation regenerated with roxygen2 8.1.1 (package-anchored Rd links).
* Use `TRUE`/`FALSE` instead of `T`/`F`.
