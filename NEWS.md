# reservesens 0.1.0

* Added cumulative-to-incremental triangle conversion.
* Added analytical Mack reserve sensitivities by claim cell and reserve year.
* Centralized volume-weighted reserve recalculation for finite claim changes.
* Added full reserve recalculation after a finite incremental claim change.
* Added 3-D sensitivity and finite-change approximation plots.
* Added base-R tests for conversion, finite-difference verification, finite
  changes, and invalid inputs.
* Added a reproducible `Rprof()` script for inspecting sensitivity runtime.
