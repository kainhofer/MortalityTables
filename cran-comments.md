## R CMD check results

* Local: Windows 11, R 4.5.3, `R CMD check --as-cran`: 0 errors | 0 warnings | 0 notes
* win-builder (R-devel): 0 errors | 0 warnings | 1 note. The NOTE was the
  BugReports URL: since GitLab 19, the issue list `/-/issues` returns 404 to
  clients that do not request HTML. BugReports now points to the equivalent
  `/-/work_items` page, and the local check above confirms that the URL check
  passes.

## Changes in this version

This release fixes a number of calculation errors that were found in a review
of the whole package (e.g. female RP-2014 pension tables used the male
improvement scale, joint-life cohort probabilities ignored the birth year,
mixed tables combined components with different age ranges positionally).
It adds regression and invariant tests under `tests/`, a value range for
tables (`valueRange()`, class `mortalityTable.ageValues`) and the new class
`mortalityTable.joined`. Details are in NEWS.md.

The license changes from GPL (>= 2) to MIT. I am the sole author and copyright
holder of the package.

## Reverse dependencies

LifeInsureR (same maintainer) imports MortalityTables. `R CMD check` of
LifeInsureR 1.0.1 (CRAN) with this version: 0 errors | 0 warnings | 0 notes.
