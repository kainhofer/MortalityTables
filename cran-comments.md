## R CMD check results

* Local: Windows 11, R 4.5.3, `R CMD check --as-cran`: 0 errors | 0 warnings | 0 notes
* win-builder (R-devel): 0 errors | 0 warnings | 0 notes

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

## Note for the next version: attach() in mortalityTables.load()

From version 2.1.0 on, `R CMD check` reports a call to `attach()`. It is
intentional: `mortalityTables.load()` evaluates the table definition scripts in
private environments and puts only the resulting tables into a separate
environment, `"MortalityTables:tables"`, on the search path. That environment is
created only when the user explicitly loads tables, holds nothing else, never
masks objects in the user's workspace, and is removed in `.onDetach()` and
`.onUnload()`. Previous versions evaluated the scripts in the global
environment; the attached environment replaces that, so the package no longer
writes to the user's workspace.
