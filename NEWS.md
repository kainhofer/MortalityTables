# MortalityTables (development version)
  * Fix female RP2014 pension tables, which used the male improvement scale; fix the
    blue-collar female disabled mortality. Document that the bundled improvement
    scale is Scale MP-2016, not MP-2014.
  * Fix joint-life cohort probabilities, which ignored the requested birth year
  * Joint lives: age differences consistently mean "relative to the first life,
    positive = older" (birth year = first birth year minus the difference).
    Previously, `YOB` + `ageDifferences` and `YOB` + `agesJoint` derived the
    other lives' birth years with the opposite sign, and
    `deathProbabilitiesIndividual()` with only a `YOB` vector used the differences
    to the previous life with the opposite sign. Results change for trended tables
    with these argument forms and for `deathProbabilitiesIndividual(YOB = <vector>)`.
  * Joint lives work for tables not starting at age 0 (probabilities are looked
    up by age), for a single life, and without a birth year (only needed for
    tables that depend on it). `periodDeathProbabilities()` supports `agesJoint`;
    `deathProbabilitiesIndividual()` and `periodDeathProbabilitiesIndividual()`
    have a new `ages` argument. A joint-life table with more tables than lives
    gives an error instead of recycling the age information.
  * Fix cohort probabilities of trend tables with two trends for tables not
    starting at age 0, and for explicit `ages`
  * Observed tables return the correct cohort probabilities for explicitly
    requested `ages` (previously `NA`)
  * `fillAges()` also returns ages that are requested more than once
    (previously `NA` for the repetitions)
  * Period transition probabilities of pension tables use the period (not the
    1975 cohort) retirement probabilities
  * Period probabilities of age-shift tables apply the age shift of each age's
    birth year (previously the unshifted base table was returned)
  * Table loader: if a package is installed in several libraries, only the
    first copy in `.libPaths()` is used (previously all copies were evaluated
    and the last one won); `mortalityTables.list()` returns no duplicates. A
    dataset that cannot be loaded (e.g. because an optional package is missing)
    is skipped with a warning, the other datasets are still loaded.
  * `mT.extrapolateTrendExp()` takes the `age` of the fit. The second positional
    argument is now interpreted as an age, as documented (previously it was a
    vector position, i.e. age + 1 for tables starting at age 0); `idx` still
    works by name, but is deprecated.
  * Validity checks for the table classes (lengths of ages, probabilities,
    trends, improvement factors and observations, unique ages, mixing weights);
    consistent class prototypes
  * Mixed tables now combine their component tables by age (tables with different
    age ranges were combined element by element)
  * Fix `pT.recalculateTotalMortality()`, `mT.round()` for observed tables,
    `generateAgeShift()` for equally spaced birth years, and Makeham-Gompertz
    tables with constant force of mortality
  * `mT.setTrend()` requires a base year and uses trend 0 for ages without trend
  * `lifeTable()` starts at age 0 for tables starting at a higher age, closes the
    table with a single age, and stops if lifecontingencies is not installed
  * `commutationNumbers()` uses `dx = lx * qx`; ages default to 0, 1, ... for a
    numeric vector
  * `mortalityImprovement()` and `lifeTable()` accept an `ages` argument,
    `mortalityComparisonTable()` an `na.rm` argument
  * `setModification()` without a function removes the modification
  * Austrian observed population tables load without the tidyverse
  * pracma, MortalityLaws and lifecontingencies are now suggested packages;
    pracma is no longer imported
  * Add regression tests, documentation fixes

# MortalityTables 2.0.6 (27.12.2025):
  * Switch to MIT license (more permissive)
  * Fix mortality values for EROM G1950

# MortalityTables 2.0.5 (27.10.2023):
  * Fix incorrect ages in Austrian population mortality
  * Update README with examples

# MortalityTables 2.0.4 (19.10.2023):
  * Add new Austrian population mortality tables (2020/22)

# MortalityTables 2.0.3 (24.8.2021):
  * Fix vignette builds

# MortalityTables 2.0.2 (12.12.2020): 
  * Add/fix some sample tables
  * gracefully handle missing suggested packages
  * First version of vignette about international tables

# MortalityTables 2.0.1 (4.9.2020): 
  * Fix performance issues with mortalityTables.list and mortalityTables.load 

# MortalityTables 2.0 (27.8.2020): 
  * Add various convenience functions to derive tables from data
  * implement dimensional information
  * extend plotting capabilities (more flexible)
  * Add more international tables / datasets

# MortalityTables 1.0 (30.3.2018): 
  * Initial Submission to CRAN
