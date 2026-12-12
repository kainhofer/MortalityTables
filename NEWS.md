# MortalityTables (development version):
  * Translated plots: the default axis labels and legend titles of
    `plotMortalityTables()`, `plotMortalityTableComparisons()` and
    `plotMortalityTrend()` are English, or German in a German R session
    (previously always German). The option `MortalityTables.lang` (R >= 4.2.0)
    sets the language of plots independently of the session language, e.g.
    `options(MortalityTables.lang = "de")` to keep the German labels or to
    create German and English charts from one script. See the section
    "Language of plots" in `?MortalityTables`.
  * Generated parts of table names (", YOB 1970" of `getCohortTable()`,
    ", Period 2020" of `getPeriodTable()`, " scaled" of `mT.scaleProbs()`,
    ", smoothed" of `whittaker.mortalityTable()` and the default names of
    parametric tables) are shown in the plot language. The stored name (slot
    `name`) is unchanged and stays English. In the `group` column of
    `makeQxDataFrame()`, these parts are translated as well.
  * Errors, warnings and validity messages are translatable (German
    translation included) and follow R's message language. Several messages
    were reworded as whole sentences; they no longer start with the name of the
    function, which R shows anyway.
  * The `legend.title` argument of the plot functions has no default value in
    the signature any more (the translated default is used if it is missing).
  * Table loader: `mortalityTables.load()` and `pensionTables.load()` no longer
    write to the global environment. Each table script runs in its own
    environment, and only the tables it defines are kept, in the environment
    `"MortalityTables:tables"` on the search path. It is created when the first
    dataset is loaded and removed when the package is detached or unloaded.
    **Loaded tables can still be used by name, but they no longer appear in
    `ls()` and are not saved with the workspace.** An object of the same name
    in the workspace masks a loaded table instead of being overwritten by it.
  * The helper objects of the table scripts are no longer created, e.g.
    `AVOe2005R.exakt.data`, `AVOe2005R.trend.damping`, `RP2014.improvement.male`,
    the data frames `mort.AT.census.ALL.male` / `mort.DE.census.ALL.male` (use
    `makeQxDataFrame()` on the census tables instead) or a variable `name`,
    which overwrote a user variable of that name.
  * Loading tables no longer attaches packages (MortalityTables itself,
    tidyverse, reshape2, pracma, MortalityLaws) to the search path. The scripts
    of the Austrian MCMC projection and the VU-Gesamtbestand tables need the
    packages dplyr and tidyr instead of the whole tidyverse.
  * Only installed packages provide datasets, not other directories with a
    matching name in a library. Each loaded table records the providing
    package, its version and the dataset in `table@data$source`.
  * Extension packages: the table scripts are evaluated with the MortalityTables
    namespace as the parent environment, so they can use its functions without
    attaching the package. Only table objects (and lists or arrays of tables)
    are kept.

# MortalityTables 2.0.6 (12.12.2026):
  * Switch to MIT license (more permissive)
  * Fix mortality values for EROM G1950
  * New German table ADSt 1924/26 (male)
  * Joint lives: more flexible description of the joint lives, return only the
    requested ages
  * `mT.extrapolateTrendExp()` stores the details of the extrapolation in the
    `data` slot of the table
  * Internal: `rbind.expand()` renamed to `rbind_expand()`, so it is no longer
    mistaken for an S3 method of `rbind()`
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
  * Trend tables with two trends: `dampingFunction(year)` now gives the
    cumulative weight of the first trend (`trend`); `trend2` gets the rest. As
    with one trend, the value 1 means the full first trend. Previously the
    function gave the weight of `trend2`, contrary to the documentation.
    **Tables with two trends that were defined for the old behaviour need
    `trend` and `trend2` swapped.** The bundled AVÖ 1996-R tables are adjusted
    (`trend` = short-term trend, `trend2` = long-term trend); their
    probabilities are unchanged.
  * `mT.translate()` leaves the probabilities unchanged, as documented: loading
    and modification are no longer applied twice, damping functions and the
    weights of two trends are re-expressed relative to the new base year, and
    improvement-factor tables are supported. Other tables (period, age-shift,
    observed, mixed, ...) are returned unchanged instead of changing their base
    year or failing.
  * `mT.switchover()` combines the tables by age (previously by position) and
    uses the probabilities of `to` in the base year of `table`, including its
    trend, loading and modification. Weights must have one value per age, and
    `to` must cover all ages with a non-zero weight.
  * Death probabilities are restricted to [0, 1]: the validity check of the
    table classes rejects base tables with values outside the valid range
    (`NA` is allowed), and `deathProbabilities()` / `periodDeathProbabilities()`
    cap their results to it (e.g. a loading on a probability of 1, a backward
    trend projection). The range is given by the new generic `valueRange()`
    and the new slot `range` of `mortalityTable.period`. `mT.scaleProbs()`,
    `mT.switchover()`, `mT.extrapolateProbsExp()`, `mT.fitExtrapolationLaw()`
    and `whittaker()` cap the base tables they compute; `mT.translate()` warns
    if it has to cap. **Values that are not probabilities, like the age of the
    widow(er) in the `yx` table of a pension table, need the new class
    `mortalityTable.ageValues`** (no range restriction by default); a
    `mortalityTable.period` with such values is no longer valid. The bundled
    RP-2014 pension tables use it.
  * `getCohortTable()` and `getPeriodTable()` take an `ages` argument and use it
    for both the ages and the probabilities of the returned table (previously
    `ages` produced an inconsistent table); the cohort table name has no
    stray spaces.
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
  * Pension tables: `pT.setDimInfo()` stores the dimensions in `data$dim` (as
    `mT.setDimInfo()` and the plotting functions expect) and keeps the other
    entries of `data`; `pT.setDimInfo()`, `mT.round()` and `mT.cleanup()` now
    also handle the `yx` sub-table
  * `transitionProbabilities()`: an invalid `retirement` argument gives one
    warning instead of two; the meaning of a retirement age is documented
  * `mT.fillAges()` is an S4 generic with one method per table class: it also
    aligns improvement factors (vector or matrix rows), trends, loadings and
    exposures by age, fills the rows of observed tables, and fills the
    components of mixed, joint-life and pension tables. Previously improvement
    factors were recycled against the new ages, observed tables were broken,
    and mixed/joint-life tables were returned unchanged. Unsupported classes
    give an error.
  * Age-shift tables: below the first age of the base table, the probability
    at the first age is used (previously 0; this changes the youngest ages of
    the bundled age-shift tables, e.g. AVÖ 2005-R, DAV 2004-R, EROM/EROF G1950).
    Tables without shifts use shift 0. The birth years can be given as row
    names or as a column `YOB`; birth years between the given ones use the
    shift of the previous one. Shifts must be whole numbers (`NA` = not
    defined).
  * `fitExpExtrapolation()` works for negative, constant and increasing values
    and returns the data unchanged when there is nothing to extrapolate (it
    used to append values or fail at the first or last position). Invalid fits
    give clear errors.
  * `mT.cleanup()` keeps the observation years of observed tables and also
    cleans the components of mixed and joint-life tables.
  * Documentation: parametric tables (force of mortality, not closed at
    `omega`, consistent defaults), observed tables, improvement factor
    matrices, Whittaker-Henderson graduation of `q_x`, and examples for
    several functions.
  * `getPeriodTable()` and `getCohortTable()` keep the value range of the
    table, so they also work for `mortalityTable.ageValues` (e.g. the age of
    the widow(er) in a pension table).
  * New invariant tests (`tests/invariants.R`): period/cohort consistency,
    explicit ages, value ranges, materialized tables, mixed and joint-life
    tables, pension transition matrices and the table loader.
  * `mortalityTables.load()` and `pensionTables.load()` stop if no dataset is
    given, warn once per dataset that is not found, and return the names of
    the loaded datasets invisibly.
  * New class `mortalityTable.joined`: joins tables for different calendar
    years (e.g. observed probabilities for the past, a projection for the
    future, or a change of the valuation table in a given year).
  * Vignette: the joint-life example with a 48-year age difference now has a
    younger second life (father and son).
  * Improvement factor matrices are used by position for cohort probabilities
    as well (row names are no longer needed); row names that are not the ages
    of the table give a validity error
  * Warnings of `deathProbabilities()` and `periodDeathProbabilities()` methods
    name the generic call instead of `pmax()`
  * Plots: a user-supplied `xlab` is no longer replaced by "Alter" in
    `plotMortalityTableComparisons()` and `plotMortalityTrend()`;
    `plotMortalityTableComparisons()` works for a data frame and uses the
    first table of a list as reference; the normalization warning lists the
    missing ages readably
  * Plots: ages without a value no longer widen the age axis; the age axis
    only has breaks at whole ages
  * Plot legends show the tables in the given order instead of sorted by name
    (`makeQxDataFrame()` returns `group` as a factor)
  * RP2014 pension tables: the white- and blue-collar tables have their own
    names (e.g. "RP2014 White Collar, male")
  * Sex code `"w"` for all bundled female tables in the dimensional information
    (Austrian observed and yearly graduated population tables, VU-Gesamtbestand
    used `"f"` or `"F"`); the array indices are unchanged
  * Documentation: `lifeTable()` uses the cohort probabilities of the birth
    year `YOB` (default 1975), which differ from the base table of a projected
    table; use `getPeriodTable()` for a period life table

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
