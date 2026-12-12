# MortalityTables — Issue Register

Code review of the whole package (R sources, table definitions in `inst/extdata/`,
documentation, vignettes, package metadata), state of `master` at commit `1dbe7d0`
plus the untracked files in the working tree, reviewed 2026-12-10.

**How the findings were checked**

* Every R source file and the table definition scripts were read in full.
* Suspected calculation bugs were reproduced with small fixtures under
  `devtools::load_all(".")` (R 4.5.3, Windows). Each issue marked *Reproduced* below
  was observed. Issues marked *Code reading* were not executed (e.g. because
  `lifecontingencies` is not installed locally).
* `R CMD build .` and `R CMD check --no-manual` (with `_R_CHECK_FORCE_SUGGESTS_=false`)
  were run on the resulting tarball: **1 WARNING, 2 NOTEs**. Examples and vignettes
  built without errors (see [MT-047](#mt-047), [MT-048](#mt-048), [MT-049](#mt-049)).
* The package has no test suite, so none could be run ([MT-046](#mt-046)).

**Severity scale**: 
  - *Critical*: silently wrong numbers in a common path or published data. 
  - *High*: wrong results or failure of a documented feature. 
  - *Medium*: wrong result in a less common path, or a robustness/maintenance problem. 
  - *Low*: cosmetic, documentation, or hygiene issues.

**States**: *Open*: should be fixed. *Deferred*: known limitation or design change
that needs a decision or a larger redesign; not scheduled yet. *Fixed*: resolved
(move the row to the fixed list below when it is closed).

**GitLab**: Issues that are also tracked on
[gitlab.open-tools.net](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues)
carry the GitLab number in the overview and a **GitLab:** line in the details. All open
GitLab issues (as of 2026-12-12) are in this register: #2–#5, #10–#12 and #14. #7 and #8
were closed on 2026-12-12 with the fixes of [MT-067](#mt-067) and [MT-066](#mt-066), #9
with the fix of [MT-012](#mt-012). The
GitLab issues #1, #6 and #13 were closed earlier and are not listed.

---

## Overview

### Open issues

None.

### Deferred issues

- [MT-053](#mt-053) — Inconsistent silent defaults for `YOB` / `Period` across generics *(Medium, API design)* · GitLab [#14](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/14)
- [MT-054](#mt-054) — Joint-life `ages()` / `getOmega()` describe only the first table *(Medium, Joint lives)*
- [MT-055](#mt-055) — `pT.calculateTotalMortality` model scope (no pensioners, no reactivation, base year only) *(Medium, Pension tables)*
- [MT-063](#mt-063) — Select tables are not available on master *(Medium, Select tables)* · GitLab [#10](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/10)
- [MT-064](#mt-064) — Select tables are not documented *(Low, Documentation)* · GitLab [#11](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/11)
- [MT-065](#mt-065) — Plot functions cannot plot select tables for a given selection age *(Low, Plotting)* · GitLab [#12](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/12)
- [MT-068](#mt-068) — German tables still missing *(Low, Data)* · GitLab [#5](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/5)
- [MT-069](#mt-069) — US tables *(Low, Data)* · GitLab [#4](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/4)
- [MT-070](#mt-070) — No interface to the Human Mortality Database *(Low, Data import)* · GitLab [#3](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/3)
- [MT-071](#mt-071) — Collection of international tables *(Low, Data)* · GitLab [#2](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/2)

<details>
<summary><strong>Fixed issues</strong> (click to expand)</summary>

- [MT-001](#mt-001) — Female RP2014 tables use the male MP improvement scale *(Critical, Data)*
- [MT-002](#mt-002) — Joint-life cohort probabilities ignore `YOB` (always 1975) *(Critical, Joint lives)*
- [MT-003](#mt-003) — Two-trend cohort projection: undefined `givenAges`, ages assumed to start at 0 *(High, Trend projection)*
- [MT-004](#mt-004) — Joint-life age difference sign is inconsistent between input forms *(High, Joint lives)*
- [MT-005](#mt-005) — Joint-life probabilities assume tables start at age 0; documented argument forms fail *(High, Joint lives)*
- [MT-006](#mt-006) — `mortalityTable.mixed` combines components with different age ranges positionally *(High, Mixed tables)*
- [MT-007](#mt-007) — Observed table: `deathProbabilities(ages = …)` returns `NA` *(High, Observed tables)*
- [MT-008](#mt-008) — `periodTransitionProbabilities` uses cohort probabilities for retirement *(High, Pension tables)*
- [MT-009](#mt-009) — `pT.recalculateTotalMortality` always fails *(High, Pension tables)*
- [MT-010](#mt-010) — `mT.translate` applies loading/modification twice and is not invariant for damped trends *(High, Utilities)*
- [MT-011](#mt-011) — RP2014 blue-collar female table uses male disabled mortality *(High, Data)*
- [MT-013](#mt-013) — Age-shift tables ignore the shift in period probabilities *(High, Age-shift tables)*
- [MT-014](#mt-014) — Makeham-Gompertz with `c == 1` or `B == 0` returns a scalar and ignores `B` *(Medium, Parametric tables)*
- [MT-015](#mt-015) — Lower-priority library overrides higher-priority one when a package is installed twice *(Medium, Loader)*
- [MT-017](#mt-017) — Austrian observed population script needs dplyr but does not load it *(Medium, Data)*
- [MT-018](#mt-018) — Loading `"*"` aborts when optional packages are missing *(Medium, Loader / data)*
- [MT-019](#mt-019) — MP2014 CSV files actually contain Scale MP-2016 *(Medium, Data provenance)*
- [MT-020](#mt-020) — `generateAgeShift` fails for equally spaced birth years *(Medium, Age-shift tables)*
- [MT-021](#mt-021) — `pT.setDimInfo` stores dimensions in the wrong place; `yx` sub-table skipped by pension helpers *(Medium, Pension tables)*
- [MT-022](#mt-022) — `mT.switchover` combines tables positionally and ignores the target's projection *(Medium, Utilities)*
- [MT-023](#mt-023) — `mT.fillAges` misaligns improvement factors; no-op/garbage for other classes *(Medium, Utilities)*
- [MT-024](#mt-024) — `mT.extrapolateTrendExp` treats `idx` as a vector index, docs say age *(Medium, Utilities)*
- [MT-025](#mt-025) — `mT.setTrend` defaults the base year to 0 and yields `NA` for uncovered ages *(Medium, Utilities)*
- [MT-026](#mt-026) — `mT.round` fails for observed tables *(Medium, Utilities)*
- [MT-027](#mt-027) — `getCohortTable` / `getPeriodTable` with `ages` build inconsistent objects *(Medium, Core API)*
- [MT-028](#mt-028) — No validity checks on table classes; probabilities can leave [0, 1] *(Medium, Core classes)*
- [MT-029](#mt-029) — `lifeTable` ignores the age offset and appends two extra ages *(Medium, lifecontingencies bridge)*
- [MT-031](#mt-031) — Vignette joint-life examples claim equivalences that do not hold *(Medium, Documentation)*
- [MT-032](#mt-032) — `commutationNumbers`: `dx` at the last age inconsistent with `qx`; numeric method needs `ages` *(Low, Commutation)*
- [MT-033](#mt-033) — `mortalityImprovement` fails when `ages` is passed *(Low, Trend helpers)*
- [MT-034](#mt-034) — `fillAges` never sets names *(Low, Core helper)*
- [MT-035](#mt-035) — `setModification` generic default is a number, not a function *(Low, Core API)*
- [MT-036](#mt-036) — `transitionProbabilities` validates `retirement` twice and warns twice *(Low, Pension tables)*
- [MT-037](#mt-037) — Age-shift edge cases: empty prototype, negative shift padding, docs describe a `YOB` column *(Low, Age-shift tables)*
- [MT-038](#mt-038) — `fitExpExtrapolation` edge cases (last index, first index, non-positive values) *(Low, Utilities)*
- [MT-039](#mt-039) — Loader warnings are duplicated, garbled, or followed by an error *(Low, Loader)*
- [MT-040](#mt-040) — `mT.cleanup` strips observed-table column names; docs promise a mixed-table method *(Low, Utilities)*
- [MT-041](#mt-041) — Weibull/Makeham-Gompertz: constructor defaults differ from prototypes; docs contradict *(Low, Parametric tables)*
- [MT-043](#mt-043) — Whittaker example smooths the wrong table; obscure errors for unsupported classes *(Low, Smoothing)*
- [MT-044](#mt-044) — Dependency declarations: unused `pracma`, `ggplot2` in Depends, optional packages under Enhances *(Low, Packaging)*
- [MT-045](#mt-045) — Documentation errors and typos (slot names, missing `@examples`, wrong titles) *(Low, Documentation)*
- [MT-046](#mt-046) — No automated tests *(High, Process)*
- [MT-047](#mt-047) — R CMD check WARNING: `agesJoint` undocumented, stale `age` parameter *(Low, Documentation)*
- [MT-048](#mt-048) — R CMD check NOTE: LICENSE is the full MIT text instead of the DCF stub *(Low, Packaging)*
- [MT-049](#mt-049) — R CMD check NOTE: untracked `International_Tables_List.Rmd` has no vignette engine *(Low, Packaging)*
- [MT-050](#mt-050) — Missing documentation and examples for several exported functions *(Low, Documentation)*
- [MT-051](#mt-051) — NEWS/DESCRIPTION not updated for changes after 2.0.6 *(Low, Packaging)*
- [MT-052](#mt-052) — `mortalityComparisonTable`: misleading comment, unused `...`, no `NA` handling *(Low, Utilities)*
- [MT-056](#mt-056) — Hard-coded German plot labels and legend titles *(Low, Plotting)*
- [MT-057](#mt-057) — Dead code: commented-out `mortalityTable.joined`, `if (FALSE)` scratch blocks *(Low, Maintenance)*
- [MT-058](#mt-058) — Two-trend `dampingFunction` documented as the weight of the wrong trend; vignette example inverted *(Medium, Documentation)*
- [MT-059](#mt-059) — `deathProbabilitiesIndividual`: age differences from a `YOB` vector are relative to the previous life and have the wrong sign *(High, Joint lives)*
- [MT-060](#mt-060) — Probabilities can exceed 1 after loading, scaling or backward trend projection *(Medium, Core classes)*
- [MT-061](#mt-061) — Improvement factor matrix without age row names fails for cohorts *(Low, Improvement factors)*
- [MT-062](#mt-062) — Warnings of probability methods are attributed to `pmax()` *(Low, Core API)*
- [MT-030](#mt-030) — Plot functions ignore a user `xlab`; comparison plot fails for data frames *(Medium, Plotting)*
- [MT-066](#mt-066) — plotMortalityTables: age range includes ages without values; axis ticks *(Low, Plotting)* · GitLab [#8](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/8)
- [MT-067](#mt-067) — Plot legends sort the tables by name instead of the given order *(Low, Plotting)* · GitLab [#7](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/7)
- [MT-042](#mt-042) — RP2014 collar tables share one name; inconsistent sex code `"f"` vs `"w"` *(Low, Data)*
- [MT-012](#mt-012) — Table scripts run in, and write to, the global environment; extension discovery is broad *(Medium, Security / loader)* · GitLab [#9](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/9)
- [MT-016](#mt-016) — Table definition scripts leave helper objects in, and attach packages to, the user session *(Medium, Loader / data)*

</details>

---

## Issue details

<a id="mt-001"></a>
### MT-001 — Female RP2014 tables use the male MP improvement scale [Fixed]

**Severity:** Critical · **Area:** Data · *Reproduced*

**Location:** `inst/extdata/PensionTables_USA_PensionPlan_RP2014.R:37-52`

`RP2014.readImprovements(file)` ignores its `file` argument and always reads
`USA_PensionPlans_MP2014_Male.csv`. As a result, all female RP2014 tables
(`RP2014.female`, `.whitecollar`, `.bluecollar`) are projected with the male
improvement scale. After `pensionTables.load("USA_PensionPlan_RP2014")`,
`identical(RP2014.female@qx@improvement, RP2014.male@qx@improvement)` is `TRUE`,
although the two CSV files differ.

**Suggested fix:** Use `system.file("extdata", file, package = "MortalityTables")`.
Then check one female cell against the published scale (sex, age, year, value) after
loading.

**Resolution (2026-12-10):** `RP2014.readImprovements()` reads the file given as argument. Checked after loading: female improvement for age 60 in 2020 is 0.0059 (female CSV), male 0.0092. Regression test in `tests/regressions.R`.

<a id="mt-002"></a>
### MT-002 — Joint-life cohort probabilities ignore `YOB` (always 1975) [Fixed]

**Severity:** Critical · **Area:** Joint lives · *Reproduced*

**Location:** `R/mortalityTable.jointLives.R:93`

`deathProbabilitiesIndividual()` calls `deathProbabilities(table, yob)`. Because the
generic is `function(object, ..., ages = NULL, YOB = 1975)`, the positional `yob` is
swallowed by `...` and the default `YOB = 1975` is used. For any table with a trend or
improvements, joint-life cohort probabilities are therefore those of the 1975 cohort,
whatever `YOB` is requested.

**Evidence:** With a single-trend table and `ageDifferences = 0`,
`deathProbabilities(jl, YOB = 1990, ageDifferences = 0)` equals
`1 - (1 - q_1975)^2`, not `1 - (1 - q_1990)^2`.

**Suggested fix:** Call `deathProbabilities(table, YOB = yob)`. Add a regression test
with a trended table and two different birth years. Fix [MT-004](#mt-004) at the same
time, because passing `YOB` correctly makes the sign inconsistency visible in the
numbers.

**Resolution (2026-12-10):** `deathProbabilitiesIndividual()` passes `YOB = yob` by name. Regression test compares a two-life state with `1 - (1 - q)^2` of the requested cohort. **Note:** with `YOB` now honoured, the sign inconsistency of [MT-004](#mt-004) changes results for trended tables; fix MT-004 next.

<a id="mt-003"></a>
### MT-003 — Two-trend cohort projection: undefined `givenAges`, ages assumed to start at 0 [Fixed]

**Severity:** High · **Area:** Trend projection · *Reproduced*

**Location:** `R/deathProbabilities.R:47-66`

The `trend2` branch of `deathProbabilities(<mortalityTable.trendProjection>)` has two
defects:

1. `givenAges` is assigned only in the single-trend branch. With an explicit `ages`
   argument, the call fails with "object 'givenAges' not found". Without `ages`, the
   lazy argument is never evaluated, so the bug only shows up for explicit age
   requests.
2. Calendar years are computed as `YOB + 0:(length(qx) - 1)`, i.e. the code assumes
   the table starts at age 0. For a table with ages 60–62, base year 2020 and
   YOB 1960, the result is about `1.15e17` instead of `0.05, 0.06, 0.0375`.

The period branch (`periodDeathProbabilities`) is correct: it passes the calendar year
to the weighting function and multiplies by the elapsed years.

**Suggested fix:** Set `givenAges = object@ages` before the branch. Use
`years = YOB + object@ages` for both the weights (`object@dampingFunction(years)`)
and the elapsed time (`years - object@baseYear`). Add a test where period and cohort
probabilities agree on the diagonal, as in the `AGENTS.md` fixture, for a two-trend
table.

**Resolution (2026-12-10):** `givenAges` is set before the branch and both branches use `years = YOB + object@ages`. Regression test: two-trend table with ages 60–62, cohort values equal the period diagonal (0.10, 0.06, 0.0375).

<a id="mt-004"></a>
### MT-004 — Joint-life age difference sign is inconsistent between input forms [Fixed]

**Severity:** High · **Area:** Joint lives · *Reproduced*

**Location:** `R/mortalityTable.jointLives.R:181-229` (`normalizeJointAges`) and
`:64-108` (`deathProbabilitiesIndividual`)

`deathProbabilitiesIndividual` shifts each life's probabilities as if a positive age
difference means the other life is **older** (`tail(qx, -difference)`). The input
paths derive the birth years inconsistently:

| Input | `ageDifferences` | Derived YOB of the 2nd life | Consistent? |
|---|---|---|---|
| `YOB = c(1990, 1985)` | `+5` (older) | 1985 | yes |
| `YOB = 1990, ageDifferences = 5` | `+5` (older) | 1995 (younger) | **no** |
| `YOB = 1990, agesJoint = c(30, 35)` | `+5` (older) | 1995 (younger) | **no** |

The same mismatch exists in `deathProbabilitiesIndividual` (`YOB + ageDifferences`).
Since [MT-002](#mt-002) is fixed, the inconsistency changes the results of
trended tables: the other lives are evaluated with the wrong birth years.

**Suggested fix:** Pick one convention: positive difference = other life older, which
matches the shift code and the YOB-vector path. Then derive
`YOB_i = YOB_1 - ageDifferences_i` everywhere. Document the convention in the help
pages and the vignette ([MT-031](#mt-031)).

See also [MT-059](#mt-059): with only a `YOB` vector, `deathProbabilitiesIndividual` derives the differences with `diff(YOB)`, i.e. relative to the previous life.

**Patch:** `Concepts/patches-1-8/06-joint-life-birth-years.patch` implements this convention (`YOB_i = YOB_1 - ageDifferences_i` in both functions) and adds a test for all three input forms. Applied with the fix below; the patch file was removed.

**Resolution (2026-12-10):** The convention "relative to the first life, positive = older" is used everywhere: `normalizeJointAges()` and `deathProbabilitiesIndividual()` derive `YOB_i = YOB_1 - ageDifferences_i` (from `Concepts/patches-1-8/06-joint-life-birth-years.patch`). The convention is documented in the help pages (`@param ageDifferences`, `@details` of `deathProbabilitiesIndividual`) and in the vignette. Regression test: on a trended table, the `YOB` vector, `YOB` + `ageDifferences` and `YOB` + `agesJoint` forms give the same, hand-calculated value.

<a id="mt-005"></a>
### MT-005 — Joint-life probabilities assume tables start at age 0; documented argument forms fail [Fixed]

**Severity:** High · **Area:** Joint lives · *Reproduced*

**Location:** `R/mortalityTable.jointLives.R:90, 143, 264-319`

* `qxlen = getOmega(tables[[1]]) + 1` assumes the first table starts at age 0. For a
  table with ages 60–62, a 63-element vector is returned and then passed to
  `fillAges(givenAges = ages(object))` with only three ages, so the result is
  misaligned.
* The `ages` argument is not passed to the individual tables; the TODO at line 269
  remains.
* The documented forms "`ages` + `ageDifferences`" and "`agesJoint` only" (cases 4
  and 5 of `normalizeJointAges`) return `YOB = NULL`. `deathProbabilitiesIndividual`
  then fails ("non-numeric argument to binary operator").
* A joint-life object over a single life without `ageDifferences`
  (`deathProbabilities(jl, YOB = 1990)`) stops with "Could not normalize joint ages".
* `periodDeathProbabilities(<jointLives>)` documents `agesJoint` but ignores it: the
  result differs from the equivalent `ageDifferences` call.

**Suggested fix:** Build the qx matrix on an explicit age grid: the first life's ages,
or the requested `ages`. Look up each life's probabilities with
`ages = grid + difference` (`fillAges` gives `NA` or a chosen fill outside the
domain). Route the period method through `normalizeJointAges`. Either support or
reject (with a clear error) each documented input form.

**Resolution (2026-12-10):** Each life's probabilities are looked up by age on the grid of the first life's ages (`ages = grid + difference`): ages above a table's last age use its last value, negative ages (life not yet born) give 0, other uncovered ages `NA`. Results for tables starting at age 0 are unchanged (compared on the German census and AVÖ 2005-R tables). `normalizeJointAges()` was simplified to the forms `YOB` vector, `ageDifferences`, `agesJoint` and "single life"; `YOB` is optional (default 1975 for the first life, like for single-life tables) and only matters for tables that depend on the birth year. The period method uses the same normalization (supports `agesJoint`). Both `*DeathProbabilitiesIndividual()` functions got an `ages` argument and always return a matrix. More tables than lives is an error instead of silent recycling. Regression tests for a table starting at age 60, the input forms without `YOB`, reordered ages, younger lives, a single life and the error.

<a id="mt-006"></a>
### MT-006 — `mortalityTable.mixed` combines components with different age ranges positionally [Fixed]

**Severity:** High · **Area:** Mixed tables · *Reproduced*

**Location:** `R/deathProbabilities.R:82-89`, `R/periodDeathProbabilities.R:81-88`,
`R/ages.R:28-31`

Without an explicit `ages` argument, each component returns its own full age range
and the two vectors are added with R recycling. Mixing ages 60–62 with ages 0–120
gives a 121-element vector cycling `0.30, 0.35, 0.40` with a recycling warning.
`ages(mixed)` reports only the 60–62 of table 1. `getCohortTable`, `getPeriodTable`,
`makeQxDataFrame` and plots all use the no-`ages` path. With explicit `ages` the
result is correct.

**Suggested fix:** In both methods, default `ages` to `ages(object)` before calling the
components, so both are evaluated on the same grid. Consider making `ages(mixed)` the
union or intersection of the component ranges, and document the choice.

**Resolution (2026-12-10):** Both mixed-table methods default `ages` to `ages(object)` before evaluating the components. `ages(mixed)` still returns the ages of `table1`. Regression test with ages 60–62 mixed with ages 0–120.

<a id="mt-007"></a>
### MT-007 — Observed table: `deathProbabilities(ages = …)` returns `NA` [Fixed]

**Severity:** High · **Area:** Observed tables · *Reproduced*

**Location:** `R/mortalityTable.observed.R:92-109`

The method already extracts the cells for the requested `ages`, then calls
`fillAges(qx, givenAges = ages(object), neededAges = ages)`, which interprets the
sliced vector as covering the full age range. For a table with ages 0–3,
`deathProbabilities(obs, YOB = 1999, ages = 2:3)` returns `NA NA`. Because the
modification function receives only the slice, modifications that depend on the full
age vector are also applied incorrectly.

**Suggested fix:** Compute the full cohort diagonal over `object@ages` first, apply
loading and modification to the full vector, then
`fillAges(full, givenAges = object@ages, neededAges = ages)`. Keep the documented
nearest-year warning.

**Resolution (2026-12-10):** The method computes the cohort probabilities for all ages of the table, applies loading and modification to the full vector, and then selects the requested ages with `fillAges()` (order preserved, `NA` outside the table). The nearest-year warning considers only the requested ages. Regression tests for reordered ages, the period/cohort diagonal and a modification that depends on the full age vector.
`fillAges()` now also returns duplicated requested ages (e.g. `ages = c(2, 1, 2)`), which previously gave `NA` for the second occurrence (found with the test of an earlier external patch for this issue).

<a id="mt-008"></a>
### MT-008 — `periodTransitionProbabilities` uses cohort probabilities for retirement [Fixed]

**Severity:** High · **Area:** Pension tables · *Reproduced*

**Location:** `R/pensionTable.R:251, 255`

`ap` and `api` are obtained with `deathProbabilities(apTab, ..., Period = Period)`:
`Period` is silently absorbed by `...`, and the cohort probabilities for the default
`YOB = 1975` are used. With a trended retirement table (base 2020, trend `log 2`,
`q = 0.5`), `Period = 2021` should give `0.25` but gives `1.5e-05` (the 1975 cohort
at ages 60–62).

**Suggested fix:** Use `periodDeathProbabilities(apTab, ..., ages = ages, Period = Period)`
(also for the zero table). Add a test that checks the period transition matrix row
sums and one retirement cell.

**Resolution (2026-12-10):** Applied `Concepts/patches-1-8/07-pension-period-retirement.patch`: `ap` and `api` use `periodDeathProbabilities()`. Regression test: trended retirement table, `Period = 2021` gives 0.1 (and the same for `transitionProbabilities(retirement = …, Period = …)`).

<a id="mt-009"></a>
### MT-009 — `pT.recalculateTotalMortality` always fails [Fixed]

**Severity:** High · **Area:** Pension tables · *Reproduced*

**Location:** `R/utilityFunctions.R:933-950`

The function's argument is `object`, but the body tests `table`, which resolves to
`base::table`. The function therefore always stops with "First argument must be a
pensionTable or a list of pensionTable objects."

**Suggested fix:** Rename the references to `object`. Also check that
`object@qgx` is a period-type table before assigning `@deathProbs` (see
[MT-055](#mt-055)).

**Resolution (2026-12-10):** The function uses `object` throughout, checks that `qgx` has a `deathProbs` slot, and aligns the total mortality with the ages of `qgx` by age. Regression test.

<a id="mt-010"></a>
### MT-010 — `mT.translate` applies loading/modification twice and is not invariant for damped trends [Fixed]

**Severity:** High · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:334-354`; claim repeated in
`vignettes/using-the-mortalityTables-package.Rmd:806`

* The new base table is `periodDeathProbabilities(table, Period = baseYear)`, which
  already includes `loading` and `modification`. The translated table keeps both, so
  they are applied a second time. With a 10% loading, period probabilities in 2030
  change by about +4% relative.
* For a damped trend the damping is a function of the years elapsed since the base
  year, so moving the base year changes all projected probabilities (e.g. −0.024 at
  2030 with `pmin(t, 5)`). For two-trend tables the weighting of the elapsed years
  changes too. The documentation promises unchanged probabilities.
* For period tables it does change `baseYear`, although the docs say "no effect"; for
  `mortalityTable.mixed` it fails (no `deathProbs` slot).

**Suggested fix:** Translate the raw base table (`deathProbs * exp(-trend * damping(Δ))`
without loading/modification). Refuse (or warn on) translation for non-identity
damping and two-trend tables unless the damping function is re-expressed relative to
the new base year. Return period/other tables unchanged, as documented. Add a test
that cohort and period probabilities are unchanged within a tolerance.

**Resolution (2026-12-10):** The new base table is the projection of the raw base table (loading 0, identity modification). The damping is re-expressed exactly instead of refusing: one trend `G'(t) = G(t + Δ) - G(Δ)`; two trends `w'(Y) = (w(Y)(Y - B) - w(B')(B' - B)) / (Y - B')`. Improvement-factor tables are translated as well; all other classes are returned unchanged (only the name is set). Regression test: damped, two-trend, vector and matrix improvement tables with loading and modification, translated forwards and backwards, give the same period and cohort probabilities; the bundled AVÖ 2005-R and AVÖ 1996-R tables agree to 4e-16.

<a id="mt-011"></a>
### MT-011 — RP2014 blue-collar female table uses male disabled mortality [Fixed]

**Severity:** High · **Area:** Data · *Code reading*

**Location:** `inst/extdata/PensionTables_USA_PensionPlan_RP2014.R:188`

`RP2014.female.bluecollar@qix` is built from column `"qix"` (disabled males). The
total and white-collar female tables correctly use `"qiy"`.

**Suggested fix:** Use `"qiy"` and verify one cell against the RP-2014 publication.

**Resolution (2026-12-10):** Blue-collar female disabled mortality uses column `qiy`. Checked after loading: age 60 gives 0.016999 (female) instead of 0.026604 (male). Regression test.

<a id="mt-012"></a>
### MT-012 — Table scripts run in, and write to, the global environment; extension discovery is broad [Fixed]

**Severity:** Medium · **Area:** Security / loader · *Code reading*

**GitLab:** [#9](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/9) — "Move provided mortality tables to their own environment" (2018). The unmerged branches `origin/namespace-data` (2018) and `origin/DataNamespace` (2020) attach a `data:MortalityTables` environment; `origin/Data` (2021) provides 73 tables as lazy-loaded datasets. Closed on 2026-12-12 with a comment on the fix (Part B).

**Location:** `R/mortalityTables.load.R:22-62`, `R/mortalityTables.list.R:17-34`

**Design intent (keep):** Other packages can ship their own table definitions as
`extdata/MortalityTables_<name>.R` / `PensionTables_<name>.R`, and
`mortalityTables.load()` / `pensionTables.load()` load them. Running code from
third-party packages that follow this naming convention is therefore a feature, not
a bug. Anyone who can install a package can run code anyway, so this is not a remote
attack vector. The remaining problems are about **where the code runs, what it may
change, and which directories count as extension packages**:

* Every script is `eval()`ed directly in `globalenv()`. It can create, overwrite or
  delete any object in the user's workspace; today all helper objects remain there
  as well ([MT-016](#mt-016)). This is the main practical risk: user data silently
  replaced by a table script.
* Discovery uses `list.files(.libPaths(), "^MortalityTables")`, i.e. **any
  directory** with a matching name in **any** library is used, including incomplete
  or stale installs, and copies in lower-priority libraries ([MT-015](#mt-015)). On
  this machine `MortalityTablesPKBestandAustria` and `PensionTablesAVOe2018P` are
  picked up by `mortalityTables.load("*")` without being named.
* Nothing tells the user which package a loaded table came from, and a failing script
  aborts the whole call ([MT-018](#mt-018)).

**Where loaded tables can live** (the writable registry and the attached-environment
behaviour were checked with a small script in R 4.5.3):

* The package namespace and the package's search-path entry `package:MortalityTables`
  are locked after loading; no objects can be added to them.
* An environment created at package top level and stored in the namespace stays
  writable (only the binding is locked), but its contents are **not** visible by
  bare name: R resolves `AVOe2005R.male` via the global environment and the search
  path only.
* The only way to add an entry to the search path is `attach()`; `library()` uses it
  internally as well. An environment attached with `attach(NULL, name = …)` makes its
  objects usable by bare name, keeps them out of `ls()`, is masked by (and never
  overwrites) user objects of the same name, and disappears with `detach()`.
* Packaged data with `LazyData: true` becomes visible by bare name through
  `library()` without any `attach()` call.

**Suggested fix: combine lazy-loaded data and an attached tables environment**
(sketch; not yet implemented or tested). Neither part writes to the global
environment.

*Part A: tables bundled with MortalityTables become lazy-loaded package data.*

1. A build script (e.g. `data-raw/build_tables.R`) evaluates each
   `inst/extdata/MortalityTables_*.R` / `PensionTables_*.R` script in a private
   environment (see `loadTableScript()` below), keeps only the table objects and
   saves them as one file per dataset, e.g. `data/Austria_Annuities_AVOe2005R.rda`
   containing `AVOe2005R.male`, `AVOe2005R.female`, …
2. `DESCRIPTION`: `LazyData: true`, `LazyDataCompression: xz`.
3. After `library(MortalityTables)` every bundled table is available by bare name and
   is read from disk only when first used:

   ```r
   library("MortalityTables")
   deathProbabilities(AVOe2005R.male, YOB = 1977, ages = 35:50)
   ```

4. `mortalityTables.load()` of a bundled dataset becomes a no-op (the tables are
   already visible), so existing scripts keep working. `mortalityTables.list()`
   includes bundled datasets via `utils::data(package = "MortalityTables")`.

Points to watch:

* Rebuild the `.rda` files whenever a table class changes (stored S4 objects
  carry their slot layout) and before each release. The build script and the CSV
  sources keep the derivation reproducible.
* Functions stored in tables (e.g. `AVOe2005R.trend.damping` as damping function)
  are saved together with their enclosing environment. The private script
  environment must therefore not hold large intermediate data, or the functions
  should be defined with a small enclosure (e.g. in `local()`).
* `R CMD check` requires every lazy-data object to be documented: one Rd page per
  dataset with an `\alias` for each table name.
* CRAN size limits for `data/` apply; check the compressed size.

*Part B: extension packages keep their scripts, loaded into an attached tables
environment.*

1. `mortalityTables.load()` / `pensionTables.load()` evaluate each extension script
   in its own environment and copy only the table objects into one search-path
   entry, `MortalityTables:tables`. The entry is created on the first load
   (i.e. only after the user explicitly asks to load tables).
2. Each script runs in `tryCatch()`, so one failing dataset does not stop the others
   ([MT-018](#mt-018)). The function returns the names of the loaded tables
   invisibly.
3. Aggregator scripts that call `mortalityTables.load()` themselves need no special
   handling: nested loads write into the same attached environment.
4. `.onDetach()` / `.onUnload()` detach `MortalityTables:tables`.
5. Optional: `mortalityTables.loaded()` lists the loaded tables with their source
   package, and `mortalityTables.unload()` removes them.

```r
tablesEnvName = "MortalityTables:tables"

# Return the search-path environment holding loaded tables, creating it on first use
getTablesEnv = function() {
    if (!(tablesEnvName %in% search())) {
        attach(NULL, name = tablesEnvName, warn.conflicts = FALSE)
    }
    as.environment(tablesEnvName)
}

# TRUE for a table object, or a list/array of table objects (NA entries allowed)
isTableObject = function(x) {
    isTable = function(e) is(e, "mortalityTable") || is(e, "pensionTable")
    if (isTable(x)) return(TRUE)
    if ((is.list(x) || is.array(x)) && length(x) > 0) {
        return(all(vapply(x, function(e) isTable(e) || (length(e) == 1 && is.na(e)), logical(1))))
    }
    FALSE
}

# Evaluate one table definition script privately and copy its tables to `envir`
loadTableScript = function(filename, envir = getTablesEnv()) {
    scriptEnv = new.env(parent = globalenv())   # the script still sees attached packages
    lines = readLines(filename, encoding = "UTF-8", warn = FALSE)
    exprs = parse(text = lines, srcfile = srcfilecopy(filename, lines), keep.source = TRUE)
    ok = tryCatch({
        for (e in exprs) eval(e, envir = scriptEnv)
        TRUE
    }, error = function(err) {
        warning("Loading '", basename(filename), "' failed: ", conditionMessage(err), call. = FALSE)
        FALSE
    })
    if (!ok) return(character())
    objs = mget(ls(scriptEnv), envir = scriptEnv)
    tables = objs[vapply(objs, isTableObject, logical(1))]
    list2env(tables, envir = envir)
    names(tables)
}

.onDetach = function(libpath) {
    if (tablesEnvName %in% search()) detach(tablesEnvName, character.only = TRUE)
}
```

Points to watch:

* `R CMD check` reports a NOTE for the `attach()` call. Justify it in
  `cran-comments.md`: a separate, removable environment that holds only tables the
  user explicitly loaded, so the user's workspace is never modified.
* A global variable with the same name silently masks a loaded table (R prints no
  conflict message for this case). Document it in `?mortalityTables.load`.
* Narrow discovery while keeping the naming convention: resolve candidates with
  `installed.packages()` / `find.package()` so that only installed packages match,
  and use the first library per package name ([MT-015](#mt-015)). Record the
  providing package and version (e.g. in `tbl@data$source`), and document the trust
  model ("loading evaluates R code shipped by the matching packages").

*User-visible changes (NEWS entry needed):* loaded tables no longer appear in the
global environment or in `ls()`, `rm(AVOe2005R.male)` no longer removes a loaded
table, and helper objects created by the scripts are no longer available.

**Resolution (2026-12-12, Part B, for 2.1.0):** Implemented as sketched. `loadTableScript()` evaluates each script in its own environment and copies only table objects (and lists/arrays of tables, `NA` entries allowed) to the attached environment `MortalityTables:tables`, created on first load; `.onDetach()` and `.onUnload()` detach it (the second covers `MortalityTables::mortalityTables.load()` without attaching the package, as in LifeInsureR's examples). Deviation from the sketch: the script environment's parent is the MortalityTables **namespace**, not the global environment, so scripts use the package's functions without `require(MortalityTables)` and without attaching it. Discovery (`findTablePackages()`, shared by load and list) uses `find.package()` with `lib.loc = .libPaths()`: the first copy of a package along `.libPaths()` wins (MT-015), directories that are not packages are skipped, and a package loaded by `devtools::load_all()` is still read from its installed copy. Each table records `@data$source = c(package, version, dataset)`. The loader's warnings are unchanged (no new messages to translate). Checked with a fresh install: all 27 datasets load; the 161 tables give the same cohort (YOB 1950, 1990) and period (2000, 2030) probabilities as the HEAD scripts evaluated with `sys.source()`; only the helper objects listed in MT-016 are gone; nothing is written to the global environment; user objects mask tables; unload and detach remove the environment; MortalityTablesPKBestandAustria and the current PensionTables-AVOe2018P source load with their source recorded. No script relies on another script's helper objects (5 aggregator scripts call the loader themselves, 5 more only in comments). Regression tests with fake extension packages in two libraries and a directory that is not a package. Part A (lazy-loaded bundled data) is deferred to 3.0.0, together with the origin/Data port.

<a id="mt-013"></a>
### MT-013 — Age-shift tables ignore the shift in period probabilities [Fixed]

**Severity:** High · **Area:** Age-shift tables · *Reproduced*

**Location:** `R/periodDeathProbabilities.R:32-43` (marked `TODO`)

`periodDeathProbabilities(<mortalityTable.ageShift>)` returns the unshifted base table
for every period. In a period, each age belongs to a different birth year
(`YOB = Period - age`) with its own shift. Period plots, `getPeriodTable`,
`mortalityImprovement(Period = …)` and pension period transitions are therefore wrong
for AVÖ 2005-R/EROM-G age-shift variants. The cohort method is correct.

**Suggested fix:** For each requested age `x`, determine `s = ageShift(object, Period - x)`
and take `q_{x+s}` from the base table by **age lookup** (not by index). Clamp at the
table ends as the cohort method does. Add a diagonal test: period `P`, age `x` equals
cohort `P - x`, age `x`.

**Resolution (2026-12-10):** Applied `Concepts/patches-1-8/05-age-shift-period-slice.patch`: the new internal `shiftedProbabilities()` looks up the base table by age for one shift (cohort) or one shift per age (period, shift of birth year `Period - x`). Cohort results of the six bundled AVÖ 2005-R age-shift tables are unchanged (seven birth years compared). Regression test: period values equal the cohort diagonal. The padding below the first age stays 0 ([MT-037](#mt-037)).

<a id="mt-014"></a>
### MT-014 — Makeham-Gompertz with `c == 1` or `B == 0` returns a scalar and ignores `B` [Fixed]

**Severity:** Medium · **Area:** Parametric tables · *Reproduced*

**Location:** `R/mortalityTable.MakehamGompertz.R:58-62`

In the degenerate branch, `deathProbs = 1 - exp(-A)` is a scalar (one value for
121 ages), and for `c == 1, B ≠ 0` the force of mortality is `A + B`, not `A`.
`mortalityTable.MakehamGompertz(A = 0, B = 0.01, c = 1)` returns `q = 0` with length 1.
The prototype (`B = 1, c = 1`) itself hits this branch.

**Suggested fix:** `deathProbs = rep(1 - exp(-(A + B)), length(ages))` when `c == 1`,
and `rep(1 - exp(-A), …)` when `B == 0`. Add a validity check that `length(deathProbs)
== length(ages)` ([MT-028](#mt-028)).

**Resolution (2026-12-10):** `c == 1` gives the constant force `A + B`, `B == 0` gives `A`, both as a vector over all ages. Regression test.

<a id="mt-015"></a>
### MT-015 — Lower-priority library overrides higher-priority one when a package is installed twice [Fixed]

**Severity:** Medium · **Area:** Loader · *Code reading*

**Location:** `R/mortalityTables.load.R:33-61`, `R/mortalityTables.list.R:21-32`

When a package is present in several libraries (e.g. user and site library), the
loader evaluates the script from **every** library in `.libPaths()` order. The last
one wins, which is the *lowest*-priority, often older, copy. This is the reverse of
R's own lookup rule. `mortalityTables.list()` also returns duplicate names. Under
`devtools::load_all()`, the scripts come from the installed copy while their
`system.file()` calls resolve to the source tree, so script and data can come from
two different versions.

**Suggested fix:** Use the first match per package name only (`find.package()` does
this). Deduplicate the list. Document that `load_all()` users need to reinstall
before testing table definitions (as `AGENTS.md` already recommends).

**Resolution (2026-12-10):** The loader and `mortalityTables.list()` keep only the first copy of each package along `.libPaths()` (`packs[!duplicated(basename(packs))]`), like `library()`; the list is deduplicated. The help page documents the rule and the `load_all()` caveat. Regression test with the same fake extension package in two temporary libraries.

<a id="mt-016"></a>
### MT-016 — Table definition scripts leave helper objects in, and attach packages to, the user session [Fixed]

**Severity:** Medium · **Area:** Loader / data · *Reproduced*

**Location:** all `inst/extdata/*.R`, e.g. `PensionTables_USA_PensionPlan_RP2014.R`

Loading `USA_PensionPlan_RP2014` leaves `name`, `my.natrim`, `RP2014.ages`,
`RP2014.improvement.male(.full)`, `RP2014.improvement.female(.full)` in the global
environment. A user variable called `name` is overwritten. Other scripts leave e.g.
`AVOe2005R.exakt.data`, `AVOe2005R_gen`, `AVOe2005R.trend.damping`,
`AVOe2005R.av.base`. Every script runs `stopifnot(require(...))`, which attaches
packages (`MortalityTables`, and for some scripts `tidyverse`, `reshape2`, `pracma`,
`MortalityLaws`) to the search path.

**Suggested fix:** Solved structurally by evaluating in a private environment
([MT-012](#mt-012)). Until then, wrap helpers in `local({ … })` and use
`requireNamespace()` + `pkg::fun` instead of `require()`.

**Resolution (2026-12-12, for 2.1.0):** Helper objects stay in the script's private environment ([MT-012](#mt-012)); damping functions stored in tables keep it as their enclosure. All 27 bundled scripts drop `stopifnot(require(methods), require(utils), require(MortalityTables))`. The MCMC and VU-Gesamtbestand scripts check `dplyr`, `tidyr`, `reshape2` (and `pracma`, `MortalityLaws`) with `requireNamespace()` and call them as `pkg::fun`; the `%>%` pipes became intermediate variables (no change of the R requirement). Loading no longer attaches any package. The census data frames `mort.AT.census.ALL.*` / `mort.DE.census.ALL.*` are no longer exported (no use in either package's code, docs or tests).

<a id="mt-017"></a>
### MT-017 — Austrian observed population script needs dplyr but does not load it [Fixed]

**Severity:** Medium · **Area:** Data · *Reproduced*

**Location:** `inst/extdata/MortalityTables_Austria_PopulationObserved.R:57-59`

The graduated-table loop uses `%>%`, `filter()` and `arrange()` but the script only
requires `methods`, `utils`, `MortalityTables`. In a clean session it fails with
"could not find function `%>%`". If `magrittr` happens to be attached without
`dplyr`, `filter` resolves to `stats::filter` and fails differently.
`mortalityTables.load("Austria_PopulationObserved")` therefore works only when the
user has loaded the tidyverse beforehand.

**Suggested fix:** Rewrite with base R (`subset()`, `order()`), so the bundled table
does not depend on a suggested package.

**Resolution (2026-12-10):** The loop uses base R subsetting and `order()`. Regression test loads the script in a session without dplyr.

<a id="mt-018"></a>
### MT-018 — Loading `"*"` aborts when optional packages are missing [Fixed]

**Severity:** Medium · **Area:** Loader / data · *Code reading*

**Location:** `inst/extdata/MortalityTables_Austria_PopulationMCMC.R:1`,
`MortalityTables_Austria_VUGesamtbestand_2012-16.R:4`

These scripts start with `stopifnot(require(tidyverse), require(reshape2), …,
require(MortalityLaws))`. If any of these suggested/enhanced packages is missing, the
script stops with an error, and `mortalityTables.load("*")` or `"Austria_*"` aborts at
that point, so later datasets are not loaded either.

**Suggested fix:** Either rewrite in base R, or check `requireNamespace()` and skip the
dataset with a warning. In the loader, wrap each script evaluation in `tryCatch()` so
one failing dataset does not stop the others.

**Resolution (2026-12-10):** The MCMC and VU-Gesamtbestand scripts check their optional packages with `requireNamespace()` and stop with a clear message if one is missing. The loader evaluates each script inside `tryCatch()` and turns any error into a warning naming the file, so the remaining datasets are still loaded. Regression test with a fake extension package containing a failing and a working dataset.

<a id="mt-019"></a>
### MT-019 — MP2014 CSV files actually contain Scale MP-2016 [Fixed]

**Severity:** Medium · **Area:** Data provenance · *Code reading*

**Location:** `inst/extdata/USA_PensionPlans_MP2014_Male.csv`, `…_Female.csv`

The first line of both files reads `"Scale MP-2016, Males"` / `"Scale MP-2016,
Females"`, while file names, comments and table names say MP-2014. Either the
wrong scale was bundled or the header is wrong.

**Suggested fix:** Compare against the SOA publications (`data-raw/USA_RP2014_MP2014_PensionPlan.xlsx`).
Then either replace the data with MP-2014 or rename tables/documentation to
"RP-2014 with MP-2016". Record the edition in the table's `data$dim`.

**Resolution (2026-12-10):** The source workbook `data-raw/USA_RP2014_MP2014_PensionPlan.xlsx` also contains Scale MP-2016 (years 1951–2032), so the data is MP-2016 and only the labels were wrong. Comments in the table script and the international overview vignette now say MP-2016. The CSV file names were kept: renaming them breaks the old script of an installed older version, which the loader also evaluates ([MT-015](#mt-015)).

<a id="mt-020"></a>
### MT-020 — `generateAgeShift` fails for equally spaced birth years [Fixed]

**Severity:** Medium · **Area:** Age-shift tables · *Reproduced*

**Location:** `R/mortalityTable.ageShift.R:46-50`

`mapply(rep, …, SIMPLIFY = TRUE)` returns a matrix when all intervals have the same
length; `unlist()` leaves it as a matrix and `data.frame(shifts = <matrix>, row.names
= …)` fails. `generateAgeShift(1, c(1950, 1960, 1970))` errors with
"row names supplied are of the wrong length". Unequal intervals (as in the example)
work.

**Suggested fix:** Use `rep(initial + step * seq_along(lns) - step, times = lns)`
(or `SIMPLIFY = FALSE`).

**Resolution (2026-12-10):** `generateAgeShift()` uses `rep(…, times = lns)`. Regression test with equally spaced birth years.

<a id="mt-021"></a>
### MT-021 — `pT.setDimInfo` stores dimensions in the wrong place; `yx` sub-table skipped by pension helpers [Fixed]

**Severity:** Medium · **Area:** Pension tables · *Reproduced*

**Location:** `R/utilityFunctions.R:513-542` (`pT.setDimInfo`), `:782-794` (`mT.round`),
`:872-885` (`mT.cleanup`)

* `pT.setDimInfo` writes the dimensions to `tbl@data[...]` / replaces `tbl@data`,
  while `mT.setDimInfo` and all plotting code use `tbl@data$dim`. With `append =
  FALSE` it also discards all other entries of `tbl@data`.
* `pT.setDimInfo`, `mT.round(<pensionTable>)` and `mT.cleanup(<pensionTable>)` handle
  nine sub-tables but skip `yx`.

**Suggested fix:** Use `tbl@data$dim` as in `mT.setDimInfo`. Iterate over a single
list of sub-table slot names (including `yx`) shared by all pension helpers. When
rounding `yx`, remember that it holds an age difference, not a probability.

**Resolution (2026-12-11):** All pension helpers loop over one internal list of sub-table slots (`pensionTableSubtables`, including `yx`): `pT.setDimInfo`, `mT.round` and `mT.cleanup`. `pT.setDimInfo` stores the dimensions of the pension table in `data$dim` and keeps its other `data` entries (also with `append = FALSE`). Rounding `yx` (a `mortalityTable.ageValues` since [MT-060](#mt-060)) rounds the ages to `digits` decimals, which is harmless. Regression test.

<a id="mt-022"></a>
### MT-022 — `mT.switchover` combines tables positionally and ignores the target's projection [Fixed]

**Severity:** Medium · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:687-708`

The weights are computed from `ages(to)` but applied element-wise to
`table@deathProbs` and `to@deathProbs`. With different age ranges the result is
recycled (warning) and misaligned. Only the raw `deathProbs` of `to` are used: its
trend, improvements, loading and modification are dropped, while the trend of
`table` is applied to the blended base. Custom `weights` must silently match the
table length.

**Suggested fix:** Align both base tables by age (`fillAges` on `ages(table)`).
Document that only base tables are blended and the projection of `table` applies to
the result, or return a `mortalityTable.mixed`-like object with age-dependent weights
instead.

**Resolution (2026-12-10):** The base table of `table` is combined, age by age, with `periodDeathProbabilities(to, Period = baseYear(table), ages = ages(table))`, so the trend, loading and modification of `to` are respected and any table class can be the target. The projection of `table` applies to the result (documented). Weights need one value per age; ages with a non-zero weight that `to` does not cover give an error. Regression test with tables of different age ranges and a trended target.

<a id="mt-023"></a>
### MT-023 — `mT.fillAges` misaligns improvement factors; no-op/garbage for other classes [Fixed]

**Severity:** Medium · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:127-159`

* `improvementFactors`: `ages` and `deathProbs` are extended but `improvement`
  (vector or matrix) is not, so it is recycled against the new age vector (warning,
  wrong factors).
* `observed`: `deathProbs` is a data frame; `fillAges` treats it as a vector.
* `mixed`, `jointLives`: no `ages`/`deathProbs` slots, so the call silently returns
  the table unchanged.
* `ageShift`: index-based shifting at the extended ends now uses filled values.

**Suggested fix:** Make `mT.fillAges` an S4 generic with methods per class (fill
improvement vectors and matrix rows, observed rows, recurse into mixed components),
and an error for unsupported classes.

**Resolution (2026-12-11):** `mT.fillAges` is an S4 generic (like `mT.round` and `mT.cleanup`) with methods for period tables (base table, exposures, loadings, raw data), trend projections (also `trend`, `trend2`), improvement factors (vector, or matrix rows with age row names), observed tables (rows; the year column names are kept; the method lives in `R/mortalityTable.observed.R` because of the collate order), mixed and joint-life tables (all components), pension tables (all sub-tables), and lists/arrays (`NA` entries kept). Other classes give an error. For age-shift tables the shifted ages are looked up in the filled base table; this is documented. Regression test: probabilities at the original ages are unchanged for trend, two-trend and improvement tables.

<a id="mt-024"></a>
### MT-024 — `mT.extrapolateTrendExp` treats `idx` as a vector index, docs say age [Fixed]

**Severity:** Medium · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:243-283`

`idx` is documented as "Index (typically age)" and the example says "extrapolate the
trend exponentially from age 95", but it is passed directly as a vector index. For
tables starting at age 0 this is off by one (index 95 = age 94). For a table with
ages 50–59, `idx = 55` fails with "subscript out of bounds". The example plot label
says "from age 85". `mT.extrapolateProbsExp` correctly converts its `age` argument
with `match()`.

**Suggested fix:** Rename the argument to `age` (keeping `idx` as a deprecated alias),
convert with `match(age, ages(table))`, and stop with a clear error if the age is not
in the table. Fix the example text.

**Resolution (2026-12-10):** `mT.extrapolateTrendExp(table, age, up, idx)` converts the age with `match(age, ages(table))` and stops with a clear error for an age outside the table. `idx` keeps its old meaning (vector position) as a deprecated named argument with a warning. The bundled MCMC script uses the equivalent ages (91, 93, 97; tables are unchanged) and the vignette uses `age = 94` (as its text says). The example label is fixed. Regression test on a table with ages 50–59.

<a id="mt-025"></a>
### MT-025 — `mT.setTrend` defaults the base year to 0 and yields `NA` for uncovered ages [Fixed]

**Severity:** Medium · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:200-233`

* With `baseYear = NULL`, `table@baseYear` is used; for most period tables that is the
  class prototype `0`, so projections run from year 0 without warning.
* `trend[match(table@ages, trendages)]` gives `NA` trend (and `NA` probabilities) for
  ages not covered by `trendages`.
* Title says "Set/Add", but an existing trend is replaced, not added; `mT.addTrend` is
  an alias. No examples.

**Suggested fix:** Require `baseYear` when the table's base year is 0 or missing. Fill
uncovered ages with 0 trend (documented) using `fillAges(..., fill = 0)`. Clarify the
documentation and add an example.

**Resolution (2026-12-10):** `mT.setTrend()` stops if neither `baseYear` nor a table base year is set, fills ages not covered by `trendages` with trend 0, accepts a single trend value, and has an example; the docs say that an existing trend is replaced. Regression test.

<a id="mt-026"></a>
### MT-026 — `mT.round` fails for observed tables [Fixed]

**Severity:** Medium · **Area:** Utilities · *Reproduced*

**Location:** `R/mortalityTable.observed.R:44-49`, `R/utilityFunctions.R:710-735`

The observed method rounds `o@data` (the free-form list slot) instead of
`o@deathProbs` and fails with "non-numeric argument to mathematical function". The
help page says "significant digits" although `round()` rounds decimal places.

**Suggested fix:** Round `o@deathProbs` (data frame columns) and `o@loading`. Change
the documentation to "decimal places" (or use `signif()` if that was intended).

**Resolution (2026-12-10):** The observed method rounds `deathProbs` and `loading`; the help page says decimal places. Regression test.

<a id="mt-027"></a>
### MT-027 — `getCohortTable` / `getPeriodTable` with `ages` build inconsistent objects [Fixed]

**Severity:** Medium · **Area:** Core API · *Reproduced*

**Location:** `R/getCohortTable.R:21-28`, `R/getPeriodTable.R:25-36`

`...` is forwarded to `deathProbabilities()`, so `getCohortTable(p, YOB = 1960, ages =
60)` stores `ages = 60:62` but a single `deathProbs` value. The cohort table name is
built with `paste()` and default separator: `"Name ,  YOB  1960"`.

**Suggested fix:** Accept `ages` explicitly and use it for both slots. Use `paste0()`
for the name, as `getPeriodTable` does.

**Resolution (2026-12-10):** Both methods take `ages` (after `...`, the generic signatures are unchanged) and use it for both slots; the cohort name uses `paste0()`. Regression test with reordered ages and an age outside the table.

<a id="mt-028"></a>
### MT-028 — No validity checks on table classes; probabilities can leave [0, 1] [Fixed]

**Severity:** Medium · **Area:** Core classes · *Reproduced*

**Location:** class definitions in `R/mortalityTable*.R`

* No `validity` functions exist. `mortalityTable.period(ages = 0:5, deathProbs =
  c(.1, .2))` is accepted. The class prototype itself is inconsistent (`ages = 0:120`,
  121 values; `deathProbs = rep(1, 120)`).
* Loadings, `mT.scaleProbs`, backward trend projections and negative trends produce
  `q > 1` silently (`setLoading(…, 0.5)` on `q = 1` gives 1.5; a backward-projected
  trend gave 1.2). Downstream, joint-life products then turn negative.
* Trend/improvement vectors are not checked against the age vector length.

**Suggested fix:** Add `setValidity` for structural checks (lengths of `ages`,
`deathProbs`, `trend`, `trend2`, `improvement`, `exposures`; matrix dimnames).
Optionally cap final probabilities at 1 with a warning, or provide `mT.cap()`. Keep
the documented exceptions: `NA` for undefined cells, the `mortalityTable.NA`
sentinel, and pension `yx` tables, which hold age differences rather than
probabilities.

**Resolution (2026-12-10):** `setValidity()` for `mortalityTable.period` (and thereby all derived classes: lengths of `ages`, `deathProbs` and `exposures`, unique ages), `trendProjection` (`trend`, `trend2`), `improvementFactors` (vector length or matrix rows and year column names), `observed` (data frame dimensions) and `mixed` (finite weights, non-zero sum). The prototypes of the period, trend and improvement classes now have 121 values for ages 0–120. All 502 bundled tables pass the checks. Values are deliberately not range-checked, because pension `yx` tables are period tables holding age differences; the `[0, 1]` part is now tracked as [MT-060](#mt-060).

<a id="mt-029"></a>
### MT-029 — `lifeTable` ignores the age offset and appends two extra ages [Fixed]

**Severity:** Medium · **Area:** lifecontingencies bridge · *Code reading*

**Location:** `R/lifeTable.R:23-34`

`probs2lifetable(qx)` always starts at age 0, so a table with ages 60–120 becomes a
life table for ages 0–60. If the last `qx` is not 1, two ages with `q = 1` are
appended, where one would close the table. If the last value is `NA`, the `if`
fails. If `lifecontingencies` is missing, the function returns the warning text
instead of signalling clearly.

**Suggested fix:** Pad the vector to start at age 0 (e.g. with `q = 0` for ages below
the first age, documented) or pass the age offset through. Append a single `1`. Use
`isTRUE(qx[length(qx)] != 1)`. Move `lifecontingencies` to Suggests
([MT-044](#mt-044)).

**Resolution (2026-12-10):** `lifeTable()` takes an `ages` argument, pads ages below the first age with `q = 0`, appends a single `q = 1`, uses `isTRUE()` for the check and stops if lifecontingencies is missing. Regression test (run with lifecontingencies installed). lifecontingencies moved to Suggests ([MT-044](#mt-044)).

<a id="mt-030"></a>
### MT-030 — Plot functions ignore a user `xlab`; comparison plot fails for data frames [Fixed]

**Severity:** Medium · **Area:** Plotting · *Reproduced*

**Location:** `R/plotMortalityTableComparisons.R:40-57, 94`, `R/plotMortalityTrend.R:92`,
`R/makeQxDataFrame.R:80-85`

* `xlab("Alter")` is added after `scale_x_continuous(name = xlab)`, so a
  user-supplied `xlab` is always replaced by "Alter".
* `plotMortalityTableComparisons(<data.frame>)` without `reference` sets `reference =
  NULL` and then fails at `reference@name`.
* The normalization warning concatenates ages without separators
  ("0123456789101112…").

**Suggested fix:** Drop the trailing `xlab("Alter")`. Fall back to a generic y label
when `reference` is `NULL`. Format the warning with `paste(range…)` or
`findIntRuns()`.

**Resolution (2026-12-11):** The trailing `xlab("Alter")` is removed from the comparison and trend plots, so a user `xlab` is kept; the default stays "Alter" (set by `if (missing(xlab))`). Without `reference`, the comparison plot uses the first table of `data` also for a list of tables (as documented); a data frame is plotted as given, with a generic y label. The normalization warning lists the ages with `findIntRuns()` ("63,64", "70-100"). Regression tests.

<a id="mt-031"></a>
### MT-031 — Vignette joint-life examples claim equivalences that do not hold [Fixed]

**Severity:** Medium · **Area:** Documentation · *Reproduced*

**Location:** `vignettes/using-the-mortalityTables-package.Rmd:530-550`

* "Two-life joint-life state with a 48-year age difference" shows `YOB = c(1977,
  2025)` (second life 48 years **younger**) and `YOB = 1977, ageDifferences = 48`
  (second life treated as 48 years **older**) as equivalent.
* "All following calls describe the same joint-life configuration": the three
  five-life forms derive different birth years for the other lives
  ([MT-004](#mt-004)). They only agree today because `YOB` is ignored
  ([MT-002](#mt-002)).
* `deathProbabilities(table.JL, ageDifferences = …) # valid for period tables` does
  not reach the "ageDifferences only" case: `YOB` defaults to 1975, so it silently
  computes a 1975 cohort.

**Suggested fix:** Update the vignette after fixing [MT-002](#mt-002),
[MT-004](#mt-004) and [MT-005](#mt-005), and add `stopifnot(all.equal(...))` checks
for the claimed equivalences so the vignette build catches regressions.

**Resolution (2026-12-10):** The 48-year example now uses `YOB = c(1977, 1929)` (second life older). With [MT-004](#mt-004) fixed, the five-life forms agree. The "valid for period tables" line is now a `periodDeathProbabilities()` call. A hidden vignette chunk checks all claimed equivalences with `stopifnot(all.equal(...))`. The list of input forms was updated with [MT-005](#mt-005).

**Update (2026-12-11):** As requested by the maintainer, the 48-year example now has a younger second life (father and son): `YOB = c(1977, 2025)` and `ageDifferences = -48`. The vignette explains that before the son is born, the joint-life probability is the father's death probability. The hidden check chunk compares both forms.

<a id="mt-032"></a>
### MT-032 — `commutationNumbers`: `dx` at the last age inconsistent with `qx`; numeric method needs `ages` [Fixed]

**Severity:** Low · **Area:** Commutation · *Reproduced*

**Location:** `R/commutationNumbers.R:32-47`

* `dx = -diff(c(lx, 0))` sets `d_ω = l_ω` regardless of `q_ω`, while `Cx`, `Mx`, `Rx`
  use `qx`. For `q = (0.1, 0.2, 0.3)` the last row has `dx = 72000` but `Cx = 21600`.
* The numeric method has no default for `ages`; `commutationNumbers(c(.1, .2, 1))`
  fails with an unrelated data-frame error. The fixed radix of 100,000 is
  undocumented.

**Suggested fix:** `dx = lx * qx`. Either default `ages = seq_along(object) - 1` or
stop with a clear message. Document the radix and the assumption that the table is
closed (`q_ω = 1`).

**Resolution (2026-12-10):** `dx = lx * qx`; the numeric method has the generic's signature with `ages` defaulting to `0, 1, …`. Radix and the closed-table assumption are documented. Regression test.

<a id="mt-033"></a>
### MT-033 — `mortalityImprovement` fails when `ages` is passed [Fixed]

**Severity:** Low · **Area:** Trend helpers · *Reproduced*

**Location:** `R/mortalityImprovement.R:26-38`

`names(lambda) = ages(object)` assumes the full age range; passing `ages = 61`
through `...` fails with "'names' attribute [3] must be the same length as the vector
[1]". `q = 0` gives `NaN`/`Inf` without notice.

**Suggested fix:** Add an explicit `ages` argument and use it for the names.

**Resolution (2026-12-10):** The method takes an explicit `ages` argument and uses it for the probabilities and the names. Regression test.

<a id="mt-034"></a>
### MT-034 — `fillAges` never sets names [Fixed]

**Severity:** Low · **Area:** Core helper · *Reproduced*

**Location:** `R/fillAges.R:20`

`setNames(result, neededAges)` is computed and discarded; `result` is returned
unnamed. Several callers strip names explicitly, so check them before enabling names.

**Suggested fix:** Either `result = setNames(result, neededAges)` (and verify
`makeQxDataFrame`, `mortalityImprovement`, `pensionTableProbArrange`), or delete the
line.

**Resolution (2026-12-10):** The discarded `setNames()` line was removed; `fillAges()` keeps returning an unnamed vector (no behaviour change for callers).

<a id="mt-035"></a>
### MT-035 — `setModification` generic default is a number, not a function [Fixed]

**Severity:** Low · **Area:** Core API · *Reproduced*

**Location:** `R/setModification.R:28-35`

`setModification(tbl)` fails because the default `modification = 0` cannot be
assigned to a `function` slot.

**Suggested fix:** Default to `identity` (which also resets a modification).

**Resolution (2026-12-10):** Default is `identity`, documented as removing the modification. Regression test.

<a id="mt-036"></a>
### MT-036 — `transitionProbabilities` validates `retirement` twice and warns twice [Fixed]

**Severity:** Low · **Area:** Pension tables · *Reproduced*

**Location:** `R/pensionTable.R:149-177, 235-250`

The block at lines 167–177 repeats the validation after `ap` has already been
computed, so an invalid `retirement` gives two identical warnings. The retirement
logic is duplicated between the cohort and period methods. The meaning of a numeric
`retirement` (transition with probability 1 at age `retirement - 1`, i.e. retired at
the start of age `retirement`) is not documented.

**Suggested fix:** Remove the second block. Factor the retirement table construction
into a helper used by both methods. Document the convention.

**Resolution (2026-12-11):** The retirement table is built by one internal helper `pensionRetirementTable()` used by the cohort and the period method; the duplicated validation is gone, so an invalid `retirement` gives one warning. The convention (retirement age r: transition with probability 1 at age r - 1, retired from the start of age r) is documented in both methods. Regression test.

<a id="mt-037"></a>
### MT-037 — Age-shift edge cases: empty prototype, negative shift padding, docs describe a `YOB` column [Fixed]

**Severity:** Low · **Area:** Age-shift tables · *Reproduced*

**Location:** `R/mortalityTable.ageShift.R:9, 27-29`, `R/ageShift.R:29-45`,
`R/deathProbabilities.R:32-42`

* `ageShift()` on a table without shifts (the prototype) fails with "argument is of
  length zero".
* Negative shifts pad young ages with `q = 0` instead of the first available
  probability; non-integer shifts break the index arithmetic.
* The slot documentation describes "columns `YOB` and `shifts`", but the code looks
  up row names; the source comment notes this as a TODO.
* Typo in `@describeIn`: "mortalityTagle".

**Suggested fix:** Return a shift of 0 when no shifts are defined. Shift by age lookup
with `fillAges`, padding with the boundary value. Accept either representation and
document it. Validate that shifts are integers.

**Resolution (2026-12-11):** `ageShift()` uses an internal `ageShiftTable()` that accepts both representations (birth years as row names, as created by `generateAgeShift`, or a column `YOB`; shifts in the column `shifts` or the first other column) and works as a step function (before the first birth year: first shift, after the last: last shift, in between: the previous given birth year). Without shifts (e.g. the prototype) the shift is 0. A validity check requires numeric, unique birth years and whole-number shifts; `NA` shifts stay allowed, because the DAV 2004-R 1st-order shifts are undefined for early birth years. `shiftedProbabilities()` pads below the first age with the first probability (previously 0), as above the last age. This changes 96 of 2270 bundled evaluations, all at the youngest ages (at most the first 13) of the age-shift tables (AVÖ 1996-R, AVÖ 2005-R, DAV 1994-R, DAV 2004-R, EROM/EROF G1950), where the value was 0 before. The slot documentation describes both representations; the broken roxygen line in the class description is fixed. Regression tests; the MT-013 test now expects the first probability below the table.

<a id="mt-038"></a>
### MT-038 — `fitExpExtrapolation` edge cases (last index, first index, non-positive values) [Fixed]

**Severity:** Low · **Area:** Utilities · *Reproduced*

**Location:** `R/utilityFunctions.R:59-80`

* `idx == length(data)` with `up = TRUE`: `(idx + 1):length(data)` counts down and
  appends two values (length 3 → 5).
* `idx == 1` with `up = FALSE`: `1:(idx - 1)` is `1:0`.
* `f0 <= 0` (a negative or zero trend is plausible) gives `log()` of a non-positive
  value; an increasing slope makes `A < 0` and the "decay" explodes.
* `browser()` comment left in.

**Suggested fix:** Use `seq_len`/`seq.int` ranges. Return the data unchanged at the
boundaries. Stop with a clear message for non-positive anchors.

**Resolution (2026-12-11):** `fitExpExtrapolation()` now evaluates `f0 * exp(-A (x - idx))` on `seq_len()` ranges, so it also works for negative values (e.g. negative trends) and for increasing data (documented exponential growth). A constant (also 0 with slope 0) is extrapolated as a constant, and the data are returned unchanged when there is nothing to extrapolate. An invalid `idx`, a missing neighbour, `NA` values and the value 0 with a non-zero slope give clear errors. `x0` is still returned with `verbose = TRUE` (`NA` where it does not exist). `mT.extrapolateProbsExp()` reports an age outside the table. The `browser()` comment is gone, and the documentation (numeric vector) has an example. Regression tests in `tests/regressions.R`. The bundled tables are unchanged.

<a id="mt-039"></a>
### MT-039 — Loader warnings are duplicated, garbled, or followed by an error [Fixed]

**Severity:** Low · **Area:** Loader · *Reproduced*

**Location:** `R/mortalityTables.load.R:29-31, 40-42, 58-60`

* `mortalityTables.load()` without arguments warns and then fails with "argument
  'dataset' is missing".
* The first "not found" warning uses `dataset` (the whole vector) instead of `set`,
  so it lists all datasets each time. The second warning repeats per element of
  `package`. Two unknown datasets produce four concatenated warnings.
* `pensionTables.load` doc block has no `@examples` tag (see [MT-045](#mt-045)).
* Nothing is returned, so callers cannot tell which objects were created.

**Suggested fix:** `stop()` (or return invisibly) when `dataset` is missing. Emit one
warning per missing `set`. Return the names of the created objects invisibly.

**Resolution (2026-12-11):** `mortalityTables.load()` without a dataset stops with a clear message. A dataset that is not found gives exactly one warning naming only that dataset (the duplicate second warning is gone). The function returns the names of the loaded datasets invisibly (e.g. `"Austria_Annuities_AVOe2005R"`), not the names of the created objects: those would need the scripts to be evaluated in a private environment, which belongs to [MT-012](#mt-012). Note for that redesign: functions defined in a script (e.g. trend damping functions stored in the tables) would then keep the private environment as their enclosure, so `saveRDS()` of one table would serialize all other objects of the script with it. `pensionTables.load()` documents the return value; it already had an example. Regression test in `tests/regressions.R`.

<a id="mt-040"></a>
### MT-040 — `mT.cleanup` strips observed-table column names; docs promise a mixed-table method [Fixed]

**Severity:** Low · **Area:** Utilities · *Reproduced*

**Location:** `R/mortalityTable.observed.R:112-120`, `R/utilityFunctions.R:798-885`

`unname(o@deathProbs)` removes the column names (years) of the data frame, which makes
it print with empty headers and loses the year labels. The help page says that for
"mixed tables, all components are cleaned", but there is no method for
`mortalityTable.mixed` (or `jointLives`).

**Suggested fix:** Keep data frame dimnames (they carry `years`), or convert to a
matrix with dimnames. Add methods for `mixed`/`jointLives` that recurse into
components, or correct the documentation.

**Resolution (2026-12-11):** The observed method of `mT.cleanup()` keeps the column names (observation years) of the data frame and only resets the row names. New methods for `mortalityTable.mixed` (both components) and `mortalityTable.jointLives` (the tables of all lives). Regression tests in `tests/regressions.R`.

<a id="mt-041"></a>
### MT-041 — Weibull/Makeham-Gompertz: constructor defaults differ from prototypes; docs contradict [Fixed]

**Severity:** Low · **Area:** Parametric tables · *Code reading*

**Location:** `R/mortalityTable.Weibull.R`, `R/mortalityTable.MakehamGompertz.R`,
`R/mortalityTable.deMoivre.R`

* Weibull prototype `k = 0.005, n = 5`, but `initialize()` defaults are `k = 1, n =
  1`. Makeham-Gompertz prototype `B = 1, c = 1` (degenerate, see
  [MT-014](#mt-014)).
* Docs: Makeham-Gompertz text says maximum age 120, `@slot omega` says "default: 150";
  Weibull text says 150, slot says 120 (code: 120 for both).
* The parametric tables do not close at `omega` (`q_ω < 1`), unlike de Moivre;
  document or close them.
* Typo "dn" in the de Moivre description.

**Suggested fix:** Align defaults and docs; document whether `q_ω` is closed.

**Resolution (2026-12-11):** The Weibull prototype now matches the constructor defaults (`k = 1`, `n = 1`); the Makeham-Gompertz prototype already matched (its `B = 1`, `c = 1` default is documented as a placeholder with constant force 1). The `omega` docs say 120 for both. The class docs state that the parameters define the force of mortality and give the resulting `q_x = 1 - exp(-∫μ)`, and that the tables are not closed at `omega` (`q_ω < 1`), unlike de Moivre (`q_x = 1/(ω - x)`, closed). The typo in the de Moivre description is fixed. Regression test against a numerical integration of μ.

<a id="mt-042"></a>
### MT-042 — RP2014 collar tables share one name; inconsistent sex code `"f"` vs `"w"` [Fixed]

**Severity:** Low · **Area:** Data · *Reproduced*

**Location:** `inst/extdata/PensionTables_USA_PensionPlan_RP2014.R:126-196`,
`inst/extdata/MortalityTables_Austria_PopulationObserved.R:29`

* `RP2014.male`, `.whitecollar` and `.bluecollar` are all named "RP2014, male"
  (`nameRP14(desc = "male")` ignores the collar), so plots cannot tell them apart.
* `mort.AT.observed.female` uses `sex = "f"`; every other bundled table uses `"w"`.
  Plots grouped by `sex` split females into two groups.

**Suggested fix:** Pass the collar into the table name. Use `"w"` consistently, or
document the code list (cf. `data-raw/DimensionalInformation_Overview.xlsx`).

**Resolution (2026-12-11):** The RP2014 pension tables carry the collar in their name ("RP2014 White Collar, male"); the sub-table names get the missing space ("RP2014 White Collar, qax, active males"). The sex code in the `dim` information is `"w"` for all bundled female tables: the Austrian observed table (was `"f"`), the yearly graduated Austrian tables (were `"M"`/`"F"`/`"U"`, now `"m"`/`"w"`/`"u"`) and VU-Gesamtbestand 2012-16 (was `"f"`). The array indices of the last two keep the codes of the source data (`mort.AT.observedGraduated[["F", …]]`, `VU.Gesamtbestand[["f"]]`), so existing code keeps working. Checked after a fresh installation: all loaded tables use `m`, `w`, `u` (or `"(all)"`). Regression test.

*Note (maintainer, 2026-12-11):* In the long run, the sex codes should be English (e.g. `"m"`/`"f"`/`"u"`), together with the translation of labels ([MT-056](#mt-056)). That change needs a NEWS entry, as code that groups or filters by `dim$sex` depends on it.

<a id="mt-043"></a>
### MT-043 — Whittaker example smooths the wrong table; obscure errors for unsupported classes [Fixed]

**Severity:** Low · **Area:** Smoothing · *Reproduced*

**Location:** `R/whittaker.mortalityTable.R:56-62, 89-91`

* The "missing values are interpolated" example creates `obsTable.missing` but
  smooths `obsTable`, so the example does not demonstrate interpolation.
* For `mixed`/`jointLives` (no `deathProbs` slot) and `observed` (data frame) the
  function fails with low-level slot or arithmetic errors, though the docs accept
  "any `mortalityTable`-derived class".

**Suggested fix:** Use `obsTable.missing` in the example. Check `is(table,
"mortalityTable.period")` and stop with a clear message otherwise.

**Resolution (2026-12-10):** The example smooths `obsTable.missing`; non-period tables stop with a clear message. Regression test.

<a id="mt-044"></a>
### MT-044 — Dependency declarations: unused `pracma`, `ggplot2` in Depends, optional packages under Enhances [Fixed]

**Severity:** Low · **Area:** Packaging · *Code reading*

**Location:** `DESCRIPTION`, `R/whittaker.mortalityTable.R:67-68`, `README.Rmd:14-16`

* `pracma` is imported (`@import pracma`) but no function from it is used; the
  package has its own `whittaker.interpolate`.
* `ggplot2` is in `Depends` (attached for users); `Imports` plus re-export would be
  the modern choice. Changing this affects users who rely on ggplot2 being attached,
  so mention it in NEWS.
* `MortalityLaws` (`mT.fitExtrapolationLaw`) and `lifecontingencies` (`lifeTable`) are
  used conditionally via `requireNamespace()` and in examples; they belong in
  `Suggests`, not `Enhances`.
* `tidyverse` in `Suggests` is very heavy for a vignette dependency; the vignettes use
  only a few dplyr/tidyr verbs.

**Suggested fix:** Drop `pracma`; move the conditional packages to `Suggests`;
consider `ggplot2` → `Imports`; narrow `tidyverse` to the actual packages.

**Resolution (2026-12-10):** `pracma` is no longer imported; it moved to Suggests together with `MortalityLaws` and `lifecontingencies` (pracma is still used by the bundled `Austria_PopulationMCMC` table script). `library(pracma)` was removed from `README.Rmd`. `ggplot2` stays in Depends and `tidyverse` in Suggests, because changing them affects users and the vignettes.

<a id="mt-045"></a>
### MT-045 — Documentation errors and typos (slot names, missing `@examples`, wrong titles) [Fixed]

**Severity:** Low · **Area:** Documentation · *Code reading*

* `R/pensionTable.R:53` and vignette line 859 list a slot `qxw`; the slot is `qwy`.
  The vignette list keeps stray `}` characters from the Rd conversion.
* `R/utilityFunctions.R:619` (`pT.getSubTable`) lists the key `qwx` (actual `qwy`) and
  omits `apx`.
* `R/mortalityTables.load.R:67-78`: typo "lifpensione"; the example lines of
  `pensionTables.load` have no `@examples` tag and appear in the description.
* `R/plotMortalityTrend.R:39`: `#'#' @import scales` (broken tag); example with
  `Period = 1999` is titled "Period 2002"; `ylab` doc copied from the q_x plot.
* `legend.justification` documented as `c(1,)`.
* Vignette: `mT.scaleProbs(factor = 1.25, name.postfix = "10% security added")`.
* `mT.fitExtrapolationLaw` example comment says "exponentially extrapolate", but it
  fits the Opperman law; stores the key `fit` twice in `extrapolationData`.
* Numerous spelling errors (e.g. "improvment", "publisheing", "thables", "Projetion",
  "constand", "healty", "disablity", "equla").

**Suggested fix:** Correct the roxygen comments, regenerate `man/` with
`roxygen2::roxygenise()`, and re-render the vignette. Consider running
`spelling::spell_check_package()`.

**Resolution (2026-12-10):** Fixed: `qxw`/`qwx` → `qwy` (roxygen and vignette, including stray braces), `apx` added to `pT.getSubTable`, `pensionTables.load` gets an `@examples` section (without `"*"`, which also loads third-party packages), `lifpensione`, `#'#' @import scales`, the trend example title, `ylab`/`legend.position`/`legend.justification` defaults, the `mT.scaleProbs` name in the vignette, the `mT.fitExtrapolationLaw` example comment and duplicate `fit` key (the fit result is now stored as `result`), and the listed spelling errors. The `mT.extrapolateTrendExp` example text is left for [MT-024](#mt-024).

<a id="mt-046"></a>
### MT-046 — No automated tests [Fixed]

**Severity:** High · **Area:** Process

The package has no `tests/` directory. All of the calculation bugs above were found
with simple fixture checks of the kind proposed in `AGENTS.md`.

**Suggested fix:** Add base-R assertions under `tests/` (no new dependency needed),
starting with regression tests for each fixed issue, and the following invariants:

* For every single-life class with identity modification: period `P`, age `x` equals
  cohort `P - x`, age `x` (trend, two-trend, improvement vector/matrix, age-shift,
  observed).
* Explicit `ages` requests: reordered ages, ages outside the domain (`NA`), tables not
  starting at 0.
* Mixed/switchover with unequal domains.
* Pension transition matrices: row sums equal 1, cohort and period paths.
* Joint lives with trended tables and each documented input form.
* Loader: load a known dataset in a fresh session and check one published value.

**Progress (2026-12-10):** `tests/regressions.R` contains regression tests for the
issues fixed so far and runs under `R CMD check`. The invariant tests above are still
to be written.

**Resolution (2026-12-11):** New `tests/invariants.R` (base R, runs under `R CMD check` next to `tests/regressions.R`). Fixtures start at age 60 and cover period (with loading), trend, damped trend, two trends, improvement vector and matrix, age shift, observed, Makeham-Gompertz, Weibull, de Moivre, `ageValues`, mixed (also with unequal age ranges) and joint lives. The invariants: (1) period `P` at age `x` equals cohort `P - x` at age `x`, for periods before, at and after the base year and at the damping and improvement-matrix boundaries; (2) explicit, reordered ages give the same values as the full vector, and ages outside the table give `NA`; (3) values lie in `[0, 1]` (or the range of an `ageValues` table); (4) `getPeriodTable()`/`getCohortTable()` reproduce the source slice (loading applied once); (5) mixed tables are the weighted average at the same ages; (6) joint lives give `1 - prod(1 - q_i)`, and all three input forms agree; (7) pension transition matrices of a fixture and of RP2014 (male and female) have entries in `[0, 1]` and row sums 1, for cohorts and periods, with and without `retirement` (RP2014 rows of unpublished ages are skipped); (8) the loader lists and loads `Austria_Annuities` and reproduces a value of the AVÖ 2005-R CSV. The invariants found one more defect, now fixed: `getPeriodTable()`/`getCohortTable()` of a `mortalityTable.ageValues` table failed the `[0, 1]` validity check, so they now keep the value range of the source table. For joint lives the diagonal holds only where all lives are inside their tables: above the last age, the last value is used, and for a table not closed with `q = 1` it comes from different calendar years in the period and cohort views (documented behaviour). Against master 25df1f9, the suite stops at the age-shift `YOB` column ([MT-037](#mt-037)).

<a id="mt-047"></a>
### MT-047 — R CMD check WARNING: `agesJoint` undocumented, stale `age` parameter [Fixed]

**Severity:** Low · **Area:** Documentation · *Reproduced (R CMD check)*

**Location:** `R/mortalityTable.jointLives.R:232-264, 285-310`

```
Undocumented arguments in Rd file 'deathProbabilities.Rd': 'agesJoint'
Documented arguments not in \usage in Rd file 'deathProbabilities.Rd': 'age'
Undocumented arguments in Rd file 'periodDeathProbabilities.Rd': 'agesJoint'
```

**Suggested fix:** Replace `@param age` by `@param agesJoint` in both blocks and
regenerate `man/`.

**Resolution (2026-12-10):** `@param age` replaced by `@param agesJoint` in both joint-life method blocks; R CMD check no longer warns.

<a id="mt-048"></a>
### MT-048 — R CMD check NOTE: LICENSE is the full MIT text instead of the DCF stub [Fixed]

**Severity:** Low · **Area:** Packaging · *Reproduced (R CMD check)*

With `License: MIT + file LICENSE`, CRAN expects `LICENSE` to contain only the
two-line stub (`YEAR:` / `COPYRIGHT HOLDER:`). The file currently contains a header
with two alternative e-mail addresses plus the full license text, which gives
"License stub is invalid DCF" and would be rejected on CRAN submission.

**Suggested fix:** Reduce `LICENSE` to
```
YEAR: 2016-2025
COPYRIGHT HOLDER: Reinhold Kainhofer
```
and put the full text into `LICENSE.md` (listed in `.Rbuildignore`), as
`usethis::use_mit_license()` does.

**Resolution (2026-12-10):** `LICENSE` is the two-line stub, the full text is in `LICENSE.md` (excluded in `.Rbuildignore`); R CMD check no longer reports the NOTE.

<a id="mt-049"></a>
### MT-049 — R CMD check NOTE: untracked `International_Tables_List.Rmd` has no vignette engine [Fixed]

**Severity:** Low · **Area:** Packaging · *Reproduced (R CMD check)*

`vignettes/International_Tables_List.Rmd` (untracked) has `output: html_document`
and no `%\VignetteIndexEntry` / `%\VignetteEngine`, so R CMD check reports
"Files named as vignettes but with no recognized vignette engine". Rendered
`*.html`/`*.R` files also sit in `vignettes/` (ignored by git, but present in the
build input).

**Suggested fix:** Either add vignette metadata or move the file out of `vignettes/`
(e.g. to `Concepts/` or `inst/doc-src/`). Add it to `.Rbuildignore` until it is
finished.

**Resolution (2026-12-11):** `vignettes/International_Tables_List.Rmd` is an internal analysis document (overview of tables that could be included), not a vignette, so it and its rendered HTML are excluded from the build in `.Rbuildignore`. The file itself stays untracked.

<a id="mt-050"></a>
### MT-050 — Missing documentation and examples for several exported functions [Fixed]

**Severity:** Low · **Area:** Documentation · *Code reading*

* `mortalityTable.observed`: no example, no description of the nearest-year rule or
  the expected layout of `deathProbs` (data frame: rows = ages, columns = years).
* `mT.setTrend`/`mT.addTrend`, `fitExpExtrapolation`, `pT.getSubTable`,
  `pT.calculateTotalMortality`/`pT.recalculateTotalMortality`,
  `mortalityTable.zeroes`/`once`/`onceAndFuture`, `mortalityTable.NA`: no examples.
* `deathProbabilitiesIndividual`/`periodDeathProbabilitiesIndividual`: the sign
  convention of `ageDifferences` and padding rules are undocumented.
* `calculateImprovements`: the matrix form (row names = ages, column names =
  calendar years, boundary years reused) is undocumented.
* `qx` vs `mx` assumptions: the Makeham-Gompertz/Weibull/whittaker docs do not state
  whether they model forces of mortality, central rates or annual probabilities in
  each step.

**Suggested fix:** Add short runnable examples and `@details` sections.

**Resolution (2026-12-11):** Examples and details added: `mortalityTable.observed` (layout of `deathProbs`, period = column, cohort = diagonal, nearest-year rule with warning), `fitExpExtrapolation`, `pT.getSubTable`, `pT.calculateTotalMortality`/`pT.recalculateTotalMortality` (also: 100,000 starting actives, not 10,000), `mortalityTable.zeroes`/`once`/`onceAndFuture`, `mortalityTable.NA` (placeholder for missing tables). `mT.setTrend`/`mT.addTrend` already had an example (added with an earlier fix), and `deathProbabilitiesIndividual` already documents the sign convention of the age differences and the padding rules. The matrix form of the improvement factors (rows = ages with row names, columns named by calendar years, boundary columns reused) is documented in the class and in `calculateImprovements`. The parametric classes state that they model the force of mortality ([MT-041](#mt-041)), and `whittaker.mortalityTable` that it graduates `q_x` (or `log q_x`), not `m_x`. All new examples run.

<a id="mt-051"></a>
### MT-051 — NEWS/DESCRIPTION not updated for changes after 2.0.6 [Fixed]

**Severity:** Low · **Area:** Packaging · *Code reading*

Commits after the 2.0.6 entry (joint-life rework `6ce291f`, `rbind.expand` →
`rbind_expand` `c868087`, trend extrapolation logging `1dbe7d0`) are not in `NEWS.md`,
and `DESCRIPTION` still says `Version: 2.0.6`, `Date: 2025-12-27`.

**Suggested fix:** Open a `2.0.6.9000` (development) section in `NEWS.md` and bump the
version.

**Resolution (2026-12-11):** No release since 2.0.6 was prepared: the installed copy is a development snapshot and 2.0.6 is still the next public release, so the version stays `2.0.6`. `NEWS.md` merges the development section into a single "2.0.6 (not yet released)" section and adds the missing entries (ADSt 1924/26, joint-life rework, extrapolation logging, internal `rbind_expand` rename). The `Date` field is set at release.

<a id="mt-052"></a>
### MT-052 — `mortalityComparisonTable`: misleading comment, unused `...`, no `NA` handling [Fixed]

**Severity:** Low · **Area:** Utilities · *Code reading*

**Location:** `R/mortalityComparisonTable.R:34-60`

The comment talks about "female:male" ratios (the function is generic); `...` is
documented but unused; `aggregate(..., FUN = mean)` propagates `NA` for any missing
age in a band; requested ages outside a table produce rows named `"NA"`.

**Suggested fix:** Use `deathProbabilities(table, YOB = y, ages = ages)` directly,
pass `na.rm` through, fix the comment.

**Resolution (2026-12-10):** Probabilities are aligned by age with `fillAges()` (ages outside a table give `NA`), the comment is generic, and `na.rm` is passed to `mean`. Regression test.

<a id="mt-053"></a>
### MT-053 — Inconsistent silent defaults for `YOB` / `Period` across generics [Deferred]

**Severity:** Medium · **Area:** API design

**GitLab:** [#14](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/14) — "lifeTable and direct access to deathProbs yield different qx" (2021): `lifeTable()` passes no `YOB`, so it silently uses the 1975 cohort, while `@deathProbs` is the base table. The answer on GitLab suggests documenting this in `lifeTable()`; that small documentation fix can be done before the API decision.

Defaults: `deathProbabilities` YOB 1975, `periodDeathProbabilities` Period 1975,
`transitionProbabilities` and `calculateImprovements` YOB 1982,
`periodTransitionProbabilities` Period 2017, `makeQxDataFrame` and
`makeMortalityTrendDataFrame` YOB 1972. Forgetting the argument silently gives a
plausible-looking result for an arbitrary year (this is the root cause of
[MT-002](#mt-002) and [MT-008](#mt-008)).

**Way forward:** Changing defaults breaks user code. Possible path: keep the defaults
for now but emit a one-time message when a projected table is queried without an
explicit year. Make them required in a next major version.

*Note (2026-12-11):* The documentation part of GitLab #14 is done for 2.0.6: the help of
`lifeTable()` explains that it uses the cohort probabilities, that the birth year
defaults to 1975, why this differs from `@deathProbs`, and how to get a period life
table (`getPeriodTable()`). The API decision (message or required argument) is planned
for 2.1. Answered on GitLab #14 on 2026-12-12 (with the `getPeriodTable()` example); the
GitLab issue stays open until the API decision.

<a id="mt-054"></a>
### MT-054 — Joint-life `ages()` / `getOmega()` describe only the first table [Deferred]

**Severity:** Medium · **Area:** Joint lives

Documented in the code (FIXME) and the vignette: the effective joint-life age range
depends on the age differences, which are only known at evaluation time. Plots and
`getCohortTable()` of joint-life tables therefore use the first table's range.

**Way forward:** Allow storing default age differences in the object, or
let `deathProbabilities()` return the age vector as names/attributes and make the
generic helpers use it. Revisit after [MT-005](#mt-005).

*Note (2026-12-10):* With [MT-005](#mt-005) fixed, joint-life results have exactly one value per age of the first table (the former FIXME comments were replaced by the help text of `deathProbabilitiesIndividual()`). Ages of the first life beyond its table remain unavailable; this issue stays deferred.

<a id="mt-055"></a>
### MT-055 — `pT.calculateTotalMortality` model scope (no pensioners, no reactivation, base year only) [Deferred]

**Severity:** Medium · **Area:** Pension tables

The total-mortality recursion uses only actives and disabled persons (`q`, `i`,
`qi`), ignores retirement and reactivation, and always uses the period table of
`object@baseYear`. The result is then stored as the base table of `qgx`, which may be
a trend table, so the recomputed overall mortality is projected again with `qgx`'s
own trend. `probs$qgALT` and the final `lg` are unused. The `...` argument is
documented as unused.

**Way forward:** Document the assumptions with a reference to the AVÖ 2018-P /
Heubeck derivation, or extend the recursion to the full state space. Decide whether
the result should replace a base table or create a new period table.

<a id="mt-056"></a>
### MT-056 — Hard-coded German plot labels and legend titles [Fixed]

**Severity:** Low · **Area:** Plotting

Default axis labels ("Alter", "Sterbewahrscheinlichkeit", "Sterblichkeitstrend",
"relativ zu") and the legend title ("Sterbetafel") are German, while the
documentation and the API are English. They can be overridden (after
[MT-030](#mt-030) is fixed for `xlab`).

**Way forward:** Translate the labels, the generated table names shown in plots, and
the messages with R's gettext mechanism (`po/` files). Messages follow R's message
language. Plots follow the option `MortalityTables.lang` if it is set, and otherwise
R's message language.
This changes the default plots in non-German sessions, so it needs a NEWS entry. A
full design is in [Translation.md](Translation.md).

**Resolution (2026-12-12, after 2.0.6):** Plot labels, generated table names
(", YOB …", ", Period …", " scaled", ", smoothed", parametric default names) and all
errors, warnings and validity messages are translatable through `po/R-de.po`
(compiled to `inst/po/de/`). The default labels are English, or German in a German
session; the option `MortalityTables.lang` (R ≥ 4.2.0) sets the language of plots
independently of the session. The stored `@name` stays English, and the plots show
the translated name built from `@data$nameParts` (`R/translation.R`). Regression tests
for both languages, the restored session language, and the English `@name`.

<a id="mt-057"></a>
### MT-057 — Dead code: commented-out `mortalityTable.joined`, `if (FALSE)` scratch blocks [Fixed]

**Severity:** Low · **Area:** Maintenance

`R/mortalityTable.joined.R` is entirely commented out but still in `Collate` and in
several `@include` lines; commented `ages`/`getOmega` methods for it remain.
`R/pensionTable.R:270-280` and `R/mortalityTable.jointLives.R:322-333` contain
`if (FALSE)` scratch blocks; the former references private packages and tables
(`MortalityTablesPrivate`, `AVOe2008P`, `EttlPagler`). Commented scratch code also
remains in `fillAges.R`, `commutationNumbers.R`, and the plot files.

**Way forward:** Either implement the joined class (the period-joining idea is useful
for observed + projected tables; see `Concepts/`) or remove the file and its
`@include` references. Move scratch code into tests or `Concepts/`.

**Resolution (2026-12-11):** The design of `mortalityTable.joined` moved to `Concepts/JoinedTables.md`, and a first version is implemented in `R/mortalityTable.joined.R`: a list of `tables` with `switchYears` (table `i + 1` applies from `switchYears[i]` on). Every probability (age `x`, year `t`) comes from the table that applies in `t`; period, cohort, explicit ages, loading and modification work like for the other classes, and the joined table is part of `tests/invariants.R` (plus explicit values in `tests/regressions.R`). Helper methods (`mT.cleanup`, `mT.fillAges`, ...), blending at the switch and joined pension tables are listed as next steps in the concept. The commented methods in `ages.R`/`getOmega.R` and the `if (FALSE)` and commented scratch blocks in `pensionTable.R`, `mortalityTable.jointLives.R`, `fillAges.R`, `commutationNumbers.R`, `plotMortalityTables.R` and `plotMortalityTrend.R` were removed (they remain in the git history); commented alternative plot settings inside functions were kept.

<a id="mt-058"></a>
### MT-058 — Two-trend `dampingFunction` documented as the weight of the wrong trend; vignette example inverted [Fixed]

**Severity:** Medium · **Area:** Documentation, Trend projection · *Reproduced*

**Location:** `R/mortalityTable.trendProjection.R:11-19` (class docs),
`vignettes/using-the-mortalityTables-package.Rmd:332-356`

With `trend2`, both `deathProbabilities()` and `periodDeathProbabilities()` use
`trend * (1 - w) + trend2 * w` with `w = dampingFunction(calendarYear)`, i.e. the
function returns the cumulative weight of **`trend2`**. The bundled AVÖ 1996-R tables
rely on this (`trend` = long-term, `trend2` = short-term, weight 1 until 2000).

The class documentation and the vignette say the opposite ("gives the weight of the
first trend"). The slot description also still describes only the one-trend case
(elapsed years). The vignette example "2% yearly, 1% long-term" therefore projects 1%
until 2021 and 2% afterwards, the reverse of its comment.

**Suggested fix:** Document both meanings of `dampingFunction` (one trend: elapsed
years → effective years; two trends: calendar year → cumulative weight of `trend2`).
Correct the vignette text and invert the example's weights
(`0` until 2021, `(year - 2021)(year - 2020)/20/(year - 2011)` until 2031, then
`1 - 14.5/(year - 2011)`). `Concepts/patches-1-8/04-dual-trend-calendar-years.patch`
contains exactly these documentation and vignette changes (code part already applied
with [MT-003](#mt-003)) plus a test; it applies to the current tree.

**Resolution (2026-12-10):** Decided by the maintainer the other way round: the code follows the documentation. `dampingFunction(year)` is the cumulative weight of the first trend `trend` (`trend2` gets `1 - w`), so in both the one- and two-trend case the value 1 means the full current trend. The bundled AVÖ 1996-R tables swap their trends (`trend` = short-term, `trend2` = long-term) and give identical probabilities (six tables, cohorts and periods compared). The vignette example is now correct as written. Class documentation describes both meanings with formulas. Patch 04 removed. Behaviour change for user-defined two-trend tables (NEWS). Regression test from the patch, with the new convention.

<a id="mt-059"></a>
### MT-059 — `deathProbabilitiesIndividual`: age differences from a `YOB` vector are relative to the previous life and have the wrong sign [Fixed]

**Severity:** High · **Area:** Joint lives · *Reproduced* · *Reported by the maintainer*

**Location:** `R/mortalityTable.jointLives.R:66-71`

`deathProbabilitiesIndividual()` derives the missing argument in two inconsistent ways:

- scalar `YOB` and `ageDifferences`: `YOB = c(YOB, YOB + ageDifferences)`, i.e. every
  difference is relative to the **first** life;
- `YOB` vector only: `ageDifferences = diff(YOB)`, i.e. relative to the **previous**
  life, and with the opposite sign (`YOB[i+1] - YOB[i]` is negative when the next life
  is older, while the shift code treats a positive difference as "older").

Example with `qx = (age + 1)/10` for ages 0–6 and three lives aged 0, 1 and 3:
`YOB = c(2000, 1999, 1997)` gives `ageDifferences = c(-1, -2)`, so the second and third
lives are evaluated as one year younger than their predecessor (their probabilities
start with 0, 0). `YOB = 2000, ageDifferences = c(1, 3)` gives the correct columns
(starting with 0.2 and 0.4).

The `deathProbabilities()` method of `mortalityTable.jointLives` is not affected: it
calls `normalizeJointAges()`, which derives `YOB[1] - YOB[-1]`, and passes both vectors,
so the `diff()` branch is never reached. Direct calls of the exported function are
affected.

**Suggested fix:** Use the convention of [MT-004](#mt-004) everywhere: differences are
relative to the first life, positive means older, `ageDifferences = YOB[1] - YOB[-1]`
and `YOB_i = YOB_1 - ageDifferences_i`. Document it in `@param ageDifferences` of both
`deathProbabilitiesIndividual` and `periodDeathProbabilitiesIndividual`. Add a test
that the `YOB`-vector form and the scalar-`YOB` form give the same matrix.
`Concepts/patches-1-8/06-joint-life-birth-years.patch` already contains this change
(together with MT-004).

**Resolution (2026-12-10):** `ageDifferences = YOB[1] - YOB[-1]` (from patch 06, together with [MT-004](#mt-004)); documented in `@param YOB` / `@param ageDifferences` with an example giving the lives by their birth years. Regression test: the `YOB`-vector and scalar-`YOB` forms give the same matrix for lives aged 0, 1 and 3.

<a id="mt-060"></a>
### MT-060 — Probabilities can exceed 1 after loading, scaling or backward trend projection [Fixed]

**Severity:** Medium · **Area:** Core classes · *Reproduced* · *Split off from [MT-028](#mt-028)*

Loadings, `mT.scaleProbs()`, backward trend projections and negative trends produce
death probabilities above 1 without a warning (`setLoading(…, 0.5)` on `q = 1` gives
1.5; a backward-projected trend gave 1.2). Downstream, joint-life products and
pension transition matrices then contain negative probabilities.

A range check cannot go into the class validity or into the shared probability
methods: pension `yx` tables are `mortalityTable.period` objects whose values are
age differences, and they are evaluated with the same `deathProbabilities()` /
`periodDeathProbabilities()` methods. Capping there would also cap the age
differences.

**Way forward (decision needed):**

1. Give `yx` tables their own class (e.g. a subclass of `mortalityTable.period`
   without the probability semantics) and then cap or warn in a common
   post-processing step of the probability methods; or
2. check only at the consumers that need probabilities (joint lives, pension
   transition matrices, commutation numbers) and warn there; or
3. provide an explicit `mT.cap()` helper and document that loadings and backward
   projections can exceed 1.

**Discussion (2026-12-10):** The maintainer prefers option 1, with a range check in
the class validity (and possibly in the probability methods) that can be turned off
for value tables such as `yx`. S4 always runs the validity functions of all
superclasses, so a subclass of `mortalityTable.period` cannot switch off a check in
the period validity by itself: the check has to ask the object (e.g. skip it for the
new class, or ask a small generic for the permitted range). Class name still to be
decided.

**Resolution (2026-12-10):** Option 1 with silent capping, as decided by the maintainer:

- New generic `valueRange()` (default `c(0, 1)`). `mortalityTable.period` has a new slot
  `range` (prototype `c(0, 1)`), because `validObject()` calls superclass validity
  functions with the object coerced to the superclass, so a method of a subclass
  cannot switch the check off. The new class `mortalityTable.ageValues` (subclass of
  `mortalityTable.period`, `range = c(-Inf, Inf)`) holds values that are not
  probabilities, e.g. `yx`.
- Validity: the base values of period-based tables and of observed tables must lie in
  the range (`NA` allowed).
- `deathProbabilities()` and `periodDeathProbabilities()` cap the result of every
  method to `valueRange(object)` in the generic (also for classes of extension
  packages), after loading and modification.
- Helpers that compute a new base table cap it (`mT.scaleProbs`, `mT.switchover`,
  `mT.extrapolateProbsExp`, `mT.fitExtrapolationLaw`, `whittaker`), so they return
  valid tables. `mT.translate` projects without the cap and warns if the new base
  table has to be capped (then it is not exact at these ages).
- The RP-2014 `yx` tables use `mortalityTable.ageValues`; `pensionTable@yx` and the
  vignette document it.

Checks: all 454 bundled tables are valid, and 2270 evaluations (cohorts 1950/2000,
periods 1990/2030/2100) are identical to before. Regression tests for the validity,
capping of loading, backward trend and modification, uncapped `ageValues`, joint
lives, pension `yx`, `mT.scaleProbs` and the `mT.translate` warning.
The external AVÖ 2018-P package stores `yx` (the survivor's age) in a
`mortalityTable.period` and needs `mortalityTable.ageValues` for it.

**Update (2026-12-11):** The AVÖ 2018-P package now builds `yx` with
`mortalityTable.ageValues` (range `[0, 120]`) and requires MortalityTables 2.0.6.
Its table script no longer uses `dplyr::recode()` and `%>%` without loading dplyr.
All 12 tables are valid, and their transition matrices have row sums 1.


<a id="mt-061"></a>
### MT-061 — Improvement factor matrix without age row names fails for cohorts [Fixed]

**Severity:** Low · **Area:** Improvement factors · *Reproduced* (found while writing the MT-050 docs)

**Location:** `R/mortalityTable.improvementFactors.R` (validity and `calculateImprovements`)

The validity check requires column names (calendar years) for an improvement matrix,
but not row names. The period path uses the rows by position, the cohort path looks
them up by name (`object@improvement[as.character(a), ...]`). A matrix without row
names (or with row names that are not the ages) is accepted and gives period
probabilities, but cohorts fail with "subscript out of bounds" (reproduced with a
3 × 2 matrix without row names) or, with wrong row names, are misaligned.

**Suggested fix:** Look the rows up by position in the cohort path as well
(`match(a, ages(object))`), and either require `rownames == ages` in the validity
check or ignore the row names consistently. The help now states that the row names
must be the ages.

**Resolution (2026-12-11):** The cohort path uses the rows by position (row `i` = `i`-th age), like the period path, so a matrix without row names works. The validity check rejects row names that are not the ages of the table (a sign of a misaligned matrix); row names stay optional. The bundled RP-2014 tables are unchanged. Regression test with a 3 × 2 matrix without row names.

<a id="mt-062"></a>
### MT-062 — Warnings of probability methods are attributed to `pmax()` [Fixed]

**Severity:** Low · **Area:** Core API · *Reproduced* (found by `tests/invariants.R`)

**Location:** `R/deathProbabilities.R:25`, `R/periodDeathProbabilities.R:26`

The generics cap the result with `capToRange(standardGeneric(...), valueRange(object))`.
Because of lazy evaluation, the method runs inside `pmax()`, so every warning of a
method is reported as `In pmax(values, range[1]) : ...`, e.g. the nearest-year
warning of observed tables. The message itself is correct, the call is misleading.

**Suggested fix:** Force the result first:
`values = standardGeneric("deathProbabilities"); capToRange(values, valueRange(object))`
(same for `periodDeathProbabilities`), and add a regression test that checks
`conditionCall()` of the observed-table warning.

**Resolution (2026-12-11):** Both generics evaluate the method into a variable before capping it, so warnings name the generic call (e.g. `periodDeathProbabilities(obs, Period = 2010)`). The assignment has to use `<-`: `setGeneric()` searches the body for `standardGeneric()` but does not look into `=` assignments, so with `=` it silently created a standard generic without the capping of [MT-060](#mt-060) (caught by its regression tests). Regression tests check `conditionCall()` of the observed-table warnings and that both generics stay nonstandard.

<a id="mt-063"></a>
### MT-063 — Select tables are not available on master [Deferred]

**Severity:** Medium · **Area:** Select tables · *From GitLab*

**GitLab:** [#10](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/10) — "Implement selection tables" (2020; examples DAV 2004-R, CMI series).

Select (and select-ultimate) tables, where the probability depends on the age at
entry and the duration since selection, cannot be represented. The DAV 2004-R script
reads the selection factors (`Germany_Annuities_DAV2004R_Select.csv` into
`DAV2004R.data.select`) and removes them again unused.

The unmerged branch `origin/Data` implements select tables (commits `2e5a935`,
`705192a`, `b8a228d`, `5423917`): new slots `selectionFactors`, `selectInitialAge` and
`tableBeforeSelection` on `mortalityTable.period`, and a generic `baseProbabilities()`
that the probability methods use instead of `@deathProbs`. The US basic select-ultimate
tables, VBT and CSO select tables on that branch use it. Per the GitLab comment,
retrieving the base table for a given selection start is done; the table before the
start of selection (e.g. the aggregate table before the annuity starts for DAV 2004-R
Selekt) is still open.

**Way forward:** Port the implementation from `origin/Data` onto the current master (it predates
the MT fixes, e.g. the age-shift rework of MT-037 and the value range of MT-060), add
invariant fixtures for select tables, and then wire up the DAV 2004-R selection
factors.

<a id="mt-064"></a>
### MT-064 — Select tables are not documented [Deferred]

**Severity:** Low · **Area:** Documentation · *From GitLab*

**GitLab:** [#11](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/11) — "Document select tables" (2020).

Depends on [MT-063](#mt-063): once select tables exist on master, the class help,
the vignette and the slot documentation need a section on selection factors, the
initial-age switch and the table before selection.

**Way forward:** Document together with the port of [MT-063](#mt-063), with a runnable example
(e.g. DAV 2004-R Selekt or a US select-ultimate table).

<a id="mt-065"></a>
### MT-065 — Plot functions cannot plot select tables for a given selection age [Deferred]

**Severity:** Low · **Area:** Plotting · *From GitLab*

**GitLab:** [#12](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/12) — "Use/allow selectionAge in plotMortalityTables & co." (2020).

`makeQxDataFrame()`, `makeMortalityTrendDataFrame()` and the plot functions only pass
`YOB`/`Period`. Once select tables exist ([MT-063](#mt-063)), a `selectionAge` (or
selection year) argument has to be passed through to the probability methods.

**Way forward:** Pass `...` (or an explicit `selectionAge`) from the plot functions to
`deathProbabilities()`/`periodDeathProbabilities()`.

<a id="mt-066"></a>
### MT-066 — plotMortalityTables: age range includes ages without values; axis ticks [Fixed]

**Severity:** Low · **Area:** Plotting · *From GitLab*

**GitLab:** [#8](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/8) — "plotMortalityTables: Better auto-detection of age range" (2018). Closed on 2026-12-12 with a comment on the fix.

The x range comes from all ages of all tables. With `log = TRUE` (default),
`subset(data, y > 0)` already drops `NA` values; with `log = FALSE` ages whose
probability is `NA` (e.g. joined or mixed tables with unequal age ranges) still widen
the axis. The GitLab issue also asks for ticks only at whole ages (ideally multiples
of 5); the current breaks are ggplot's defaults.

**Suggested fix:** Drop rows with `NA` values before plotting in all plot functions, and use
`breaks = function(limits) scales::breaks_width(5)(limits)` (or `pretty()` rounded to
integers) for the age axis.

**Resolution (2026-12-11):** All three plot functions drop rows without a value before plotting, so ages outside a table's range no longer widen the age axis (also with `log = FALSE`). The age axis uses ggplot2's default breaks restricted to whole ages (internal `ageBreaks()`); the trend plot's fixed 5-year breaks, which started at the (non-integer) axis limit, are replaced by the same breaks. Wide age ranges keep the default steps (0, 25, 50, …). Regression tests with a joined table that has `NA` ages.

<a id="mt-067"></a>
### MT-067 — Plot legends sort the tables by name instead of the given order [Fixed]

**Severity:** Low · **Area:** Plotting · *From GitLab*

**GitLab:** [#7](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/7) — "plotMortalityTables: Keep order of tables in the plot" (2018). Closed on 2026-12-12 with a comment on the fix.

`makeQxDataFrame()` and `makeMortalityTrendDataFrame()` store the table name as a
character column `group`, which ggplot sorts alphabetically in the legend.

**Suggested fix:** Make `group` a factor with `levels = unique(group)` (the order of the arguments)
at the end of both functions; the comparison plot needs the same.

**Resolution (2026-12-11):** `makeQxDataFrame()` and `makeMortalityTrendDataFrame()` return `group` as a factor with the tables in the given order, which ggplot uses for the legend (also in the comparison plot). Regression test.

<a id="mt-068"></a>
### MT-068 — German tables still missing [Deferred]

**Severity:** Low · **Area:** Data · *From GitLab*

**GitLab:** [#5](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/5) — "Deutsche Tafeln (Zensus, Renten, Ableben)" (2016–2020, checklist).

Master has the German census tables ADSt 1871/81 to 1986/88, DAV 1994-R, DAV 2004-R,
DAV 1994-T, DAV 2008-T and ADSt 1924/26 (endowments). Still open
from the GitLab checklist: Sterbetafel 1967 M/F, Sterbetafel der BRD 1981/83 M/F, the
select tables of the Gothaer and M I / W I (need [MT-063](#mt-063)). The branch
`origin/Data` additionally has German death risk tables, PKV tables (BaFin) and the MTPL
tables DAV 1997 HUR and DAV 2006 HUR (ticked on GitLab, but not on master) as datasets.

**Way forward:** Take the German additions from `origin/Data` when integrating it, then add the
remaining census tables.

<a id="mt-069"></a>
### MT-069 — US tables [Deferred]

**Severity:** Low · **Area:** Data · *From GitLab*

**GitLab:** [#4](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/4) — "Implement US tables" (2016, no description).

Master has the US annuity tables 1971 IAM, 1983a, 1994 GAR, 2012 IAM, Annuity 2000
and the RP-2014 pension tables. The branch `origin/Data` adds CSO 1941/1958/1980/2001/
2017 (with CET, preferred, smoker variants), VBT 2001/2008/2015, the basic
select-ultimate tables, older annuity tables (1937, a-1949, 1951 GAM, 1963, 1966, 1973,
1983 GAM, 1994 GAM, 1996 IAM, 2012 IAR, McClintock 1899, 1920), UP-1984, UP-94,
RP-2000 and Pub-2010.

**Way forward:** Port the US datasets from `origin/Data` (after [MT-063](#mt-063) for the select
tables), then close GitLab #4 or turn it into a checklist of what is still missing.

<a id="mt-070"></a>
### MT-070 — No interface to the Human Mortality Database [Deferred]

**Severity:** Low · **Area:** Data import · *From GitLab*

**GitLab:** [#3](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/3) — "Add interface to the HMD" (2016, no description).

There is no function to create tables from HMD data (or other national
statistics). `Concepts/StochasticMortalityModels.md` mentions HMD data
(HMDHFDplus, demography) as input for fitted models.

**Way forward:** An optional import function (e.g. `mT.fromHMD()`, package `HMDHFDplus` in Suggests)
that builds a `mortalityTable.observed` from HMD `qx` (or from `mx` with a stated
conversion), with the dimensional information (country, sex, years) filled in.
Credentials must be passed by the user, never stored.

<a id="mt-071"></a>
### MT-071 — Collection of international tables [Deferred]

**Severity:** Low · **Area:** Data · *From GitLab*

**GitLab:** [#2](https://gitlab.open-tools.net/R/r-mortality-tables/-/issues/2) — "Collect international life tables" (2016–2020, checklist of many countries and table types).

Umbrella issue listing tables that could be added (CMI series, Swiss ERM/F and EVK,
DAV 2005-G/2008-P, Heubeck, Canadian CPM/CIP, disability tables, ...). Some items are
done but not ticked (e.g. RP-2014, the US annuity tables, AVÖ 2018-P in its own
package). The internal overview `vignettes/International_Tables_List.Rmd` (untracked,
excluded from the build, see [MT-049](#mt-049)) is the newer inventory.

**Way forward:** Tick off what is done, keep the inventory in the internal overview, and either
close GitLab #2 in favour of it or split it into one issue per country.
