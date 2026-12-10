# Working on MortalityTables

MortalityTables is an R package for evaluating, comparing, and plotting actuarial tables. A user can ask the same question about a published annuity table, an observed population table, or a projected table through the same S4 generic. Preserve that interface when adding a representation or changing a calculation.

## Find the implementation

- Start with `R/mortalityTable.R` for the virtual base class and `R/mortalityTable.period.R` for a stored vector of annual death probabilities. For a model change, read both its class definition and its probability methods. The trend and improvement-factor methods live in `R/deathProbabilities.R` and `R/periodDeathProbabilities.R`. The observed and joint-life classes define their own methods alongside the class.
- Trace changes to probability methods through `getPeriodTable()`, `getCohortTable()`, and the affected downstream consumer. For pension calculations, follow the subtable through `R/pensionTable.R` into the returned transition probabilities. For plots, inspect the values prepared by `makeQxDataFrame()`.
- Preserve public S4 class names, slot meanings, generic signatures, and named arguments used by bundled and extension tables. Check `DESCRIPTION` for the supported R version and `Collate` order. When adding a class or method file, use the neighboring roxygen `@include` conventions so classes and generics load before their methods.

## Write code

- Follow the code style and the general approaches of the existing package code. Read the neighboring functions first and match them. For example, the package uses `=` for assignment, four-space indentation, roxygen2 comments for documentation, S4 generics with one method per table class, and `mT.`/`pT.` helpers that also accept a list or array of tables.
- Document all code well and keep it easy for a human to read. Add roxygen documentation with `@param` and a runnable `@examples` section for exported functions. Add short comments where the reason for a step is not obvious from the code.
- Do not add more abstraction than the task needs. Use the simplest, most straightforward approach that is still correct, and prefer a small change to an existing function over a new layer of helpers.

## Work with ages, years, and probabilities

- Use the attained age as a coordinate. At age 60 in calendar year 2020, the corresponding birth year is 1960. For a single-life table with identity modification, `periodDeathProbabilities(tbl, Period = 2020, ages = 60)` and `deathProbabilities(tbl, YOB = 1960, ages = 60)` should agree wherever the cell is defined. Pass `Period`, `YOB`, and `ages` by name because the generics place them after `...`.
- Align component values by their actual ages and matrix years. A three-element vector can represent ages 60–62. Indexing it as ages 0–2 or combining it positionally with a different age range can yield plausible but wrong results. For an explicit age request, preserve its order and return the documented `NA` for unsupported ages. Check the class-specific year rule separately. Observed tables, for example, warn and select the nearest available year.
- Keep annual death probabilities (`qx`), central death rates (`mx`), and improvement factors distinct. State the conversion assumption when bringing rates into a probability model. For changes to trend damping, check both branches against the table definition. The single-trend function receives elapsed years and the two-trend weighting function receives a calendar year.
- Respect the order of projection, loading, and user modification. Existing modification functions can depend on the full age vector. When materializing an already adjusted table, verify that querying it reproduces the source slice without applying an adjustment twice.
- Apply bounds to the quantity being modeled. A death probability lies in `[0, 1]`, while the pension `yx` component uses a table to carry a widow(er)'s age difference. Account for the `mortalityTable.NA` sentinel and intentional missing observations when designing validity checks.

## Data and documentation

- Look in `data-raw/` for source spreadsheets and preparation scripts, `data/` for packaged R datasets, and `inst/extdata/` for table definitions and their inputs. Follow an existing definition from the same table family for file naming, column interpretation, and `system.file()` lookup. For a numerical correction to a published table, identify the source edition, sex, age, year, and unit, then verify the affected cell after loading.
- The table loaders discover installed packages under `.libPaths()` and evaluate matching UTF-8 definition scripts in the global environment. Test loader or bundled-data changes with a fresh installation of the checkout in a clean R session. Exercise the public list and load functions and check an expected exported-to-session table name and value.
- Edit roxygen comments in `R/` for help or export changes and regenerate `man/` and `NAMESPACE` with `roxygen2::roxygenise()`. Review the generated diff. Edit `README.Rmd` for README examples and render `README.md`. The main usage guide is `vignettes/using-the-mortalityTables-package.Rmd`.
- Use `Concepts/` for proposals. Check source and namespace before referring to a proposed model, fitting backend, or helper as available.

## Verify the change

Start a clean R session at the repository root and use `devtools::load_all(".")` for focused checks. For numerical work, use a small fixture whose expected values can be calculated independently. For example, this check exercises both public paths on a single-trend table whose ages start at 60.

```r
tbl <- mortalityTable.trendProjection(
    ages = 60:62, baseYear = 2020,
    deathProbs = c(0.10, 0.12, 0.15), trend = rep(log(2), 3)
)
period <- periodDeathProbabilities(tbl, Period = 2021, ages = 61)
cohort <- deathProbabilities(tbl, YOB = 1960, ages = 61)
stopifnot(isTRUE(all.equal(as.numeric(period), 0.06)),
          isTRUE(all.equal(as.numeric(cohort), 0.06)))
```

For a regression, capture the failing case and the expected value. Base R assertions under `tests/` can run under `R CMD check` without adding a testing dependency. Choose additional cases that exercise the changed behavior, such as a reordered age request, unequal component domains, a year at a projection boundary, or a pension transition matrix with known row sums.

For a package-level check, run `R CMD build .` and then `R CMD check --no-manual` on the resulting source tarball. Review the examples and vignettes as well as installation. Report which checks ran, any numerical differences, and any stages skipped or blocked by optional dependencies or the local environment.
