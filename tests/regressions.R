# Regression tests for fixed issues (see Concepts/ISSUES.md).
# Plain base R assertions, so that no testing framework is needed.
library(MortalityTables)

# Compare numeric values without names and with a small tolerance
expectEqual = function(actual, expected) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected))))
}
expectError = function(expr) {
    stopifnot(inherits(tryCatch(expr, error = function(e) e), "error"))
}

# Small fixtures with ages starting at 60 (not 0)
p60 = mortalityTable.period(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3), baseYear = 2020)
p0 = mortalityTable.period(ages = 0:120, deathProbs = rep(0.5, 121))


# MT-001, MT-011: RP2014 female tables use the female improvement scale and
# the blue-collar female disabled mortality
rp = new.env()
sys.source(system.file("extdata", "PensionTables_USA_PensionPlan_RP2014.R", package = "MortalityTables"),
           envir = rp)
stopifnot(!identical(rp$RP2014.female@qx@improvement, rp$RP2014.male@qx@improvement))
stopifnot(identical(rp$RP2014.female.bluecollar@qix@deathProbs, rp$RP2014.female@qix@deathProbs))

# MT-017: the observed Austrian population tables load without the tidyverse
obs = new.env()
sys.source(system.file("extdata", "MortalityTables_Austria_PopulationObserved.R", package = "MortalityTables"),
           envir = obs)
stopifnot(is(obs$mort.AT.observedGraduated[[1, 1]], "mortalityTable.period"))


# MT-002: joint-life cohort probabilities use the requested birth year
trended = mortalityTable.trendProjection(ages = 0:5, baseYear = 2000, deathProbs = rep(0.1, 6), trend = rep(0.01, 6))
jl = mortalityTable.jointLives(table = trended)
expectEqual(deathProbabilities(jl, YOB = 1990, ageDifferences = 0),
            1 - (1 - deathProbabilities(trended, YOB = 1990))^2)

# MT-004: all input forms use the same convention (differences relative to the
# first life, positive = older, YOB_i = YOB_1 - ageDifferences_i).
# At first-life age 1 in 2001, the other lives are aged 2 and 3 (born 1999, 1998).
trendedQ = mortalityTable.trendProjection(ages = 0:4, deathProbs = (1:5) / 10,
    trend = rep(0.01, 5), baseYear = 2000)
jlQ = mortalityTable.jointLives(table = trendedQ)
qOthers = (2:4) / 10 * exp(-0.01)
expectEqual(deathProbabilities(jlQ, ages = 1, YOB = c(2000, 1999, 1998)), 1 - prod(1 - qOthers))
expectEqual(deathProbabilities(jlQ, ages = 1, YOB = 2000, ageDifferences = 1:2), 1 - prod(1 - qOthers))
expectEqual(deathProbabilities(jlQ, ages = 1, YOB = 2000, agesJoint = 1:3), 1 - prod(1 - qOthers))
expectEqual(deathProbabilitiesIndividual(list(trendedQ), YOB = c(2000, 1999, 1998))[2, ], qOthers)

# MT-059: deathProbabilitiesIndividual with only a YOB vector derives the age
# differences relative to the first life (lives aged 0, 1 and 3: differences 1 and 3)
periodQ = mortalityTable.period(ages = 0:6, deathProbs = (1:7) / 10)
byYOB = deathProbabilitiesIndividual(list(periodQ), YOB = c(2000, 1999, 1997))
expectEqual(byYOB, deathProbabilitiesIndividual(list(periodQ), YOB = 2000, ageDifferences = c(1, 3)))
expectEqual(byYOB[1, ], c(0.1, 0.2, 0.4))

# MT-005: joint lives on a table starting at age 60, looked up by age. The second
# life is two years older: q at ages 62..65, then the last value of the table.
# Without YOB (not needed for a period table), all input forms agree.
t60 = mortalityTable.period(ages = 60:65, deathProbs = c(0.1, 0.2, 0.3, 0.4, 0.5, 1))
jl60 = mortalityTable.jointLives(table = t60)
expected60 = 1 - (1 - c(0.1, 0.2, 0.3, 0.4, 0.5, 1)) * (1 - c(0.3, 0.4, 0.5, 1, 1, 1))
expectEqual(deathProbabilities(jl60, ageDifferences = 2), expected60)
expectEqual(deathProbabilities(jl60, YOB = NULL, ageDifferences = 2), expected60)
expectEqual(deathProbabilities(jl60, YOB = NULL, agesJoint = c(60, 62)), expected60)
expectEqual(deathProbabilities(jl60, ageDifferences = 2, ages = c(62, 60, 70)), c(expected60[3], expected60[1], NA))
expectEqual(periodDeathProbabilities(jl60, Period = 2020, agesJoint = c(60, 62)), expected60)
expectEqual(periodDeathProbabilities(jl60, Period = 2020, ageDifferences = 2), expected60)
# A younger life outside the table (ages 58, 59) gives NA, a life not yet born q = 0
expectEqual(deathProbabilities(jl60, ageDifferences = -2)[1:3], c(NA, NA, expected60[1]))
expectEqual(deathProbabilitiesIndividual(list(mortalityTable.period(ages = 0:2, deathProbs = c(0.1, 0.2, 1))),
                                         ageDifferences = -1)[, 2], c(0, 0.1, 0.2))
# A single life gives the probabilities of its table
expectEqual(deathProbabilities(jl60, YOB = 1990), deathProbabilities(t60, YOB = 1990))
expectEqual(deathProbabilities(mortalityTable.jointLives(table = trendedQ), YOB = 1990, ages = 2),
            deathProbabilities(trendedQ, YOB = 1990, ages = 2))
# More tables than lives is an error
expectError(deathProbabilities(mortalityTable.jointLives(table = list(t60, t60)), YOB = 1990))

# MT-003: two-trend projection for a table starting at age 60; period and
# cohort probabilities agree on the diagonal (weight 1 = first trend only)
twoTrends = mortalityTable.trendProjection(
    ages = 60:62, baseYear = 2020, deathProbs = c(0.10, 0.12, 0.15),
    trend = rep(log(2), 3), trend2 = rep(0, 3), dampingFunction = function(year) 1)
expectEqual(deathProbabilities(twoTrends, YOB = 1960, ages = 61), 0.06)
expectEqual(deathProbabilities(twoTrends, YOB = 1960), c(0.10, 0.06, 0.0375))
expectEqual(periodDeathProbabilities(twoTrends, Period = 2021, ages = 61), 0.06)

# MT-058: with two trends, dampingFunction(year) is the cumulative weight of the
# first trend (1 = only trend, 0 = only trend2). Years 2021, 2023, 2026:
switchTrends = mortalityTable.trendProjection(
    ages = c(60, 62, 65), baseYear = 2020, deathProbs = rep(0.1, 3),
    trend = rep(0.01, 3), trend2 = rep(0.05, 3),
    dampingFunction = function(year) if (year <= 2022) 1 else 0.25)
expected = 0.1 * exp(-c(0.01, 0.04, 0.04) * c(1, 3, 6))
expectEqual(deathProbabilities(switchTrends, YOB = 1961), expected)
expectEqual(vapply(c(60, 62, 65), function(age)
                periodDeathProbabilities(switchTrends, Period = 1961 + age, ages = age), numeric(1)),
            expected)

# MT-006: mixed tables combine the components by age, not by position
mixed = mortalityTable.mixed(table1 = p60, table2 = p0)
expectEqual(deathProbabilities(mixed), c(0.3, 0.35, 0.4))
expectEqual(periodDeathProbabilities(mixed), c(0.3, 0.35, 0.4))

# MT-007: observed tables return the requested ages (in the requested order),
# and the modification function gets the full age vector
observedQ = mortalityTable.observed(ages = 0:3, years = 2000:2001,
    deathProbs = data.frame(`2000` = c(0.1, 0.2, 0.3, 0.4), `2001` = c(0.11, 0.21, 0.31, 0.41), check.names = FALSE))
expectEqual(deathProbabilities(observedQ, YOB = 1998, ages = c(3, 2, 9)), c(0.41, 0.3, NA))
expectEqual(deathProbabilities(observedQ, YOB = 1998, ages = 2), periodDeathProbabilities(observedQ, Period = 2000, ages = 2))
byPosition = setModification(observedQ, modification = function(qx) qx * seq_along(qx) / 10)
expectEqual(deathProbabilities(byPosition, YOB = 1998, ages = 3), 0.41 * 4 / 10)
# fillAges looks up each requested age, so duplicated ages are returned repeatedly
expectEqual(suppressWarnings(deathProbabilities(observedQ, YOB = 1998, ages = c(2, 1, 2, 5))), c(0.3, 0.2, 0.3, NA))
expectEqual(fillAges(c(0.1, 0.2), givenAges = 60:61, neededAges = c(61, 59, 61), fill = 0), c(0.2, 0, 0.2))

# MT-009: pT.recalculateTotalMortality works and stores the total mortality
zeroes = mortalityTable.zeroes(ages = 60:62)
pt = pensionTable(qx = p60, ix = zeroes, qix = p60, rx = zeroes, apx = zeroes, qpx = p60,
                  hx = zeroes, qwy = p60, yx = zeroes, qgx = zeroes, baseYear = 2020)
expectEqual(pT.recalculateTotalMortality(pt)@qgx@deathProbs, pT.calculateTotalMortality(pt))

# MT-008: period transition probabilities use period retirement probabilities
zero60 = mortalityTable.zeroes(ages = 60:62)
retire60 = mortalityTable.trendProjection(ages = 60:62, deathProbs = rep(0.2, 3),
    trend = rep(log(2), 3), baseYear = 2020)
pension60 = pensionTable(qx = zero60, ix = zero60, qix = zero60, rx = zero60, apx = retire60,
    qpx = zero60, hx = zero60, qwy = zero60, yx = zero60, qgx = zero60)
transitions = periodTransitionProbabilities(pension60, Period = 2021, invalids.retire = TRUE)
expectEqual(transitions$ap, rep(0.1, 3))
expectEqual(transitions$api, transitions$ap)
pension60@apx = zero60
transitions = transitionProbabilities(pension60, Period = 2021, retirement = retire60, ages = 61)
expectEqual(transitions$ap, 0.1)
expectEqual(transitions$api, 0)

# MT-013: period probabilities of age-shift tables use the shift of each age's
# birth year; they agree with the cohort probabilities on the diagonal.
# In 2020, ages 60..64 (born 1960..1956) use the base table at 58, 60, 62, 64, 66
# (outside the table: the first / last probability, see MT-037).
shifted = mortalityTable.ageShift(ages = 60:64, deathProbs = (1:5) / 10,
    ageShifts = data.frame(shifts = c(2, 1, 0, -1, -2), row.names = 1956:1960))
expectEqual(periodDeathProbabilities(shifted, Period = 2020), c(0.1, 0.1, 0.3, 0.5, 0.5))
expectEqual(sapply(60:64, function(x) deathProbabilities(shifted, YOB = 2020 - x, ages = x)),
            c(0.1, 0.1, 0.3, 0.5, 0.5))
expectEqual(periodDeathProbabilities(shifted, Period = 2020, ages = c(63, 65)), c(0.5, NA))

# MT-014: Makeham-Gompertz with c = 1 has the constant force of mortality A + B
mg = mortalityTable.MakehamGompertz(A = 0.001, B = 0.01, c = 1, omega = 10)
expectEqual(deathProbabilities(mg), rep(1 - exp(-0.011), 11))

# MT-020: generateAgeShift with equally spaced birth years
shifts = generateAgeShift(1, c(1950, 1960, 1970))
expectEqual(shifts[c("1950", "1959", "1960", "1969"), "shifts"], c(1, 1, 0, 0))

# MT-024: mT.extrapolateTrendExp takes an age (the deprecated idx is a vector position)
trend50 = mortalityTable.trendProjection(ages = 50:59, baseYear = 2020, deathProbs = rep(0.1, 10),
    trend = seq(0.03, 0.012, length.out = 10))
byAge = mT.extrapolateTrendExp(trend50, age = 55)
expectEqual(byAge@trend[1:6], trend50@trend[1:6])
stopifnot(all(byAge@trend[7:10] != trend50@trend[7:10]))
expectEqual(suppressWarnings(mT.extrapolateTrendExp(trend50, idx = 6))@trend, byAge@trend)
expectError(mT.extrapolateTrendExp(trend50, age = 70))

# MT-025: mT.setTrend needs a base year and uses trend 0 for uncovered ages
expectError(mT.setTrend(mortalityTable.period(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3)), trend = 0.01))
partialTrend = mT.setTrend(p60, trend = log(2), trendages = 60)
expectEqual(periodDeathProbabilities(partialTrend, Period = 2021), c(0.05, 0.2, 0.3))

# MT-010: mT.translate leaves period and cohort probabilities unchanged (with
# loading, modification, damping, two trends and improvement factors), in both
# directions. Other table classes are returned unchanged.
expectTranslated = function(tbl, newBase) {
    moved = mT.translate(tbl, newBase)
    stopifnot(moved@baseYear == newBase)
    for (p in c(1990, 2000, 2010, 2015, 2030, 2050)) {
        expectEqual(periodDeathProbabilities(moved, Period = p), periodDeathProbabilities(tbl, Period = p))
    }
    for (y in c(1930, 1955, 1980)) {
        expectEqual(deathProbabilities(moved, YOB = y), deathProbabilities(tbl, YOB = y))
    }
}
trendBase = list(ages = 60:62, baseYear = 2010, deathProbs = c(0.10, 0.12, 0.15),
                 loading = 0.1, modification = function(q) pmin(q * 1.05, 1))
damped = do.call(mortalityTable.trendProjection,
    c(trendBase, list(trend = c(0.02, 0.03, 0.01), dampingFunction = function(t) pmin(t, 5))))
dualTrend = do.call(mortalityTable.trendProjection,
    c(trendBase, list(trend = c(0.02, 0.03, 0.01), trend2 = c(0.01, 0.005, 0),
                      dampingFunction = function(year) if (year <= 2015) 1 else 5 / (year - 2010))))
improved = do.call(mortalityTable.improvementFactors, c(trendBase, list(improvement = c(0.02, 0.01, 0.015))))
improvedMatrix = do.call(mortalityTable.improvementFactors, c(trendBase, list(
    improvement = matrix(c(0.01, 0.02, 0.03), nrow = 3, ncol = 31, dimnames = list(60:62, 2000:2030)))))
for (tbl in list(damped, dualTrend, improved, improvedMatrix)) {
    expectTranslated(tbl, 2020)
    expectTranslated(tbl, 2004)
}
stopifnot(identical(mT.translate(p60, 2030)@baseYear, 2020))
mixedTbl = mortalityTable.mixed(table1 = p60, table2 = p60)
stopifnot(identical(mT.translate(mixedTbl, 2030), mixedTbl))

# MT-022: mT.switchover aligns the two tables by age and uses the probabilities
# of 'to' in the base year of the table
switched = mT.switchover(p60, to = mortalityTable.period(ages = 61:70, deathProbs = (61:70) / 100), at = 61)
expectEqual(switched@deathProbs, c(0.1, 0.61, 0.62))
toTrend = mortalityTable.trendProjection(ages = 55:65, baseYear = 2000, deathProbs = rep(0.2, 11),
                                         trend = rep(log(2) / 20, 11))
expectEqual(mT.switchover(p60, to = toTrend, weights = c(0, 0.5, 1))@deathProbs, c(0.1, 0.15, 0.1))
# 'to' must cover all ages with a non-zero weight
expectError(mT.switchover(p60, to = mortalityTable.period(ages = 50:61, deathProbs = rep(0.1, 12)), at = 61))
expectError(mT.switchover(p60, to = p0, weights = c(0, 1)))

# MT-027: getCohortTable / getPeriodTable with explicit ages build consistent tables
cohortTbl = getCohortTable(damped, YOB = 1955, ages = c(62, 60))
validObject(cohortTbl)
stopifnot(identical(ages(cohortTbl), c(62, 60)), grepl(", YOB 1955$", cohortTbl@name))
expectEqual(cohortTbl@deathProbs, deathProbabilities(damped, YOB = 1955, ages = c(62, 60)))
periodTbl = getPeriodTable(damped, Period = 2020, ages = 61:63)
expectEqual(periodTbl@deathProbs, c(periodDeathProbabilities(damped, Period = 2020, ages = 61:62), NA))
expectEqual(getPeriodTable(damped, Period = 2020)@deathProbs, periodDeathProbabilities(damped, Period = 2020))

# MT-026: mT.round works for observed tables
observed = mortalityTable.observed(ages = 0:1, years = 2000:2001,
    deathProbs = data.frame(`2000` = c(0.123, 0.456), `2001` = c(0.111, 0.222), check.names = FALSE))
expectEqual(mT.round(observed, 1)@deathProbs[[1]], c(0.1, 0.5))

# MT-029: lifeTable starts at age 0 and closes the table with a single age
if (requireNamespace("lifecontingencies", quietly = TRUE)) {
    lt = lifeTable(p60)
    stopifnot(min(lt@x) == 0)
    expectEqual(lifecontingencies::qxt(lt, 60, 1), 0.1)
    expectEqual(lifecontingencies::qxt(lt, 63, 1), 1)
}

# MT-032: commutation numbers with dx = lx * qx and default ages starting at 0
cn = commutationNumbers(c(0.1, 0.2, 0.3), i = 0)
expectEqual(cn$age, 0:2)
expectEqual(cn$dx, cn$lx * cn$qx)

# MT-033: mortalityImprovement for selected ages
fixture = mortalityTable.trendProjection(ages = 60:62, baseYear = 2020,
    deathProbs = c(0.10, 0.12, 0.15), trend = rep(log(2), 3))
expectEqual(mortalityImprovement(fixture, Period = 2021, ages = 61), log(2))

# MT-035: setModification without a function removes the modification
modified = setModification(p60, modification = function(qx) pmax(qx, 0.25))
expectEqual(deathProbabilities(setModification(modified)), c(0.1, 0.2, 0.3))

# MT-043: whittaker smoothing interpolates missing values; unsupported classes give a clear error
withNA = mortalityTable.period(ages = 0:5, deathProbs = c(0.01, 0.02, NA, 0.04, 0.05, 0.06))
stopifnot(!anyNA(deathProbabilities(whittaker.mortalityTable(withNA, lambda = 1))))
expectError(whittaker.mortalityTable(mixed))

# MT-052: mortalityComparisonTable gives NA for ages outside a table
cmp = mortalityComparisonTable(p60, p0, years = 1960, ages = 59:62, binsize = 2)
# bands 58-59 (age 59 missing in p60), 60-61 and 62-63
expectEqual(cmp[["1960"]], c(NA, 0.3, 0.6))

# MT-015, MT-018, MT-012, MT-016: the loader uses only the first copy of a
# package in .libPaths() and ignores directories that are not packages; a
# dataset that fails to load is skipped with a warning while the other
# datasets are still loaded. Each script runs in its own environment: only its
# tables are kept, in the search-path entry "MortalityTables:tables", with their
# source recorded; the global environment is not changed.
# Fake extension packages in temporary libraries (the first library sorts last
# alphabetically, so the order of .libPaths() matters):
fakeLibs = file.path(tempdir(), c("fakeLibB", "fakeLibA"))
writeFakePackage = function(lib, pkg, version) {
    dir.create(file.path(lib, pkg, "extdata"), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version)),
               file.path(lib, pkg, "DESCRIPTION"))
    file.path(lib, pkg, "extdata")
}
for (i in 1:2) {
    extdata = writeFakePackage(fakeLibs[i], "MortalityTablesFakeExt", paste0("1.0.", i))
    writeLines(c('name = "helper of the script"',
                 sprintf('fakeTableCopy = mortalityTable.period(name = "copy %d", ages = 0:1, deathProbs = c(0.1, 0.2))', i)),
               file.path(extdata, "MortalityTables_FakeCopy.R"))
}
fakeExtdata = file.path(fakeLibs[1], "MortalityTablesFakeExt", "extdata")
writeLines('stop("This dataset needs the package(s) notInstalled, which are not installed.")',
           file.path(fakeExtdata, "MortalityTables_FakeBroken.R"))
writeLines(c("fakeHelper = data.frame(age = 0:1, q = c(0.3, 0.4))",
             "fakeTableOK = mortalityTable.period(name = 'OK', ages = fakeHelper$age, deathProbs = fakeHelper$q)",
             "fakeTableList = list(a = fakeTableOK, b = mortalityTable.NA)",
             "fakeTableMatrix = array(c(mortalityTable.NA), dim = c(2, 2), dimnames = list(sex = c('m', 'w'), year = 1:2))",
             "fakeTableMatrix[['w', 2]] = fakeTableOK"),
           file.path(fakeExtdata, "MortalityTables_FakeOK.R"))
# A directory with a matching name that is not a package (no DESCRIPTION file)
dir.create(file.path(fakeLibs[1], "MortalityTablesFakeNoPackage", "extdata"), recursive = TRUE, showWarnings = FALSE)
writeLines("fakeTableIgnored = mortalityTable.period(ages = 0, deathProbs = 0.5)",
           file.path(fakeLibs[1], "MortalityTablesFakeNoPackage", "extdata", "MortalityTables_FakeIgnored.R"))
oldLibPaths = .libPaths()
.libPaths(c(fakeLibs, oldLibPaths))
stopifnot(identical(sort(mortalityTables.list("Fake*", package = "^MortalityTablesFake")),
                    c("FakeBroken", "FakeCopy", "FakeOK")))
name = "user value"
loaderWarnings = character()
loadedSets = NULL
globalsBefore = ls(globalenv())
loadedSets = withCallingHandlers(
    mortalityTables.load("Fake*", package = "^MortalityTablesFake"),
    warning = function(w) {
        loaderWarnings <<- c(loaderWarnings, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
.libPaths(oldLibPaths)
stopifnot(identical(sort(loadedSets), c("FakeCopy", "FakeOK")),
          length(loaderWarnings) == 1, grepl("notInstalled", loaderWarnings))
# Tables are visible by name, come from the first library, and know their source
stopifnot(identical(fakeTableCopy@name, "copy 1"),
          identical(fakeTableCopy@data$source,
                    c(package = "MortalityTablesFakeExt", version = "1.0.1", dataset = "FakeCopy")),
          is(fakeTableList$a, "mortalityTable"),
          identical(fakeTableList$a@data$source[["dataset"]], "FakeOK"),
          identical(dimnames(fakeTableMatrix), list(sex = c("m", "w"), year = c("1", "2"))),
          identical(fakeTableMatrix[["w", 2]]@data$source[["dataset"]], "FakeOK"),
          !exists("fakeTableIgnored"))
# ... but they live in their own search-path entry, not in the workspace;
# helper objects are not kept and user objects are not overwritten
fakeTablesEnv = as.environment("MortalityTables:tables")
stopifnot(all(c("fakeTableCopy", "fakeTableOK", "fakeTableList", "fakeTableMatrix") %in% ls(fakeTablesEnv)),
          !any(c("fakeHelper", "name") %in% ls(fakeTablesEnv)),
          # (only the test's own variables are new)
          length(setdiff(ls(globalenv()), c(globalsBefore, "globalsBefore", "fakeTablesEnv"))) == 0,
          identical(name, "user value"), !exists("fakeHelper"))
# A user object masks a loaded table of the same name without replacing it
fakeTableOK = "user object"
stopifnot(identical(fakeTableOK, "user object"), is(get("fakeTableOK", envir = fakeTablesEnv), "mortalityTable"))
rm(fakeTableOK, name, globalsBefore, loadedSets)
stopifnot(is(fakeTableOK, "mortalityTable"))
rm(list = c("fakeTableCopy", "fakeTableOK", "fakeTableList", "fakeTableMatrix"), envir = fakeTablesEnv)
unlink(fakeLibs, recursive = TRUE)

# MT-028: structural validity checks; the class prototypes are consistent
expectError(mortalityTable.period(ages = 0:5, deathProbs = c(0.1, 0.2)))
expectError(mortalityTable.period(ages = c(0, 0), deathProbs = c(0.1, 0.2)))
expectError(mortalityTable.trendProjection(ages = 0:2, deathProbs = rep(0.1, 3), trend = c(0.01, 0.02)))
expectError(mortalityTable.improvementFactors(ages = 0:1, deathProbs = c(0.1, 0.2), improvement = matrix(0, 2, 2)))
expectError(mortalityTable.observed(ages = 0:2, years = 2000, deathProbs = data.frame(`2000` = c(0.1, 0.2))))
expectError(mortalityTable.mixed(table1 = p60, table2 = p60, weight1 = 1, weight2 = -1))
for (prototype in list(mortalityTable.period(), mortalityTable.trendProjection(),
                       mortalityTable.improvementFactors(), mortalityTable.ageValues(),
                       mortalityTable.NA)) {
    validObject(prototype)
}

# MT-060: death probabilities must lie in [0, 1] (NA allowed); tables of other
# values (e.g. the age of the widow(er) in a pension table) use mortalityTable.ageValues
expectError(mortalityTable.period(ages = 60:61, deathProbs = c(0.1, 1.2)))
expectError(mortalityTable.trendProjection(ages = 60:61, deathProbs = c(-0.1, 0.2), trend = 0))
expectError(mortalityTable.observed(ages = 0:1, years = 2000, deathProbs = data.frame(`2000` = c(0.1, 1.5))))
validObject(mortalityTable.period(ages = 60:62, deathProbs = c(0.1, NA, 1)))
ageDifferences = mortalityTable.ageValues(ages = 60:61, deathProbs = c(-3, 2))
stopifnot(identical(valueRange(ageDifferences), c(-Inf, Inf)), identical(valueRange(p60), c(0, 1)))
expectError(mortalityTable.ageValues(ages = 60:61, deathProbs = c(57, 130), range = c(0, 120)))
expectError(mortalityTable.ageValues(ages = 60, deathProbs = 57, range = 1))
# Evaluation caps to [0, 1]: a loading on q = 1, a backward trend projection, a modification
q1 = mortalityTable.period(ages = 60:61, deathProbs = c(0.5, 1), baseYear = 2020)
expectEqual(deathProbabilities(setLoading(q1, 0.1)), c(0.55, 1))
expectEqual(periodDeathProbabilities(setLoading(q1, 0.1), Period = 2020), c(0.55, 1))
backwards = mortalityTable.trendProjection(ages = 60:61, deathProbs = c(0.5, 0.95), trend = rep(0.05, 2), baseYear = 2020)
expectEqual(periodDeathProbabilities(backwards, Period = 2010), c(0.5 * exp(0.5), 1))
expectEqual(deathProbabilities(backwards, YOB = 1950), c(0.5 * exp(0.5), 1))
expectEqual(deathProbabilities(setModification(q1, function(q) q - 0.6)), c(0, 0.4))
# ... but values of a mortalityTable.ageValues are not capped
expectEqual(deathProbabilities(setLoading(ageDifferences, 1)), c(-6, 4))
# Joint lives get capped component probabilities, so the joint probability stays in [0, 1]
expectEqual(deathProbabilities(mortalityTable.jointLives(table = setLoading(q1, 0.1)), YOB = 1960, ageDifferences = 0),
            c(1 - 0.45^2, 1))
# Pension tables keep the widow(er)'s age in yx
widowAge = mortalityTable.ageValues(ages = 60:62, deathProbs = c(57, 58, 59))
pensionYx = pensionTable(qx = zero60, ix = zero60, qix = zero60, rx = zero60, apx = zero60,
    qpx = zero60, hx = zero60, qwy = zero60, yx = widowAge, qgx = zero60)
expectEqual(transitionProbabilities(pensionYx, YOB = 1960)$yx, c(57, 58, 59))
expectEqual(periodTransitionProbabilities(pensionYx, Period = 2020)$yx, c(57, 58, 59))
# Helpers that change the base table keep it valid
expectEqual(mT.scaleProbs(q1, 1.5)@deathProbs, c(0.75, 1))
expectEqual(mT.scaleProbs(ageDifferences, 2)@deathProbs, c(-6, 4))
# mT.translate warns if the projected base table leaves [0, 1] (here: backwards)
translateWarning = tryCatch(mT.translate(backwards, 2010), warning = function(w) w)
stopifnot(inherits(translateWarning, "warning"), grepl("61", conditionMessage(translateWarning)))
validObject(suppressWarnings(mT.translate(backwards, 2010)))

# MT-021: pT.setDimInfo stores the dimensions in data$dim (other data is kept),
# and the pension helpers include the yx sub-table
pensionDim = pensionYx
pensionDim@data = list(source = "test")
pensionDim = pT.setDimInfo(pensionDim, sex = "m")
stopifnot(identical(pensionDim@data$dim$sex, "m"), identical(pensionDim@data$source, "test"),
          identical(pensionDim@yx@data$dim$sex, "m"))
pensionDim = pT.setDimInfo(pensionDim, collar = "all", append = FALSE)
stopifnot(identical(pensionDim@data$dim, list(collar = "all")), identical(pensionDim@data$source, "test"),
          identical(pensionDim@yx@data$dim, list(collar = "all")))
pensionRound = pensionYx
pensionRound@yx@deathProbs = c(57.123, 58.456, 59.789)
pensionRound@yx@data$raw = 1
expectEqual(mT.round(pensionRound, 1)@yx@deathProbs, c(57.1, 58.5, 59.8))
stopifnot(is.null(mT.cleanup(pensionRound)@yx@data$raw))

# MT-036: an invalid retirement argument gives a single warning; a retirement
# age r means a transition at age r - 1 (retired from the start of age r on)
nWarnings = 0
withCallingHandlers(transitionProbabilities(pension60, YOB = 1960, retirement = "x"),
                    warning = function(w) { nWarnings <<- nWarnings + 1; invokeRestart("muffleWarning") })
stopifnot(nWarnings == 1)
expectEqual(transitionProbabilities(pension60, YOB = 1960, retirement = 62)$ap, c(0, 1, 0))
expectEqual(periodTransitionProbabilities(pension60, Period = 2020, retirement = 62)$ap, c(0, 1, 0))

# MT-023: mT.fillAges aligns all age-dependent parts by age, so the
# probabilities at the original ages are unchanged
newAges = 58:64
expectFilled = function(tbl, filled) {
    stopifnot(identical(ages(filled), newAges))
    for (y in c(1950, 1965)) {
        expectEqual(deathProbabilities(filled, YOB = y, ages = 60:62), deathProbabilities(tbl, YOB = y, ages = 60:62))
    }
    for (p in c(2005, 2015, 2030)) {
        expectEqual(periodDeathProbabilities(filled, Period = p, ages = 60:62), periodDeathProbabilities(tbl, Period = p, ages = 60:62))
    }
}
for (tbl in list(damped, dualTrend, improved, improvedMatrix)) {
    expectFilled(tbl, mT.fillAges(tbl, newAges, fill = 0.5))
}
filledMatrix = mT.fillAges(improvedMatrix, newAges)
stopifnot(identical(rownames(filledMatrix@improvement), as.character(newAges)),
          all(filledMatrix@improvement[c("58", "63"), ] == 0))
expectEqual(mT.fillAges(improved, newAges)@improvement, c(0, 0, 0.02, 0.01, 0.015, 0, 0))
expectEqual(deathProbabilities(mT.fillAges(p60, newAges, fill = 0.5)), c(0.5, 0.5, 0.1, 0.2, 0.3, 0.5, 0.5))
# Observed tables: rows by age, the years (column names) are kept
filledObserved = mT.fillAges(observedQ, c(3, 1, 5), fill = 1)
stopifnot(identical(colnames(filledObserved@deathProbs), c("2000", "2001")))
expectEqual(periodDeathProbabilities(filledObserved, Period = 2001), c(0.41, 0.21, 1))
# Mixed, joint-life and pension tables fill their components
filledMixed = mT.fillAges(mortalityTable.mixed(table1 = p60, table2 = damped), newAges)
stopifnot(identical(ages(filledMixed@table1), newAges), identical(ages(filledMixed@table2), newAges))
stopifnot(identical(ages(mT.fillAges(mortalityTable.jointLives(table = p60), newAges)@table), newAges))
filledPension = mT.fillAges(pensionYx, newAges)
stopifnot(all(vapply(c("qx", "yx", "qgx"), function(s) identical(ages(slot(filledPension, s)), newAges), TRUE)))
# NA entries of arrays are kept; unsupported classes give an error
filledArray = mT.fillAges(array(list(p60, NA), dim = 2), newAges)
stopifnot(identical(ages(filledArray[[1]]), newAges), is.na(filledArray[[2]]))
setClass("unsupportedTable", contains = "mortalityTable")
expectError(mT.fillAges(new("unsupportedTable"), newAges))

# MT-037: age-shift tables without shifts use shift 0; shifts below the first
# age use the first probability; birth years as a column or as row names
noShifts = mortalityTable.ageShift(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3))
stopifnot(ageShift(noShifts, YOB = 1980) == 0, ageShift(mortalityTable.ageShift(), YOB = 1980) == 0)
expectEqual(deathProbabilities(noShifts, YOB = 1980), c(0.1, 0.2, 0.3))
byColumn = mortalityTable.ageShift(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
    ageShifts = data.frame(YOB = c(1960, 1950), shifts = c(-1, 1)))
expectEqual(vapply(c(1940, 1950, 1955, 1960, 1990), function(y) ageShift(byColumn, YOB = y), numeric(1)),
            c(1, 1, 1, -1, -1))
expectEqual(deathProbabilities(byColumn, YOB = 1960), c(0.1, 0.1, 0.2))
expectEqual(deathProbabilities(byColumn, YOB = 1950), c(0.2, 0.3, 0.3))
byRowNames = mortalityTable.ageShift(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
    ageShifts = generateAgeShift(initial = 1, YOBs = c(1950, 1960, 1970), step = -2))
expectEqual(deathProbabilities(byRowNames, YOB = 1965), deathProbabilities(byColumn, YOB = 1965))
# Shifts must be whole numbers (NA = no shift defined for that birth year)
expectError(mortalityTable.ageShift(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
    ageShifts = data.frame(YOB = 1960, shifts = 0.5)))
undefinedCohort = mortalityTable.ageShift(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
    ageShifts = data.frame(YOB = c(1950, 1960), shifts = c(NA, 0)))
stopifnot(all(is.na(deathProbabilities(undefinedCohort, YOB = 1950))))

# MT-038: fitExpExtrapolation handles both directions, negative and constant
# values, and nothing to extrapolate; invalid fits give clear errors.
# The fit matches value and slope at idx: f(x) = f0 * exp(-A (x - idx)), A = -slope / f0
expectEqual(fitExpExtrapolation(c(0.4, 0.2, 0, 0), idx = 2), c(0.4, 0.2, 0.2 * exp(-1), 0.2 * exp(-2)))
expectEqual(fitExpExtrapolation(c(0, 0, 0.1, 0.2), idx = 3, up = FALSE), c(0.1 * exp(-2), 0.1 * exp(-1), 0.1, 0.2))
expectEqual(fitExpExtrapolation(c(-0.4, -0.2, 0), idx = 2), c(-0.4, -0.2, -0.2 * exp(-1)))
expectEqual(fitExpExtrapolation(c(0.3, 0.3, 1), idx = 2), c(0.3, 0.3, 0.3))
expectEqual(fitExpExtrapolation(c(0, 0, 1), idx = 2), c(0, 0, 0))
expectEqual(fitExpExtrapolation(c(0.1, 0.2), idx = 2), c(0.1, 0.2))
expectEqual(fitExpExtrapolation(c(0.1, 0.2), idx = 1, up = FALSE), c(0.1, 0.2))
fit = fitExpExtrapolation(c(0.4, 0.2, 0), idx = 2, verbose = TRUE)
expectEqual(c(fit$A, fit$x0), c(1, 2 + log(0.2)))
expectError(fitExpExtrapolation(c(0.1, 0.2, 0.3), idx = 1))
expectError(fitExpExtrapolation(c(0.1, 0.2, 0.3), idx = 4))
expectError(fitExpExtrapolation(c(0.1, 0, 0.3), idx = 2))
expectError(mT.extrapolateProbsExp(p60, age = 20))

# MT-040: mT.cleanup keeps the observation years of observed tables and also
# cleans the components of mixed and joint-life tables
observedNamed = mortalityTable.observed(ages = 60:61, years = 2000:2001,
    deathProbs = data.frame(`2000` = c(0.1, 0.2), `2001` = c(0.15, 0.25), row.names = c("60", "61"), check.names = FALSE),
    data = list(source = "test"))
cleanObserved = mT.cleanup(observedNamed)
stopifnot(identical(rownames(cleanObserved@deathProbs), c("1", "2")),
          identical(colnames(cleanObserved@deathProbs), c("2000", "2001")),
          is.null(cleanObserved@data$source))
withData = mortalityTable.period(ages = 60:61, deathProbs = c(a = 0.1, b = 0.2), data = list(source = "test"))
cleanMixed = mT.cleanup(mortalityTable.mixed(table1 = withData, table2 = withData))
stopifnot(is.null(cleanMixed@table1@data$source), is.null(names(cleanMixed@table2@deathProbs)))
cleanJoint = mT.cleanup(mortalityTable.jointLives(table = list(withData, withData)))
stopifnot(is.null(cleanJoint@table[[1]]@data$source), is.null(cleanJoint@table[[2]]@data$source))

# MT-041: the parameters of the parametric tables define the force of
# mortality; q_x = 1 - exp(-integral of mu over the year of age)
qFromMu = function(mu, x) 1 - exp(-integrate(mu, x, x + 1)$value)
mg = mortalityTable.MakehamGompertz(A = 0.0002, B = 0.00001, c = 1.11)
expectEqual(periodDeathProbabilities(mg, Period = 2020, ages = c(40, 80)),
            sapply(c(40, 80), function(x) qFromMu(function(t) 0.0002 + 0.00001 * 1.11^t, x)))
wbl = mortalityTable.Weibull(k = 1e-10, n = 4.8)
expectEqual(periodDeathProbabilities(wbl, Period = 2020, ages = c(40, 80)),
            sapply(c(40, 80), function(x) qFromMu(function(t) 1e-10 * t^4.8, x)))
stopifnot(new("mortalityTable.Weibull")@k == 1, new("mortalityTable.Weibull")@n == 1,
          getOmega(wbl) == 120, getOmega(mg) == 120)

# MT-039: the loader stops without a dataset, warns once per missing dataset
# (naming only that dataset) and returns the loaded datasets invisibly
expectError(mortalityTables.load())
loaderWarnings = character()
loadedSets = withCallingHandlers(
    mortalityTables.load(c("NoSuchDatasetA", "USA_Annuities_1971IAM", "NoSuchDatasetB")),
    warning = function(w) {
        loaderWarnings <<- c(loaderWarnings, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
stopifnot(length(loaderWarnings) == 2,
          grepl("NoSuchDatasetA", loaderWarnings[1]), !grepl("NoSuchDatasetB", loaderWarnings[1]),
          grepl("NoSuchDatasetB", loaderWarnings[2]),
          identical(loadedSets, "USA_Annuities_1971IAM"))
stopifnot(identical(pensionTables.load("USA_PensionPlan_RP2014"), "USA_PensionPlan_RP2014"))

# MT-057: joined tables take each probability (age x, year t) from the table
# that applies in year t
early = mortalityTable.period(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3))
late = mortalityTable.period(ages = 61:63, deathProbs = c(0.02, 0.03, 0.04))
joinedTable = mortalityTable.joined(tables = list(early, late), switchYears = 2021)
stopifnot(identical(ages(joinedTable), 60:63), getOmega(joinedTable) == 63)
expectEqual(periodDeathProbabilities(joinedTable, Period = 2020), c(0.1, 0.2, 0.3, NA))
expectEqual(periodDeathProbabilities(joinedTable, Period = 2021, ages = c(63, 60)), c(0.04, NA))
# Born 1960: ages 60 (2020) from the early table, ages 61-63 (2021-2023) from the late one
expectEqual(deathProbabilities(joinedTable, YOB = 1960), c(0.1, 0.02, 0.03, 0.04))
expectEqual(deathProbabilities(mT.setName(joinedTable, "x"), YOB = 1959, ages = 61:62), c(0.2, 0.03))
expectError(mortalityTable.joined(tables = list(early, late), switchYears = c(2021, 2030)))
expectError(mortalityTable.joined(tables = list(early, late, late), switchYears = c(2030, 2021)))

# MT-061: improvement matrices are used by position for cohorts as well (no row
# names needed); row names that are not the ages are rejected
impMatrix = matrix(c(0.1, 0.2, 0.3, 0.1, 0.2, 0.3), nrow = 3, dimnames = list(NULL, c("2020", "2021")))
impTable = mortalityTable.improvementFactors(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
                                             baseYear = 2020, improvement = impMatrix)
# Born 1960: age 60 in 2020 (base), 61 in 2021 (0.2 * 0.8), 62 in 2022 (0.3 * 0.7 * 0.7)
expectEqual(deathProbabilities(impTable, YOB = 1960), c(0.1, 0.16, 0.147))
expectEqual(periodDeathProbabilities(impTable, Period = 2021, ages = 61), 0.16)
rownames(impMatrix) = c("0", "1", "2")
expectError(mortalityTable.improvementFactors(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3),
                                              baseYear = 2020, improvement = impMatrix))

# MT-062: warnings of a method name the generic call, not pmax()
obsTable = mortalityTable.observed(
    ages = 60:61, years = 2000:2001,
    deathProbs = as.data.frame(matrix(c(0.1, 0.2, 0.11, 0.21), 2, dimnames = list(60:61, 2000:2001))))
periodWarning = tryCatch(periodDeathProbabilities(obsTable, Period = 2010), warning = function(w) w)
cohortWarning = tryCatch(deathProbabilities(obsTable, YOB = 1960), warning = function(w) w)
stopifnot(inherits(periodWarning, "warning"), inherits(cohortWarning, "warning"),
          identical(conditionCall(periodWarning)[[1]], as.name("periodDeathProbabilities")),
          identical(conditionCall(cohortWarning)[[1]], as.name("deathProbabilities")))
# ... and the generics still cap their results (a "=" assignment of
# standardGeneric() would turn them into standard generics without capping)
stopifnot(is(getGeneric("deathProbabilities"), "nonstandardGenericFunction"),
          is(getGeneric("periodDeathProbabilities"), "nonstandardGenericFunction"))

# Name of an axis of a ggplot as it is drawn (after all scales and labels)
axisName = function(plot, axis = "x") {
    ggplot2::ggplot_build(plot)$layout$panel_params[[1]][[axis]]$name
}
plotZeta = mortalityTable.period(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3), name = "Zeta")
plotAlpha = mortalityTable.period(ages = 60:64, deathProbs = (1:5) / 20, name = "Alpha")

# MT-030: a user xlab is kept; the comparison plot works for a data frame and
# for a list of tables; the normalization warning lists the ages readably
stopifnot(identical(axisName(plotMortalityTableComparisons(plotAlpha, plotZeta, xlab = "Custom")), "Custom"),
          identical(axisName(plotMortalityTrend(plotZeta, xlab = "Custom")), "Custom"),
          identical(plotMortalityTables(plotZeta, xlab = "Custom")$labels$x, "Custom"))
relativeData = makeQxDataFrame(plotAlpha, plotZeta, reference = plotAlpha)
invisible(ggplot2::ggplot_build(plotMortalityTableComparisons(relativeData)))
stopifnot(grepl("Alpha", paste(deparse(axisName(plotMortalityTableComparisons(list(plotAlpha, plotZeta)), "y")), collapse = "")))
# The message is translated: check only the values
normalizeWarning = tryCatch(makeQxDataFrame(plotAlpha, reference = plotZeta), warning = conditionMessage)
stopifnot(grepl("63,64", normalizeWarning))

# MT-066: ages without values do not widen the age axis; age breaks are whole ages
joinedPlot = mortalityTable.joined(tables = list(plotZeta, plotAlpha), switchYears = 2021)
joinedRange = ggplot2::ggplot_build(plotMortalityTables(joinedPlot, Period = 2020, log = FALSE))$layout$panel_params[[1]]$x.range
stopifnot(max(joinedRange) < 63)
stopifnot(identical(MortalityTables:::ageBreaks(c(59.9, 62.1)), c(60, 61, 62)))

# MT-067: the legend keeps the order of the tables as given
stopifnot(identical(levels(makeQxDataFrame(plotZeta, plotAlpha)$group), c("Zeta", "Alpha")),
          identical(levels(MortalityTables:::makeMortalityTrendDataFrame(plotZeta, plotAlpha)$group), c("Zeta", "Alpha")))

# MT-042: the RP2014 collar tables have their own names; Austrian observed
# females use the sex code "w" like all other tables
rpNames = c(rp$RP2014.male@name, rp$RP2014.male.whitecollar@name, rp$RP2014.male.bluecollar@name)
stopifnot(!anyDuplicated(rpNames), identical(rp$RP2014.male.whitecollar@name, "RP2014 White Collar, male"))
stopifnot(identical(obs$mort.AT.observed.female@data$dim$sex, "w"),
          identical(obs$mort.AT.observedGraduated[["F", 1]]@data$dim$sex, "w"))


# MT-056: plot labels and generated table names in the output language
# (option MortalityTables.lang), messages in the session language.
# The stored name stays English in every language.
scaledCohort = getCohortTable(mT.scaleProbs(plotZeta, 1.1), YOB = 1960)
stopifnot(identical(scaledCohort@name, "Zeta scaled, YOB 1960"),
          identical(getPeriodTable(plotZeta, Period = 2020)@name, "Zeta, Period 2020"),
          identical(mT.scaleProbs(plotZeta, 2, name.postfix = "doubled")@name, "Zeta doubled"))
# Switching the language within a session needs R >= 4.2.0, and no
# translation is possible in a C locale
if (getRversion() >= "4.2.0" && !(Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX"))) {
    languageBefore = Sys.getenv("LANGUAGE", unset = NA)
    old = options(MortalityTables.lang = "en")
    stopifnot(identical(plotMortalityTables(plotZeta)$labels$x, "Age"),
              identical(plotMortalityTables(plotZeta)$labels$colour, "Mortality table"),
              identical(levels(makeQxDataFrame(scaledCohort)$group), "Zeta scaled, YOB 1960"))
    options(MortalityTables.lang = "de")
    # Created in German, the plot stays German when it is drawn in English
    germanPlot = plotMortalityTableComparisons(plotZeta, scaledCohort, reference = scaledCohort)
    options(MortalityTables.lang = "en")
    stopifnot(identical(axisName(germanPlot), "Alter"),
              identical(germanPlot$labels$colour, "Sterbetafel"),
              identical(levels(germanPlot$data$group), c("Zeta", "Zeta skaliert, Geburtsjahr 1960")),
              grepl("relativ zu Zeta skaliert, Geburtsjahr 1960",
                    paste(deparse(axisName(germanPlot, "y")), collapse = "")))
    options(MortalityTables.lang = "de")
    stopifnot(
        identical(axisName(plotMortalityTrend(plotZeta)), "Alter"),
        # Generated names of parametric tables and of whittaker.mortalityTable()
        identical(levels(makeQxDataFrame(mortalityTable.Weibull(k = 0.0001, n = 2))$group),
                  "Sterblichkeit nach Weibull, k=1e-04, n=2"),
        identical(levels(makeQxDataFrame(whittaker.mortalityTable(plotAlpha))$group), "Alpha, gegl\u00e4ttet"),
        # A user's custom postfix is not translated
        identical(levels(makeQxDataFrame(mT.scaleProbs(plotZeta, 2, name.postfix = "doubled"))$group),
                  "Zeta doubled"))
    # A name changed by the user: appended text is kept, a replaced name is used as is
    appended = scaledCohort
    appended@name = paste(appended@name, "(adjusted)")
    replaced = scaledCohort
    replaced@name = "Other"
    stopifnot(identical(levels(makeQxDataFrame(appended, replaced)$group),
                        c("Zeta skaliert, Geburtsjahr 1960 (adjusted)", "Other")))
    # mT.cleanup() keeps the parts of a generated name
    stopifnot(identical(levels(makeQxDataFrame(mT.cleanup(scaledCohort))$group),
                        "Zeta skaliert, Geburtsjahr 1960"))
    # Messages stay in the session language, not the output language
    options(MortalityTables.lang = NULL)
    sessionMessage = tryCatch(mT.extrapolateProbsExp(plotZeta, age = 99), error = conditionMessage)
    options(MortalityTables.lang = if (startsWith(sessionMessage, "Age")) "de" else "en")
    stopifnot(identical(tryCatch(mT.extrapolateProbsExp(plotZeta, age = 99), error = conditionMessage),
                        sessionMessage))
    options(old)
    # The session language is restored exactly (an unset LANGUAGE stays unset)
    stopifnot(identical(Sys.getenv("LANGUAGE", unset = NA), languageBefore))
}
