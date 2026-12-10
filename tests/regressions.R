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
# cohort probabilities agree on the diagonal (weight 0 = first trend only)
twoTrends = mortalityTable.trendProjection(
    ages = 60:62, baseYear = 2020, deathProbs = c(0.10, 0.12, 0.15),
    trend = rep(log(2), 3), trend2 = rep(0, 3), dampingFunction = function(year) 0)
expectEqual(deathProbabilities(twoTrends, YOB = 1960, ages = 61), 0.06)
expectEqual(deathProbabilities(twoTrends, YOB = 1960), c(0.10, 0.06, 0.0375))
expectEqual(periodDeathProbabilities(twoTrends, Period = 2021, ages = 61), 0.06)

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
byPosition = setModification(observedQ, modification = function(qx) qx * seq_along(qx))
expectEqual(deathProbabilities(byPosition, YOB = 1998, ages = 3), 0.41 * 4)
# fillAges looks up each requested age, so duplicated ages are returned repeatedly
expectEqual(suppressWarnings(deathProbabilities(observedQ, YOB = 1998, ages = c(2, 1, 2, 5))), c(0.3, 0.2, 0.3, NA))
expectEqual(fillAges(c(0.1, 0.2), givenAges = 60:61, neededAges = c(61, 59, 61), fill = 0), c(0.2, 0, 0.2))

# MT-009: pT.recalculateTotalMortality works and stores the total mortality
zeroes = mortalityTable.zeroes(ages = 60:62)
pt = pensionTable(qx = p60, ix = zeroes, qix = p60, rx = zeroes, apx = zeroes, qpx = p60,
                  hx = zeroes, qwy = p60, yx = zeroes, qgx = zeroes, baseYear = 2020)
expectEqual(pT.recalculateTotalMortality(pt)@qgx@deathProbs, pT.calculateTotalMortality(pt))

# MT-014: Makeham-Gompertz with c = 1 has the constant force of mortality A + B
mg = mortalityTable.MakehamGompertz(A = 0.001, B = 0.01, c = 1, omega = 10)
expectEqual(deathProbabilities(mg), rep(1 - exp(-0.011), 11))

# MT-020: generateAgeShift with equally spaced birth years
shifts = generateAgeShift(1, c(1950, 1960, 1970))
expectEqual(shifts[c("1950", "1959", "1960", "1969"), "shifts"], c(1, 1, 0, 0))

# MT-025: mT.setTrend needs a base year and uses trend 0 for uncovered ages
expectError(mT.setTrend(mortalityTable.period(ages = 60:62, deathProbs = c(0.1, 0.2, 0.3)), trend = 0.01))
partialTrend = mT.setTrend(p60, trend = log(2), trendages = 60)
expectEqual(periodDeathProbabilities(partialTrend, Period = 2021), c(0.05, 0.2, 0.3))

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
