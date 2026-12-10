# Invariant tests: properties that every table class must satisfy (see
# AGENTS.md and MT-046 in Concepts/ISSUES.md). Unlike the regression tests,
# they do not check single values but the consistency between the public
# access paths (period vs. cohort, all ages vs. explicit ages, table vs.
# materialized table). Plain base R assertions, no testing framework needed.
library(MortalityTables)

expectEqual = function(actual, expected, info) {
    if (!isTRUE(all.equal(as.numeric(actual), as.numeric(expected)))) {
        stop("Invariant failed: ", info,
             "\n  actual:   ", paste(signif(as.numeric(actual), 6), collapse = ", "),
             "\n  expected: ", paste(signif(as.numeric(expected), 6), collapse = ", "),
             call. = FALSE)
    }
}


###############################################################################
# Fixtures: one table per single-life class, all starting at age 60 (not 0),
# with a loading where the class supports one
###############################################################################

fixtureAges = 60:64
baseQ = c(0.010, 0.012, 0.015, 0.019, 0.024)
baseTrend = c(0.030, 0.025, 0.020, 0.015, 0.010)

improvementMatrix = outer(baseTrend, seq(1, 0.3, length.out = 8))
dimnames(improvementMatrix) = list(fixtureAges, 2018:2025)

observedYears = 2000:2045
observedProbs = as.data.frame(outer(baseQ, 1 - 0.01 * (observedYears - 2000)))
names(observedProbs) = observedYears

singleLifeTables = list(
    period = mortalityTable.period(
        ages = fixtureAges, deathProbs = baseQ, loading = 0.1),
    trend = mortalityTable.trendProjection(
        ages = fixtureAges, deathProbs = baseQ, baseYear = 2020, trend = baseTrend, loading = 0.1),
    damped = mortalityTable.trendProjection(
        ages = fixtureAges, deathProbs = baseQ, baseYear = 2020, trend = baseTrend,
        # elapsed years -> effective years (trend stops after 5 years)
        dampingFunction = function(n) pmin(n, 5)),
    twoTrends = mortalityTable.trendProjection(
        ages = fixtureAges, deathProbs = baseQ, baseYear = 2020, trend = baseTrend,
        trend2 = baseTrend / 3,
        # calendar year -> weight of trend (moves to trend2 from 2020 to 2030)
        dampingFunction = function(year) pmin(1, pmax(0, (2030 - year) / 10))),
    improvementVector = mortalityTable.improvementFactors(
        ages = fixtureAges, deathProbs = baseQ, baseYear = 2020, improvement = baseTrend, loading = 0.1),
    improvementMatrix = mortalityTable.improvementFactors(
        ages = fixtureAges, deathProbs = baseQ, baseYear = 2020, improvement = improvementMatrix),
    ageShift = mortalityTable.ageShift(
        ages = fixtureAges, deathProbs = baseQ,
        ageShifts = data.frame(YOB = c(1940, 1955, 1965), shifts = c(1, 0, -1))),
    observed = mortalityTable.observed(
        ages = fixtureAges, years = observedYears, deathProbs = observedProbs),
    makeham = mortalityTable.MakehamGompertz(A = 0.0002, B = 0.00001, c = 1.11),
    weibull = mortalityTable.Weibull(k = 1e-10, n = 4.8),
    deMoivre = mortalityTable.deMoivre(omega = 100),
    ageValues = mortalityTable.ageValues(
        ages = fixtureAges, deathProbs = fixtureAges - 3, range = c(0, 120))
)
# Mixed tables, also with components that cover different ages
singleLifeTables$mixed = mortalityTable.mixed(
    table1 = singleLifeTables$trend, table2 = singleLifeTables$improvementMatrix,
    weight1 = 0.6, weight2 = 0.4, loading = 0.05)
singleLifeTables$mixedDomains = mortalityTable.mixed(
    table1 = singleLifeTables$period,
    table2 = mortalityTable.trendProjection(
        ages = 62:70, deathProbs = seq(0.02, 0.06, length.out = 9), baseYear = 2020, trend = rep(0.02, 9)),
    weight1 = 0.5, weight2 = 0.5)
# Joined tables: observations until 2020, then a projection, then a third
# table (covering other ages) from 2030
singleLifeTables$joined = mortalityTable.joined(
    tables = list(singleLifeTables$observed, singleLifeTables$trend,
                  mortalityTable.period(ages = 58:63, deathProbs = seq(0.008, 0.018, by = 0.002))),
    switchYears = c(2021, 2030), loading = 0.05)
# Joint lives of trended tables (second life two years older, third one year younger)
singleLifeTables$jointLives = mortalityTable.jointLives(
    table = list(singleLifeTables$trend, singleLifeTables$damped))

# The cohort probabilities of a joint-life table depend on the age differences;
# all other tables ignore this argument
jointDifferences = c(2, -1)
evalArgs = function(tbl) {
    if (is(tbl, "mortalityTable.jointLives")) list(ageDifferences = jointDifferences) else list()
}
periodQ = function(tbl, Period, ages = NULL) {
    do.call(periodDeathProbabilities, c(list(tbl, Period = Period, ages = ages), evalArgs(tbl)))
}
cohortQ = function(tbl, YOB, ages = NULL) {
    do.call(deathProbabilities, c(list(tbl, YOB = YOB, ages = ages), evalArgs(tbl)))
}

# Periods before, at and after the base year 2020, at the boundaries of the
# damping and of the improvement matrix
testPeriods = c(2010, 2017, 2018, 2020, 2021, 2025, 2026, 2030, 2040)


###############################################################################
# 1. Period/cohort diagonal: period P at age x equals cohort P - x at age x
###############################################################################

for (nm in names(singleLifeTables)) {
    tbl = singleLifeTables[[nm]]
    testAges = intersect(ages(tbl), fixtureAges)
    if (is(tbl, "mortalityTable.jointLives")) {
        # Only ages where all lives are inside their tables: above the last age,
        # the last value of the table is used, which (for a table not closed
        # with q = 1) comes from a different calendar year in the cohort view
        testAges = 61:62
    }
    for (P in testPeriods) {
        period = periodQ(tbl, Period = P, ages = testAges)
        cohort = vapply(testAges, function(x) cohortQ(tbl, YOB = P - x, ages = x), numeric(1))
        expectEqual(period, cohort, sprintf("%s: period %d equals the cohort diagonal", nm, P))
    }
}


###############################################################################
# 2. Explicit ages: same values as the full age vector, in the requested
#    order; ages outside the table give NA
###############################################################################

for (nm in names(singleLifeTables)) {
    tbl = singleLifeTables[[nm]]
    allAges = ages(tbl)
    requested = rev(intersect(allAges, fixtureAges))
    outside = c(max(allAges) + 1, if (min(allAges) > 0) min(allAges) - 1)
    for (P in c(2015, 2025)) {
        expectEqual(periodQ(tbl, Period = P, ages = requested),
                    periodQ(tbl, Period = P)[match(requested, allAges)],
                    sprintf("%s: period %d with reordered ages", nm, P))
        stopifnot(all(is.na(periodQ(tbl, Period = P, ages = outside))))
    }
    for (YOB in c(1950, 1965)) {
        expectEqual(cohortQ(tbl, YOB = YOB, ages = requested),
                    cohortQ(tbl, YOB = YOB)[match(requested, allAges)],
                    sprintf("%s: cohort %d with reordered ages", nm, YOB))
        stopifnot(all(is.na(cohortQ(tbl, YOB = YOB, ages = outside))))
    }
}


###############################################################################
# 3. Probabilities lie in [0, 1] (other values in the range of the table)
###############################################################################

for (nm in names(singleLifeTables)) {
    tbl = singleLifeTables[[nm]]
    range = if (is(tbl, "mortalityTable.ageValues")) valueRange(tbl) else c(0, 1)
    for (P in testPeriods) {
        q = periodQ(tbl, Period = P)
        stopifnot(all(is.na(q) | (q >= range[1] & q <= range[2])))
        q = cohortQ(tbl, YOB = P - 60)
        stopifnot(all(is.na(q) | (q >= range[1] & q <= range[2])))
    }
}


###############################################################################
# 4. Materialized period and cohort tables reproduce the source slice (the
#    loading must not be applied twice)
###############################################################################

for (nm in setdiff(names(singleLifeTables), "jointLives")) {
    tbl = singleLifeTables[[nm]]
    for (P in c(2015, 2025)) {
        expectEqual(periodDeathProbabilities(getPeriodTable(tbl, Period = P), Period = 2000),
                    periodDeathProbabilities(tbl, Period = P),
                    sprintf("%s: getPeriodTable(Period = %d)", nm, P))
    }
    for (YOB in c(1950, 1965)) {
        expectEqual(deathProbabilities(getCohortTable(tbl, YOB = YOB), YOB = 2000),
                    deathProbabilities(tbl, YOB = YOB),
                    sprintf("%s: getCohortTable(YOB = %d)", nm, YOB))
    }
}


###############################################################################
# 5. Mixed tables: weighted average of the components at the same ages; NA
#    where a component is not defined
###############################################################################

mixedDomains = singleLifeTables$mixedDomains
for (P in c(2015, 2025)) {
    q1 = periodDeathProbabilities(mixedDomains@table1, Period = P, ages = fixtureAges)
    q2 = periodDeathProbabilities(mixedDomains@table2, Period = P, ages = fixtureAges)
    expectEqual(periodDeathProbabilities(mixedDomains, Period = P), (q1 + q2) / 2,
                sprintf("mixed table with unequal domains, period %d", P))
    stopifnot(identical(is.na(periodDeathProbabilities(mixedDomains, Period = P)), fixtureAges < 62))
}


###############################################################################
# 6. Joint lives: q = 1 - prod(1 - q_i) of the individual lives, and all
#    input forms (age differences, ages of all lives, birth years) agree
###############################################################################

jointLives = singleLifeTables$jointLives
lifeTables = list(singleLifeTables$trend, singleLifeTables$damped, singleLifeTables$damped)
YOB1 = 1958
for (x in 61:62) {
    lifeAges = x + c(0, jointDifferences)
    lifeYOBs = YOB1 - c(0, jointDifferences)
    qLives = vapply(1:3, function(i) deathProbabilities(lifeTables[[i]], YOB = lifeYOBs[i], ages = lifeAges[i]), numeric(1))
    expected = 1 - prod(1 - qLives)
    expectEqual(deathProbabilities(jointLives, YOB = YOB1, ageDifferences = jointDifferences, ages = x), expected,
                sprintf("joint lives (age differences), age %d", x))
    expectEqual(deathProbabilities(jointLives, YOB = YOB1, agesJoint = 60 + c(0, jointDifferences), ages = x), expected,
                sprintf("joint lives (ages of all lives), age %d", x))
    expectEqual(deathProbabilities(jointLives, YOB = lifeYOBs, ages = x), expected,
                sprintf("joint lives (birth years), age %d", x))
}


###############################################################################
# 7. Pension tables: the transition matrices are stochastic matrices (entries
#    in [0, 1], row sums 1) for cohorts and periods. Rows of states whose
#    probabilities are not published for an age (NA, e.g. the RP2014 employee
#    mortality above 80) are skipped; the fixture must not have any.
###############################################################################

checkTransitionMatrices = function(probs, info, allowNA = FALSE) {
    tp = probs$transitionProbabilities
    rowSums = apply(tp, c(1, 3), sum)
    defined = !is.na(rowSums)
    stopifnot(allowNA || all(defined), mean(defined) > 0.5)
    stopifnot(all(is.na(tp) | (tp >= 0 & tp <= 1)))
    expectEqual(rowSums[defined], rep(1, sum(defined)), paste(info, "row sums"))
}

fixtureTable = function(q) mortalityTable.period(ages = fixtureAges, deathProbs = q)
pensionFixture = pensionTable(
    qx = singleLifeTables$trend, ix = fixtureTable(c(0.02, 0.03, 0.04, 0.05, 0.06)),
    qix = fixtureTable(baseQ * 3), rx = fixtureTable(rep(0.01, 5)),
    apx = mortalityTable.once(63, ages = fixtureAges), qpx = singleLifeTables$improvementVector,
    hx = fixtureTable(rep(0.7, 5)), qwy = singleLifeTables$period,
    yx = mortalityTable.ageValues(ages = fixtureAges, deathProbs = fixtureAges - 3),
    qgx = fixtureTable(baseQ))

pensionTables.load("USA_PensionPlan_RP2014")
for (pt in list(pensionFixture, RP2014.male, RP2014.female)) {
    allowNA = !identical(pt, pensionFixture)
    for (retirement in list(NULL, 62)) {
        checkTransitionMatrices(
            transitionProbabilities(pt, YOB = 1958, retirement = retirement, as.data.frame = FALSE),
            paste(pt@name, "cohort"), allowNA = allowNA)
        checkTransitionMatrices(
            periodTransitionProbabilities(pt, Period = 2025, retirement = retirement, as.data.frame = FALSE),
            paste(pt@name, "period"), allowNA = allowNA)
    }
}


###############################################################################
# 8. Loader: a bundled table loads into the session and reproduces its source
###############################################################################

stopifnot("Austria_Annuities" %in% mortalityTables.list())
mortalityTables.load("Austria_Annuities")
stopifnot(exists("AVOe2005R.male"))
avoe2005r = utils::read.csv(system.file("extdata", "Austria_Annuities_AVOe2005R.csv", package = "MortalityTables"),
                            skip = 2)
# In the base year 2001 the period probabilities are the published base table
expectEqual(periodDeathProbabilities(AVOe2005R.male, Period = 2001, ages = 65),
            avoe2005r$qx2001[avoe2005r$age == 65], "AVÖ 2005-R male, age 65 in 2001")
