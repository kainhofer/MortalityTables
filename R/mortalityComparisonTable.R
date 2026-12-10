#' @import stats
NULL

ageRanges = function(ages, binsize = 5) {
    rangestart = floor(ages / binsize) * binsize
    sapply(X = rangestart, FUN = function(start) sprintf("%d-%d", start, start + binsize - 1) )
}

#' Calculate relative mortalities for age bands and birth years
#'
#' @param table1,table2 The \code{\link{mortalityTable}} objects to compare (mortalities of \code{table1} relative to \code{table2})
#' @param years Vector of birth years to include in the comparisons.
#' @param ages Vector of ages to include in the comparisons
#' @param binsize How many ages to combine into one age band
#' @param ... Other parameters (currently unused)
#' @param na.rm Whether missing values should be ignored when averaging the
#'              ratios within an age band (default: \code{FALSE})
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' # Compare mortality of Austrian male and female annuitants born 1930 to 2030
#' mortalityComparisonTable(
#'     AVOe2005R.male, AVOe2005R.female,
#'     years = seq(1930, 2030, by = 10),
#'     ages = 0:119)
#'
#' # Compare the two Austrian male annuity tables AVOe 2005-R and AVOe 1996-R,
#' # combining ages 10-19, 20-29, etc.
#' mortalityComparisonTable(
#'     AVOe2005R.male, AVOe1996R.male,
#'     years = seq(1930, 2030, by = 10),
#'     ages = 0:109, binsize=10)
#'
#'
#' @export
mortalityComparisonTable = function(table1, table2, years, ages, binsize = 5, ..., na.rm = FALSE) {
    # Cohort death probabilities of a table for the given ages (rows) and birth
    # years (columns). Ages not covered by the table are NA.
    cohortProbs = function(table) {
        probs = lapply(years, function(y) {
            fillAges(deathProbabilities(table, YOB = y), givenAges = ages(table), neededAges = ages)
        })
        do.call(cbind, probs)
    }
    q1 = cohortProbs(table1)
    q2 = cohortProbs(table2)

    # Calculate the ratios of the two tables and average them within the age bands:
    ratios = as.data.frame(q1 / q2)
    colnames(ratios) = years
    ageRanges = ageRanges(ages, binsize = binsize)
    averages = aggregate(ratios, by = list(Ages = factor(ageRanges, levels = unique(ageRanges))), FUN = mean, na.rm = na.rm)
    rownames(averages) = averages$Ages
    averages$Ages = NULL

    averages
}
