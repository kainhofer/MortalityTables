#' @include mortalityTable.R mortalityTable.period.R
NULL

#' Class mortalityTable.trendProjection - Cohort mortality table with age-specific trend
#'
#' A cohort mortality table, obtained by a trend projection from a given base table
#' (PODs for a given observation year). Typically, the trend is obtained by
#' the Lee-Carter method or some other trend estimation.
#' The \code{dampingFunction} has a different meaning with one and with two trends.
#' In both cases, the value 1 means the full (current) trend \code{trend}:
#' \itemize{
#'   \item With one trend, \code{dampingFunction(t)} gets the number of years
#'         \eqn{t} since the base year \eqn{B} and returns the effective number
#'         of years \eqn{G(t)} for which the trend is applied. The death
#'         probability in calendar year \eqn{B+t} is
#'         \eqn{q_x \cdot \exp(-trend_x \cdot G(t))}.
#'   \item With two trends, \code{dampingFunction(year)} gets the calendar year
#'         \eqn{Y} and returns the cumulative weight \eqn{w(Y)} of the first
#'         trend \code{trend} from the base year until that year. The second
#'         trend \code{trend2} gets the weight \eqn{1-w(Y)}. The death
#'         probability in calendar year \eqn{Y} is
#'         \eqn{q_x \cdot \exp(-(w(Y) \cdot trend_x + (1-w(Y)) \cdot trend2_x) \cdot (Y - B))}.
#' }
#'
#' @slot baseYear The base year of the trend projection (\code{baseTable}
#'                describes the death probabilities in this year)
#' @slot trend    The yearly improvements of the log-death probabilities (per age)
#' @slot dampingFunction A possible damping of the trend. With one trend, a
#'                       function of the years since the base year that returns
#'                       the effective number of years. With two trends, a
#'                       function of the calendar year that returns the
#'                       cumulative weight of \code{trend} (\code{trend2} gets
#'                       the rest).
#' @slot trend2   The alternate (e.g. long-term) trend. If given, the damping
#'                function interpolates between \code{trend} and \code{trend2},
#'                otherwise the damping function simply modifies the number of
#'                years for which \code{trend} is applied.
#'
#' @examples
#' obsTable = mortalityTable.trendProjection(
#'     name = "Const. table with trend",
#'     baseYear = 2018,
#'     ages = 0:15,
#'     deathProbs = rep(0.02, 16),
#'     trend = c(
#'          0.045, 0.04, 0.03, 0.04, 0.042, 0.041, 0.038, 0.035,
#'          0.032, 0.031, 0.028, 0.020, 0.015, 0.01, 0.005, 0))
#' # In 2018 the flat mortality can be seen
#' plotMortalityTables(obsTable, Period = 2018, title = "Period death probabilities 2018")
#' # In 2038, the age-specific trend affected the probabilities differently for 20 years:
#' plotMortalityTables(obsTable, Period = 2038, title = "Period death probabilities 2038")
#' # Consequently, a person born 2018 will also not have constant death probabilities
#' plotMortalityTables(obsTable, YOB = 2018, title = "Cohort death probabilities, YOB 2018")
#'
#' plotMortalityTables(
#'     lapply(2018:2033, function(y) getCohortTable(obsTable, YOB = y)),
#'     title = "Cohort tables for different YOBs", legend.position = c(0.99, 0.01))
#' plotMortalityTables(
#'    lapply(2018:2033, function(y) getPeriodTable(obsTable, Period = y)),
#'    title = "Period tables for different years", legend.position = c(0.99, 0.01))
#'
#'
#' @export mortalityTable.trendProjection
#' @exportClass mortalityTable.trendProjection
mortalityTable.trendProjection = setClass(
    "mortalityTable.trendProjection",
    slots = list(
        baseYear = "numeric",
        trend = "numeric",
        dampingFunction = "function",
        trend2 = "numeric"
    ),
    prototype = list(
        baseYear = 1980,
        trend = rep(0,121),
        dampingFunction = identity,
        trend2 = 0
    ),
    contains = "mortalityTable.period"
)

# The trends are either one value per age or a single value for all ages.
# A trend2 with at most one value means that there is no second trend.
setValidity("mortalityTable.trendProjection", function(object) {
    errors = character()
    n = length(object@ages)
    if (!(length(object@trend) %in% c(1, n))) {
        errors = c(errors, gettextf("trend has %d values, but the table has %d ages",
                                   length(object@trend), n))
    }
    if (length(object@trend2) > 1 && length(object@trend2) != n) {
        errors = c(errors, gettextf("trend2 has %d values, but the table has %d ages",
                                   length(object@trend2), n))
    }
    if (length(errors) == 0) TRUE else errors
})
