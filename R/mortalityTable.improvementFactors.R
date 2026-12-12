#' @include mortalityTable.R mortalityTable.period.R
NULL

setClassUnion("vectorOrMatrix", c("numeric", "matrix"))

#' Class mortalityTable.improvementFactors - Cohort life table with improvement
#' factors
#'
#' A cohort life table, obtained by an improvement factor projection
#' from a given base table (PODs for a given observation year).
#'
#' The death probability at age \eqn{x} in year \eqn{t > baseYear} is the base
#' probability multiplied by \eqn{\prod_{s = baseYear}^{t-1} (1 - improvement_{x, s})}
#' (and divided by the corresponding product for \eqn{t < baseYear}).
#'
#' @slot baseYear    The base year for the improvements (\code{baseTable}
#'                   describes the death probabilities in this year)
#' @slot improvement Yearly improvement factors: either one value per age (or
#'                   a single value for all ages), constant over time, or a
#'                   matrix with one row per age (in the order of the ages;
#'                   row names, if given, must be the ages) and one column per
#'                   calendar year (column names = years). For years before
#'                   the first or after the
#'                   last column, the improvements of the first or last column
#'                   are used.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' # AVOe 2005R base table with yearly improvements of 3% for age 0, linearly
#' # decreasing to 0% for age 120.
#' tb = mortalityTable.improvementFactors(
#'     ages = ages(AVOe2005R.male),
#'     deathProbs = periodDeathProbabilities(AVOe2005R.male, Period = 2002),
#'     baseYear = 2002,
#'     improvement = 0.03 * (1 - ages(AVOe2005R.male)/121),
#'     name = "AVOe 2005R base with linearly falling improvements (DEMO)"
#' )
#' # Yearly trend is declining:
#' plotMortalityTrend(tb, AVOe2005R.male, Period = 2017, title = "Mortality Trend")
#' # The cohort tables for different birth years:
#' plot(getCohortTable(tb, YOB = 1963), getCohortTable(tb, YOB = 2017))
#'
#' @export mortalityTable.improvementFactors
#' @exportClass mortalityTable.improvementFactors
mortalityTable.improvementFactors = setClass(
    "mortalityTable.improvementFactors",
    slots = list(
        baseYear = "numeric",
        improvement = "vectorOrMatrix"
    ),
    prototype = list(
        baseYear = 2012,
        improvement = rep(0,121)
    ),
    contains = "mortalityTable.period"
)

# The improvement factors are either one value per age (or a single value for
# all ages), or a matrix with one row per age and the calendar years as column
# names (the years are looked up by name, the ages by position).
setValidity("mortalityTable.improvementFactors", function(object) {
    n = length(object@ages)
    if (is.matrix(object@improvement)) {
        if (nrow(object@improvement) != n) {
            return(gettextf("the improvement matrix has %d rows, but the table has %d ages",
                           nrow(object@improvement), n))
        }
        if (is.null(colnames(object@improvement))) {
            return(gettext("the columns of the improvement matrix must be named by the calendar years"))
        }
        # The rows are used by position; row names that are not the ages
        # would indicate a misaligned matrix
        rn = rownames(object@improvement)
        if (!is.null(rn) && !identical(rn, as.character(object@ages))) {
            return(gettext("the row names of the improvement matrix must be the ages of the table (or be omitted)"))
        }
    } else if (!(length(object@improvement) %in% c(1, n))) {
        return(gettextf("improvement has %d values, but the table has %d ages",
                       length(object@improvement), n))
    }
    TRUE
})



#' Calculate the improvement factors for the given birth-year and the
#' \code{\linkS4class{mortalityTable.improvementFactors}} object
#'
#' Returns the factors by which the base table is multiplied, one per age:
#' for the period \code{Period}, or along the cohort of birth year \code{YOB}
#' (age \eqn{x} in calendar year \code{YOB} + \eqn{x}). Improvements given as a
#' matrix (one row per age in the order of the ages, column names = calendar
#' years) are looked up by age and year; years outside the columns use the
#' first or last column.
#'
#' @param object A mortality table object (instance of a \code{\linkS4class{mortalityTable.improvementFactors}} class)
#' @param ... Currently unused
#' @param Period Observation period (either \code{Period} or \code{YOB} should be given)
#' @param YOB Year of birth (either \code{Period} or \code{YOB} should be given)
#'
#' @examples
#' pensionTables.load("USA_PensionPlan_RP2014")
#' calculateImprovements(RP2014.male@qx, YOB = 2017)
#'
#' @exportMethod calculateImprovements
setGeneric("calculateImprovements", function(object, ...) standardGeneric("calculateImprovements"));

#' @describeIn calculateImprovements Calculate the total mortality improvement
#' factors relative to the base year for the given birth-year and the
#' \code{\linkS4class{mortalityTable.improvementFactors}} object
setMethod("calculateImprovements", "mortalityTable.improvementFactors",
    function(object, ..., Period = NULL, YOB = 1982) {
        if (is.array(object@improvement)) {
            # All years outside the observation interval use the improvements
            # at the boundaries
            minObservation = strtoi(utils::head(colnames(object@improvement), 1))
            maxObservation = strtoi(utils::tail(colnames(object@improvement), 1))

            if (!missing(Period) && !is.null(Period)) {
                # Period improvements:
                if (Period == object@baseYear) {
                    ags = ages(object)
                    improvements = rep(1, length(ags))
                    names(improvements) = ags
                } else if (Period < object@baseYear) {
                    # Past mortalities
                    years = Period:(object@baseYear - 1)
                    years = sapply(years, function(x) { max(x, minObservation) } )
                    imprY = 1 - object@improvement[,as.character(years), drop = FALSE]
                    improvements = 1 / apply(imprY, 1, prod)
                } else {
                    # Projection into the future
                    years = object@baseYear:(Period - 1)
                    years = sapply(years, function(x) { min(x, maxObservation) } )
                    imprY = 1 - object@improvement[,as.character(years), drop = FALSE]
                    improvements = apply(imprY, 1, prod)
                }
            } else {
                # Generational improvements
                ags = ages(object)
                # For each age (row i of the matrix, rows are in the order of the
                # ages), determine the year and the improvement factors
                # until/from the base year and multiply them
                improvements = sapply(seq_along(ags), function(i) {
                    yr = YOB + ags[i]
                    if (yr == object@baseYear) {
                        1
                    } else if (yr < object@baseYear) {
                        # Past mortalities
                        years = yr:(object@baseYear - 1)
                        years = sapply(years, function(x) { max(x, minObservation) } )
                        imprY = 1 - object@improvement[i, as.character(years)]
                        1 / prod(imprY)
                    } else {
                        # Projection into the future
                        years = object@baseYear:(yr - 1)
                        years = sapply(years, function(x) { min(x, maxObservation) } )
                        imprY = 1 - object@improvement[i, as.character(years)]
                        prod(imprY)
                    }
                })
                names(improvements) = ags
            }
        } else {
            if (!missing(Period) && !is.null(Period)) {
                improvements = (1 - object@improvement) ^ (Period - object@baseYear);
            } else {
                improvements = (1 - object@improvement) ^ (YOB + ages(object) - object@baseYear);
            }
        }
        improvements
    }
)

