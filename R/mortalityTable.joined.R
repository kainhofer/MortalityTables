#' @include mortalityTable.R ages.R baseYear.R getOmega.R fillAges.R deathProbabilities.R periodDeathProbabilities.R
NULL

#' Class mortalityTable.joined - Life table joined from tables for different calendar years
#'
#' A life table that uses different life tables for different calendar years,
#' e.g. observed death probabilities for the past and a projection for the
#' future, or an old annuity table until the year a new one was introduced.
#'
#' The first table applies to all calendar years before \code{switchYears[1]},
#' table \code{i + 1} to the years from \code{switchYears[i]} until
#' \code{switchYears[i + 1] - 1}, and the last table to all later years.
#' Every probability (age \eqn{x}, calendar year \eqn{t}) is taken from the table
#' that applies in year \eqn{t}: the period probabilities of year \eqn{t} come
#' from one table, while a cohort born in year \eqn{Y} uses each table for the
#' ages \eqn{x} with \eqn{Y + x} in its years. Each table is evaluated with its own
#' rules (e.g. its own projection, or the nearest-year rule of an observed
#' table). The loading and modification of the joined table are applied on top
#' of those of its tables.
#'
#' The ages of the joined table are all ages of its tables; ages that the table
#' of a year does not cover give \code{NA}. The base year (e.g. the default
#' period of \code{\link{getPeriodTable}}) is the base year of the last table.
#'
#' @slot tables      List of the joined \code{\linkS4class{mortalityTable}} objects, in chronological order
#' @slot switchYears The calendar years from which the second, third, ... table
#'                   applies (increasing, one value less than the number of tables)
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' # Use the AVOe 1996-R until 2004 and the AVOe 2005-R from 2005 on
#' joined = mortalityTable.joined(
#'     name = "AVOe 1996-R until 2004, AVOe 2005-R from 2005",
#'     tables = list(AVOe1996R.male, AVOe2005R.male), switchYears = 2005)
#' # The period probabilities of 2004 come from the AVOe 1996-R ...
#' periodDeathProbabilities(joined, Period = 2004, ages = 65:67)
#' periodDeathProbabilities(AVOe1996R.male, Period = 2004, ages = 65:67)
#' # ... those of 2005 from the AVOe 2005-R
#' periodDeathProbabilities(joined, Period = 2005, ages = 65:67)
#' # A cohort born 1940 uses the AVOe 1996-R up to age 64 (year 2004) and the
#' # AVOe 2005-R from age 65 on
#' plot(joined, AVOe1996R.male, AVOe2005R.male, YOB = 1940)
#'
#' @export mortalityTable.joined
#' @exportClass mortalityTable.joined
mortalityTable.joined = setClass(
    "mortalityTable.joined",
    slots = list(
        tables = "list",
        switchYears = "numeric"
    ),
    prototype = list(
        tables = list(),
        switchYears = numeric()
    ),
    contains = "mortalityTable"
)

setValidity("mortalityTable.joined", function(object) {
    n = length(object@tables)
    if (n == 0) {
        return(gettext("at least one table is needed"))
    }
    if (!all(vapply(object@tables, is, logical(1), "mortalityTable"))) {
        return(gettext("all tables must be mortalityTable objects"))
    }
    if (length(object@switchYears) != n - 1) {
        return(gettextf("%d tables need %d switch years, but %d are given",
                       n, n - 1, length(object@switchYears)))
    }
    if (any(!is.finite(object@switchYears)) || any(diff(object@switchYears) <= 0)) {
        return(gettext("the switch years must be finite and increasing"))
    }
    TRUE
})

# Index of the table that applies in the given calendar year(s)
joinedTableIndex = function(object, years) {
    findInterval(years, object@switchYears) + 1
}

#' @describeIn ages Return all ages of the tables of the joined life table
setMethod("ages", "mortalityTable.joined",
          function(object, ...) {
              sort(unique(unlist(lapply(object@tables, ages))))
          })

#' @describeIn getOmega Return the maximum age of the joined life table
setMethod("getOmega", "mortalityTable.joined",
          function(object) {
              max(ages(object), na.rm = TRUE)
          })

#' @describeIn baseYear Return the base year of the last table of the joined life table
setMethod("baseYear", "mortalityTable.joined",
          function(object, ...) {
              baseYear(object@tables[[length(object@tables)]])
          })

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the table that applies in the observation year
setMethod("periodDeathProbabilities", "mortalityTable.joined",
          function(object, ..., ages = NULL, Period = 1975) {
              givenAges = ages(object)
              if (is.null(ages)) {
                  ages = givenAges
              }
              # Evaluate the table of the period on all ages of the joined table,
              # so that the modification gets the full age vector
              tbl = object@tables[[joinedTableIndex(object, Period)]]
              qx = periodDeathProbabilities(tbl, ..., ages = givenAges, Period = Period)
              fillAges(object@modification(qx * (1 + object@loading)), givenAges = givenAges, neededAges = ages)
          })

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'             joined life table: each age uses the table that applies in the
#'             calendar year in which the cohort reaches that age
setMethod("deathProbabilities", "mortalityTable.joined",
          function(object, ..., ages = NULL, YOB = 1975) {
              givenAges = ages(object)
              if (is.null(ages)) {
                  ages = givenAges
              }
              # Table for each age (by the calendar year YOB + age)
              tableIdx = joinedTableIndex(object, YOB + givenAges)
              qx = rep(NA_real_, length(givenAges))
              for (i in unique(tableIdx)) {
                  sel = tableIdx == i
                  qx[sel] = deathProbabilities(object@tables[[i]], ..., ages = givenAges[sel], YOB = YOB)
              }
              fillAges(object@modification(qx * (1 + object@loading)), givenAges = givenAges, neededAges = ages)
          })
