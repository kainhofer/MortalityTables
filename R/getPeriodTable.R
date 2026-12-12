#' @include mortalityTable.R
NULL

#' Return the period life table as a \code{mortalityTable.period} object
#'
#' @details The returned table contains the period death probabilities (including loading
#' and modification of \code{object}), so it has no loading and no modification
#' of its own.
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param Period The observation year, for which the death probabilities should
#'        be determined. If missing, the base year of the table is used.
#' @param ... Other parameters, passed on to \code{\link{periodDeathProbabilities}}
#' @param ages (optional) The ages of the returned table. By default, all ages
#'        of \code{object}. Ages not covered by \code{object} get \code{NA}.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' tb17 = getPeriodTable(AVOe2005R.male, Period = 2017)
#' # The tb17 is a fixed table with no trend any more
#' plot(AVOe2005R.male, tb17, YOB = 1975)
#' # Only the ages from 60 to 100
#' tb17.old = getPeriodTable(AVOe2005R.male, Period = 2017, ages = 60:100)
#'
#' @exportMethod getPeriodTable
setGeneric("getPeriodTable",
           function(object, Period, ...)
               standardGeneric("getPeriodTable")
);

#' @describeIn getPeriodTable Return the period life table as a
#'             \code{mortalityTable.period} object
setMethod("getPeriodTable","mortalityTable",
          function (object, Period, ..., ages = NULL) {
              if(missing(Period)) {
                  Period = baseYear(object)
              }
              if (is.null(ages)) {
                  ages = ages(object)
              }
              # Use the same ages for both slots, so the table is consistent.
              # Keep the value range (e.g. ages of mortalityTable.ageValues).
              tbl = mortalityTable.period(
                  baseYear = Period,
                  ages = ages,
                  range = valueRange(object),
                  deathProbs = periodDeathProbabilities(object, ..., ages = ages, Period = Period)
              )
              # Name ", Period 2020" (translated in plots, see tableLabel())
              addNamePart(tbl, object, "Period", Period, text = paste0(", Period ", Period))
          })
