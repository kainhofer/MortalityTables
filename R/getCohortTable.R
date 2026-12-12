#' @include mortalityTable.R
NULL

#' Return the cohort life table as a \code{mortalityTable.period} object
#'
#' @details The returned table contains the cohort death probabilities (including loading
#' and modification of \code{object}), so it has no loading and no modification
#' of its own.
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param YOB The birth year for which the life table should be calculated
#' @param ... Other parameters, passed on to \code{\link{deathProbabilities}}
#' @param ages (optional) The ages of the returned table. By default, all ages
#'        of \code{object}. Ages not covered by \code{object} get \code{NA}.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' tb75 = getCohortTable(AVOe2005R.male, YOB = 1975)
#' # The tb75 is a fixed table with no trend any more
#' plot(AVOe2005R.male, tb75, Period = 2017)
#' # Only the ages from 60 to 100
#' tb75.old = getCohortTable(AVOe2005R.male, YOB = 1975, ages = 60:100)
#'
#' @exportMethod getCohortTable
setGeneric("getCohortTable", function(object, YOB, ...) standardGeneric("getCohortTable"));

#' @describeIn getCohortTable Return the cohort life table as a
#'             \code{mortalityTable.period} object
setMethod("getCohortTable","mortalityTable",
          function(object, YOB, ..., ages = NULL) {
              if (is.null(ages)) {
                  ages = ages(object)
              }
              # Use the same ages for both slots, so the table is consistent.
              # Keep the value range (e.g. ages of mortalityTable.ageValues).
              tbl = mortalityTable.period(
                  baseYear = YOB,
                  ages = ages,
                  range = valueRange(object),
                  deathProbs = deathProbabilities(object, ..., ages = ages, YOB = YOB)
              )
              # Name ", YOB 1970" (translated in plots, see tableLabel())
              addNamePart(tbl, object, "YOB", YOB, text = paste0(", YOB ", YOB))
          })
