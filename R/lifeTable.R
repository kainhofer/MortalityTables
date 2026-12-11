#' @include mortalityTable.R
NULL

#' Return the lifetable object (package lifecontingencies) for the cohort life table
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param ... Parameters to be passed to the \code{deathProbabilities} method
#'            of the life table
#' @param ages The ages to include (default: all ages of the table). The ages
#'             should be consecutive. A \code{lifetable} object always starts at
#'             age 0, so if the first age is above 0, the younger ages are
#'             filled with death probability 0. If the last death probability
#'             is not 1, one more age with death probability 1 is added to
#'             close the table.
#'
#' @details The life table holds the cohort death probabilities returned by
#' \code{\link{deathProbabilities}}, so pass the birth year as \code{YOB}.
#' Without \code{YOB}, the default birth year of \code{deathProbabilities}
#' (1975) is used. For a table with a trend or improvement factors, the result
#' then differs from the base table stored in the \code{deathProbs} slot,
#' which describes the probabilities of the base year. For a period life table,
#' convert the table with \code{\link{getPeriodTable}} first, e.g.
#' \code{lifeTable(getPeriodTable(object, Period = 2020))}.
#'
#' @examples
#' if (requireNamespace("lifecontingencies", quietly = TRUE)) {
#' library("lifecontingencies")
#' mortalityTables.load("Austria_Annuities")
#' lifeTable(AVOe2005R.male, YOB = 2017)
#' axn(lifeTable(AVOe2005R.male, YOB = 1975), x = 65, i = 0.03)
#' axn(lifeTable(AVOe2005R.male, YOB = 2017), x = 65, i = 0.03)
#' }
#' @exportMethod lifeTable
setGeneric("lifeTable", function(object, ...) standardGeneric("lifeTable"));

#' @describeIn lifeTable Return the lifetable object (package lifecontingencies)
#'             for the cohort life table
setMethod("lifeTable","mortalityTable",
          function(object,  ..., ages = NULL) {
              if (!requireNamespace("lifecontingencies", quietly = TRUE)) {
                  stop("The MortalityTables::lifeTable function requires the lifecontingencies package to be installed. Please install it, if you intend to use the lifeTable function.")
              }
              if (is.null(ages)) {
                  ages = ages(object)
              }
              qx = deathProbabilities(object, ..., ages = ages);
              # lifecontingencies life tables always start at age 0
              if (min(ages) > 0) {
                  qx = c(rep(0, min(ages)), qx);
              }
              # Close the table with q = 1 at the end
              if (!isTRUE(qx[[length(qx)]] == 1)) {
                  qx = c(qx, 1);
              }
              lifecontingencies::probs2lifetable(qx, type = "qx")
          })

#' @describeIn lifeTable Return the lifetable object (package lifecontingencies) from the mortalityTable objects stored in the array
setMethod("lifeTable", "array",
          function(object,  ...) {
              array(
                  lapply(object, lifeTable,  ...),
                  dim = dim(object), dimnames = dimnames(object))
          })
#' @describeIn lifeTable Return the lifetable object (package lifecontingencies)  from the mortalityTable objects stored in the list
setMethod("lifeTable", "list",
          function(object,  ...) {
              lapply(object, lifeTable, ...)
          })

#' @describeIn lifeTable Empty dummy function to handle unassigned variables
setMethod("lifeTable", "NULL",
          function(object,  ...) {
              NULL
          })

