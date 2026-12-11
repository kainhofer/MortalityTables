#' @include mortalityTable.R mortalityTable.period.R mortalityTable.trendProjection.R mortalityTable.improvementFactors.R mortalityTable.mixed.R fillAges.R
NULL

#' Return the (period) death probabilities of the life table for a given
#' observation year
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param ... Other parameters (currently unused)
#' @param ages Desired age range (if NULL, the probabilities of the age range provided by the table will be returned), missing ages will be filled with NA
#' @param Period  The observation year for which the period death probabilities should be determined
#'
#' @details The result is capped to the valid range of the table (see
#' \code{\link{valueRange}}), i.e. death probabilities to \eqn{[0, 1]}. A loading,
#' a negative or backward projected trend or a modification can otherwise move a
#' probability outside this range.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' periodDeathProbabilities(AVOe2005R.male, Period = 1975)
#' periodDeathProbabilities(AVOe2005R.male, Period = 2017)
#'
#' @exportMethod periodDeathProbabilities
setGeneric("periodDeathProbabilities", function(object, ..., ages = NULL, Period = 1975) {
    # All methods return values capped to the valid range of the table (a loading
    # or trend can e.g. push a death probability of 1 above 1), see valueRange().
    # Evaluate the method first, so that its warnings are not reported as
    # coming from capToRange() (lazy evaluation of the argument).
    # The assignment must use "<-": setGeneric() does not look into "="
    # assignments, would not find standardGeneric() and would silently drop
    # the capping (the generic would become a standard generic).
    values <- standardGeneric("periodDeathProbabilities")
    capToRange(values, valueRange(object))
});

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the life table for a given observation year
setMethod("periodDeathProbabilities", "mortalityTable.period",
          function(object, ..., ages = NULL, Period = 1975) {
              fillAges(
                  object@modification(object@deathProbs * (1 + object@loading)),
                  givenAges = ages(object),
                  neededAges = ages)
          })

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the life table for a given observation year
setMethod("periodDeathProbabilities", "mortalityTable.ageShift",
          function (object,  ..., ages = NULL, Period = 1975) {
              x = ages(object)
              shifts = vapply(Period - x, function(yob) ageShift(object, YOB = yob), numeric(1))
              fillAges(shiftedProbabilities(object, shifts), givenAges = x, neededAges = ages)
          })

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the life table for a given observation year
setMethod("periodDeathProbabilities", "mortalityTable.trendProjection",
          function(object,  ..., ages = NULL, Period = 1975) {
              qx = object@deathProbs * (1 + object@loading);
              if (is.null(object@trend2) || length(object@trend2) <= 1) {
                  # ages = 0:(length(qx)-1);
                  damping = object@dampingFunction(Period - object@baseYear);
                  finalqx = exp(-object@trend * damping) * qx;
              } else {
                  # dampingFunction(Period) is the cumulative weight of the first
                  # trend since the base year, trend2 gets the rest:
                  weight = object@dampingFunction(Period);
                  finalqx = qx * exp(
                      -(object@trend * weight + object@trend2 * (1 - weight)) *
                          (Period - object@baseYear))
              }
              fillAges(
                  object@modification(finalqx),
                  givenAges = ages(object),
                  neededAges = ages)
          })

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the life table for a given observation year
setMethod("periodDeathProbabilities", "mortalityTable.improvementFactors",
          function(object, ..., ages = NULL, Period = 1975) {
              qx = object@deathProbs * (1 + object@loading);
              impr = calculateImprovements(object, ..., Period = Period)
              fillAges(
                  object@modification(qx * impr),
                  givenAges = ages(object),
                  neededAges = ages)
          })

#' @describeIn periodDeathProbabilities Return the (period) death probabilities
#'             of the life table for a given observation year
setMethod("periodDeathProbabilities", "mortalityTable.mixed",
          function(object,  ..., ages = NULL, Period = 1975) {
              # Evaluate both tables on the same ages, otherwise tables with
              # different age ranges would be combined element by element
              if (is.null(ages)) {
                  ages = ages(object)
              }
              qx1 = periodDeathProbabilities(object@table1, ..., ages = ages, Period = Period);
              qx2 = periodDeathProbabilities(object@table2, ..., ages = ages, Period = Period);
              mixedqx = (object@weight1 * qx1 + object@weight2 * qx2) / (object@weight1 + object@weight2) * (1 + object@loading);
              # We already have the correct ages from the deathProbabilities call above
              object@modification(mixedqx)
          })

