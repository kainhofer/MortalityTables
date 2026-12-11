#' @include mortalityTable.R mortalityTable.period.R mortalityTable.ageShift.R mortalityTable.trendProjection.R mortalityTable.improvementFactors.R mortalityTable.mixed.R fillAges.R
NULL

#' Return the (cohort) death probabilities of the life table given the birth year (if needed)
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param ... Other parameters (currently unused)
#' @param ages Desired age range (if NULL, the probabilities of the age range provided by the table will be returned), missing ages will be filled with NA
#' @param YOB The birth year for which the death probabilities should be calculated
#'
#' @details The result is capped to the valid range of the table (see
#' \code{\link{valueRange}}), i.e. death probabilities to \eqn{[0, 1]}. A loading,
#' a negative or backward projected trend or a modification can otherwise move a
#' probability outside this range.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' deathProbabilities(AVOe2005R.male, YOB = 1975)
#' deathProbabilities(AVOe2005R.male, YOB = 2017)
#'
#' @exportMethod deathProbabilities
setGeneric("deathProbabilities", function(object, ..., ages = NULL, YOB = 1975) {
    # All methods return values capped to the valid range of the table (a loading
    # or trend can e.g. push a death probability of 1 above 1), see valueRange().
    # Evaluate the method first, so that its warnings are not reported as
    # coming from capToRange() (lazy evaluation of the argument).
    # The assignment must use "<-": setGeneric() does not look into "="
    # assignments, would not find standardGeneric() and would silently drop
    # the capping (the generic would become a standard generic).
    values <- standardGeneric("deathProbabilities")
    capToRange(values, valueRange(object))
});

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'                                life table given the birth year (if needed)
setMethod("deathProbabilities", "mortalityTable.period",
          function(object, ..., ages = NULL, YOB = 1975) {
              fillAges(
                  object@modification(object@deathProbs * (1 + object@loading)),
                  givenAges = ages(object),
                  neededAges = ages
              );
          })

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'                                life table given the birth year (if needed)
setMethod("deathProbabilities","mortalityTable.ageShift",
          function(object,  ..., ages = NULL, YOB = 1975) {
              qx = shiftedProbabilities(object, ageShift(object, YOB))
              fillAges(qx, givenAges = ages(object), neededAges = ages)
          })

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'                                life table given the birth year (if needed)
setMethod("deathProbabilities","mortalityTable.trendProjection",
          function(object,  ..., ages = NULL, YOB = 1975) {
              qx = object@deathProbs * (1 + object@loading);
              givenAges = object@ages;
              # Calendar year in which the cohort attains each age of the table
              years = YOB + givenAges;
              if (is.null(object@trend2) || length(object@trend2) <= 1) {
                  damping = sapply(
                      givenAges,
                      function(age) { object@dampingFunction(YOB + age - object@baseYear) }
                  );
                  finalqx = exp(-object@trend * damping) * qx;
              } else {
                  # dampingFunction(year) is the weight of the first trend (trend2
                  # gets the rest). It is NOT a yearly weight, but the cumulative
                  # average weight from the base year until the observation year!
                  weights = sapply(years, object@dampingFunction);
                  finalqx = qx * exp(
                      -(object@trend * weights + object@trend2 * (1 - weights)) *
                          (years - object@baseYear))
              }
              fillAges(object@modification(finalqx), givenAges = givenAges, neededAges = ages)
          })

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'                                life table given the birth year (if needed)
setMethod("deathProbabilities","mortalityTable.improvementFactors",
          function(object,  ..., ages = NULL, YOB = 1975) {
              qx = object@deathProbs * (1 + object@loading);
              impr = calculateImprovements(object, ..., YOB = YOB)
              fillAges(
                  object@modification(impr * qx),
                  givenAges = ages(object),
                  neededAges = ages)
          })

#' @describeIn deathProbabilities Return the (cohort) death probabilities of the
#'                                life table given the birth year (if needed)
setMethod("deathProbabilities","mortalityTable.mixed",
          function(object,  ..., ages = NULL, YOB = 1975) {
              # Evaluate both tables on the same ages, otherwise tables with
              # different age ranges would be combined element by element
              if (is.null(ages)) {
                  ages = ages(object)
              }
              qx1 = deathProbabilities(object@table1, ..., ages = ages, YOB = YOB);
              qx2 = deathProbabilities(object@table2, ..., ages = ages, YOB = YOB);
              mixedqx = (object@weight1 * qx1 + object@weight2 * qx2)/(object@weight1 + object@weight2) * (1 + object@loading);
              # We already have the correct ages from the deathProbabilities call above
              object@modification(mixedqx)
          })
