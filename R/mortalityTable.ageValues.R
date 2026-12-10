#' @include mortalityTable.R mortalityTable.period.R valueRange.R
NULL

#' Class mortalityTable.ageValues - Age-dependent values that are not probabilities
#'
#' A table of values per age that are not death probabilities, e.g. the age (or
#' the age difference) of the widow(er) in a pension table (slot \code{yx} of a
#' \code{\linkS4class{pensionTable}}). It works like a
#' \code{\linkS4class{mortalityTable.period}}: the values are stored in the slot
#' \code{deathProbs}, and \code{\link{deathProbabilities}} and
#' \code{\link{periodDeathProbabilities}} return them (including loading and
#' modification). The values are, however, not restricted to \eqn{[0, 1]}, but to
#' the range given in the slot \code{range} (by default no restriction, see
#' \code{\link{valueRange}}).
#'
#' @examples
#' # Average age of the widow for a deceased aged 60 to 62
#' widowAge = mortalityTable.ageValues(name = "Age of the widow", ages = 60:62,
#'     deathProbs = c(57, 58, 59), range = c(0, 120))
#' deathProbabilities(widowAge, YOB = 1960)
#'
#' @export mortalityTable.ageValues
#' @exportClass mortalityTable.ageValues
mortalityTable.ageValues = setClass(
    "mortalityTable.ageValues",
    prototype = list(
        range = c(-Inf, Inf)
    ),
    contains = "mortalityTable.period"
)
