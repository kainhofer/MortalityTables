#' @include mortalityTable.R
NULL

#' Range of the valid values of a table
#'
#' Death probabilities lie in \eqn{[0, 1]}, so this is the range of all tables by
#' default. Tables based on \code{\linkS4class{mortalityTable.period}} store their
#' range in the slot \code{range}. Tables whose values are not probabilities (e.g.
#' the age of the widow(er) in a pension table) use
#' \code{\linkS4class{mortalityTable.ageValues}}, which has no restriction by
#' default.
#'
#' The range is used in two places:
#' \itemize{
#'   \item The validity check of a table requires its base values (slot
#'         \code{deathProbs}) to lie in the range (\code{NA} is allowed).
#'   \item \code{\link{deathProbabilities}} and \code{\link{periodDeathProbabilities}}
#'         cap their results to the range. A loading, a negative or backward
#'         projected trend or a modification can move a probability outside
#'         \eqn{[0, 1]} (e.g. a loading of 10\% on a probability of 1). These
#'         values are set to the bound without a warning.
#' }
#'
#' Extension packages can define a method for their own table classes.
#'
#' @param object A life table object (instance of a \code{mortalityTable} class)
#' @return A vector with the lower and the upper bound of the valid values
#'
#' @examples
#' valueRange(mortalityTable.period(ages = 0:2, deathProbs = c(0.1, 0.5, 1)))
#' valueRange(mortalityTable.ageValues(ages = 60:61, deathProbs = c(57, 58), range = c(0, 120)))
#' # A loading cannot push a probability above 1:
#' loaded = setLoading(mortalityTable.period(ages = 0:2, deathProbs = c(0.1, 0.5, 1)), 0.1)
#' deathProbabilities(loaded)
#'
#' @exportMethod valueRange
setGeneric("valueRange", function(object) standardGeneric("valueRange"))

#' @describeIn valueRange Death probabilities lie in \eqn{[0, 1]}
setMethod("valueRange", "mortalityTable", function(object) c(0, 1))

# Cap the values to the given range (NA values stay NA, names are kept)
capToRange = function(values, range) {
    pmin(pmax(values, range[1]), range[2])
}

# Validity check: all non-missing values must lie in the range of the table.
# Returns an error message or NULL.
checkValueRange = function(object, values, ages) {
    range = valueRange(object)
    if (length(range) != 2 || anyNA(range)) {
        # An invalid range is reported by the validity check of the class
        return(NULL)
    }
    outside = !is.na(values) & (values < range[1] | values > range[2])
    if (!any(outside)) {
        return(NULL)
    }
    if (length(values) == length(ages)) {
        gettextf("deathProbs has values outside the valid range [%g, %g] at the age(s) %s",
                 range[1], range[2], paste(unique(ages[outside]), collapse = ", "))
    } else {
        gettextf("deathProbs has values outside the valid range [%g, %g]", range[1], range[2])
    }
}
