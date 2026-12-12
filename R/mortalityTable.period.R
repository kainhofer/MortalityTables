#' @include mortalityTable.R valueRange.R
NULL

setClassUnion("numericOrNULL", c("numeric", "NULL"))


#' Class mortalityTable.period - Period life tables
#'
#' A period life table, giving death probabilities for each age, up to
#' maximum age \code{omega}. The \code{baseYear} slot can be used to hold
#' information about the period.
#'
#' @slot ages       The ages corresponding to the entries of the deathProbs
#' @slot deathProbs The one-year death probabilities for the ages
#' @slot exposures  (Optional) exposured used to determine death probabilities
#'                  (can be used as weights for smoothing, for variances, etc.)
#' @slot range      The lower and upper bound of the valid values (see
#'                  \code{\link{valueRange}}), \code{c(0, 1)} for death
#'                  probabilities. Tables of other values (e.g. the age of the
#'                  widow(er) in a pension table) should use
#'                  \code{\linkS4class{mortalityTable.ageValues}}.
#'
#' @examples
#' linTable = mortalityTable.period(name="linear mortality", ages = 0:50, deathProbs = 0:50/50)
#' constTable = mortalityTable.period(name="const. mortality", ages = 0:50,
#'                                    deathProbs = c(rep(0.1, 50), 1))
#' plot(linTable, constTable, title="Comparison of linear and constant death probabilities")
#'
#' # A sample observation table with exposures and raw probabilities
#' obsTable = mortalityTable.period(
#'     name = "trivial observed table",
#'     ages = 0:15,
#'     deathProbs = c(
#'         0.0072, 0.00212, 0.00081, 0.0005, 0.0013,
#'         0.001, 0.00122, 0.00142, 0.007, 0.0043,
#'         0.0058, 0.0067, 0.0082, 0.0091, 0.0075, 0.01),
#'     exposures = c(
#'         150, 222, 350, 362, 542,
#'         682, 1022, 1053, 1103, 1037,
#'         968, 736, 822, 701, 653, 438))
#' plot(obsTable, title = "Observed death probabilities")
#'
#' @export mortalityTable.period
#' @exportClass mortalityTable.period
mortalityTable.period = setClass(
    "mortalityTable.period",
    slots = list(
        ages = "numeric",
        deathProbs = "numeric",
        exposures = "numericOrNULL",
        range = "numeric"
    ),
    prototype = list(
        ages = eval(0:120),
        deathProbs = rep(1,121),
        exposures = NULL,
        range = c(0, 1)
    ),
    contains = "mortalityTable"
)

#' @describeIn valueRange The range given in the slot \code{range} (death
#'             probabilities: \code{c(0, 1)})
setMethod("valueRange", "mortalityTable.period", function(object) {
    # Tables saved with an older package version have no range slot
    if (.hasSlot(object, "range")) object@range else c(0, 1)
})

# Structural checks, also used by all derived classes. The values of deathProbs
# must lie in the valid range of the table (slot range: death probabilities in
# [0, 1], other ranges for mortalityTable.ageValues). NA values are allowed
# (e.g. the mortalityTable.NA sentinel or missing observations).
# The range is a slot (not only a method of a subclass), because validObject()
# calls this function with the object coerced to mortalityTable.period, so a
# method for a subclass would not be used here.
setValidity("mortalityTable.period", function(object) {
    errors = character()
    if (length(object@deathProbs) != length(object@ages)) {
        errors = c(errors, gettextf("deathProbs has %d values, but the table has %d ages",
                                   length(object@deathProbs), length(object@ages)))
    }
    if (anyDuplicated(object@ages)) {
        errors = c(errors, gettext("ages must be unique"))
    }
    if (!is.null(object@exposures) && length(object@exposures) != length(object@ages)) {
        errors = c(errors, gettextf("exposures has %d values, but the table has %d ages",
                                   length(object@exposures), length(object@ages)))
    }
    if (length(object@range) != 2 || anyNA(object@range) || object@range[1] > object@range[2]) {
        errors = c(errors, gettext("range must consist of a lower and an upper bound"))
    } else {
        errors = c(errors, checkValueRange(object, object@deathProbs, object@ages))
    }
    if (length(errors) == 0) TRUE else errors
})

#' Generate a mortality table with all probabilities set to zero.
#'
#' Useful e.g. for a transition that does not occur in a pension table.
#'
#' @param name The name of the table
#' @param ages The ages of the table
#'
#' @examples
#' periodDeathProbabilities(mortalityTable.zeroes(ages = 60:65), Period = 2020)
#'
#' @export
mortalityTable.zeroes = function(name = "Zero mortality table", ages = 0:99) {
    mortalityTable.period(name = name, ages = ages, deathProbs = ages * 0)
}

#' Generate a (deterministic) mortality table with only one probability set to 1 (for the given age)
#'
#' The probability is 1 at age \code{transitionAge} and 0 at all other ages.
#' Useful e.g. as the retirement probability of a pension table, where
#' everyone still active retires at the same age.
#'
#' @param transitionAge The age where the deterministic transition occurs
#' @param name The name of the table
#' @param ages The ages of the table
#'
#' @examples
#' periodDeathProbabilities(mortalityTable.once(63, ages = 60:65), Period = 2020)
#'
#' @export
mortalityTable.once = function(transitionAge, name = "Deterministic mortality table", ages = 0:99) {
    mortalityTable.period(
        name = name,
        ages = ages,
        deathProbs = sapply(ages, function(x) { if (x == transitionAge) 1 else 0})
    )
}

#' Generate a (deterministic) mortality table with all probabilities starting at a given age set to 1
#'
#' The probability is 0 below age \code{transitionAge} and 1 from that age on.
#'
#' @param transitionAge The age where the deterministic transition occurs
#' @param name The name of the table
#' @param ages The ages of the table
#'
#' @examples
#' periodDeathProbabilities(mortalityTable.onceAndFuture(63, ages = 60:65), Period = 2020)
#'
#' @export
mortalityTable.onceAndFuture = function(transitionAge, name = "Deterministic mortality table", ages = 0:99) {
    mortalityTable.period(
        name = name,
        ages = ages,
        deathProbs = sapply(ages, function(x) { if (x >= transitionAge) 1 else 0})
    )
}


#' Empty mortality table indicating NA
#'
#' A placeholder for a missing table, e.g. to create an array of tables before
#' the individual tables are assigned, or for a dimension (sex, collar, ...)
#' without a published table. All its probabilities are \code{NA}.
#'
#' @docType data
#' @format An object of class \code{mortalityTable.period} of length 1.
#' @keywords datasets
#'
#' @examples
#' tables = array(data = c(mortalityTable.NA), dim = 2,
#'                dimnames = list(sex = c("m", "w")))
#' tables[["m"]] = mortalityTable.deMoivre(100)
#' # No table for women yet:
#' periodDeathProbabilities(tables[["w"]], Period = 2020)
#'
#' @export
mortalityTable.NA = mortalityTable.period(name = NA_character_, ages = NA_integer_, deathProbs = NA_real_)
