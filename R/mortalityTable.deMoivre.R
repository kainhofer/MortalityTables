#' @include mortalityTable.period.R
NULL

#' Class mortalityTable.deMoivre - Mortality table with de Moivre's law
#'
#' A period life table with maximum age omega and the time of death uniformly
#' distributed on the interval [0, omega], i.e.
#' \eqn{q_x = 1 / (\omega - x)}. The table is closed at \code{omega}
#' (\eqn{q_\omega = 1}). The only required slot is the maximum
#' age \code{omega}, all probabilities are calculated from it.
#' Optionally, a name and loading can be passed (inherited from
#' \code{\link{mortalityTable}}).
#'
#' @slot omega      Maximum age (default: 100)
#'
#' @examples
#' mm = mortalityTable.deMoivre(100)
#' plot(mm,
#'      mortalityTable.deMoivre(90),
#'      mortalityTable.deMoivre(50))
#'
#' @export mortalityTable.deMoivre
#' @exportClass mortalityTable.deMoivre
mortalityTable.deMoivre = setClass(
    "mortalityTable.deMoivre",
    slots = list(
        omega = "numeric"
    ),
    prototype = list(
        omega = 100
    ),
    contains = "mortalityTable.period"
)

setMethod("initialize", "mortalityTable.deMoivre", function(.Object, omega = 100, name = NULL, ...) {
    generateName = missing(name) || is.null(name)
    if (generateName) {
        name = paste("de Moivre mortality, omega=", omega)
    }
    .Object = callNextMethod(.Object, omega = omega, name = name, ages = 0:omega, deathProbs = c(1 / (omega - 0:(omega - 1)), 1), ...)
    if (generateName) {
        # The generated name is translated in plots (see tableLabel())
        .Object = addNamePart(.Object, NULL, "deMoivre", omega, sep = "", text = name)
    }
    .Object
})




