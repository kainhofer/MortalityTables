#' @include mortalityTable.period.R
NULL

#' Class mortalityTable.Weibull - Mortality table with Weibull's law
#'
#' A period life table following Weibull's law of a force of mortality
#' \eqn{\mu} increasing as a power of the age: \deqn{\mu_{x+t} = k * (x+t)^n}
#' The only required slots are the parameters \eqn{k>0} and \eqn{n>0}, all probabilities
#' are calculated from them. Optionally, a name and loading can be passed
#' (inherited from \code{\link{mortalityTable}}).
#'
#' The parameters define the force of mortality \eqn{\mu} (not the annual
#' death probability). The table stores the annual death probabilities
#' \eqn{q_x = 1 - \exp(-\int_0^1 \mu_{x+t} dt) = 1 - \exp(-k/(n+1) ((x+1)^{n+1} - x^{n+1}))}
#' for the ages 0 to \code{omega}. The table is not closed at \code{omega}
#' (\eqn{q_\omega < 1}, unlike \code{\link{mortalityTable.deMoivre}}); older ages are
#' undefined (\code{NA}).
#'
#' @slot k          Parameter k of the Weibull distribution (default: 1)
#' @slot n          Parameter n of the Weibull distribution (default: 1)
#' @slot omega      Maximum age (default: 120)
#'
#' @examples
#' # A Weibull mortality
#' wbl = mortalityTable.Weibull(k = 0.0000000001, n = 4.8)
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' plot(wbl, AVOe2005R.male, Period=2017, ylim = c(0.00005, 1))
#'
#' @export mortalityTable.Weibull
#' @exportClass mortalityTable.Weibull
mortalityTable.Weibull = setClass(
    "mortalityTable.Weibull",
    slots = list(
        k = "numeric",
        n = "numeric",
        omega = "numeric"
    ),
    prototype = list(
        k = 1,
        n = 1,
        omega = 120
    ),
    contains = "mortalityTable.period"
)

setMethod("initialize", "mortalityTable.Weibull", function(.Object, k = 1, n = 1, omega = 120, name = NULL, ...) {
    generateName = missing(name) || is.null(name)
    if (generateName) {
        name = paste("Weibull mortality, k=", k, ", n=", n, collapse = "")
    }
    ages = 0:omega
    deathProbs = 1 - exp(-k / (n + 1) * ((ages + 1)^(n + 1) - ages^(n + 1)))
    .Object = callNextMethod(.Object, k = k, n = n, omega = omega, name = name, ages = ages, deathProbs = deathProbs, ...)
    if (generateName) {
        # The generated name is translated in plots (see tableLabel())
        .Object = addNamePart(.Object, NULL, "Weibull", c(k, n), sep = "", text = name)
    }
    .Object
})

