#' @include mortalityTable.period.R
NULL

#' Class mortalityTable.MakehamGompertz - Mortality table with Makeham-Gompertz's law
#'
#' A period life table following Makeham and Gompertz's law of a force of mortality
#' \eqn{\mu} increasing exponentially with age \eqn{x} (\eqn{\mu_{x+t} = A + B c^{(x+t)}}).
#' The only required slots are the parameters \eqn{A}, \eqn{B} and \eqn{c}, all probabilities
#' are calculated from them. Optionally, a name and loading can be passed
#' (inherited from \code{\link{mortalityTable}}).
#'
#' The parameters define the force of mortality \eqn{\mu} (not the annual
#' death probability). The table stores the annual death probabilities
#' \eqn{q_x = 1 - \exp(-\int_0^1 \mu_{x+t} dt) = 1 - \exp(-A - B c^x (c - 1) / \log(c))}
#' (\eqn{1 - \exp(-A - B)} for \eqn{c = 1}) for the ages 0 to \code{omega}.
#' The table is not closed at \code{omega} (\eqn{q_\omega < 1}, unlike
#' \code{\link{mortalityTable.deMoivre}}); older ages are undefined (\code{NA}).
#' With \eqn{A = 0} the table follows Gompertz's law. The default parameters
#' (\eqn{B = 1}, \eqn{c = 1}) give a constant force of mortality 1 and are
#' only a placeholder.
#'
#' @slot A          Parameter A of the Makeham-Gompertz distribution (default: 0)
#' @slot B          Parameter B of the Makeham-Gompertz distribution (default: 1)
#' @slot c          Parameter c of the Makeham-Gompertz distribution (default: 1)
#' @slot omega      Maximum age (default: 120)
#'
#' @examples
#' # A Gompertz mortality, roughtly approximating the Austrian annuitants 2017
#' gmp = mortalityTable.MakehamGompertz(A = 0, B = 0.00001, c = 1.11)
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' plot(gmp, AVOe2005R.male, Period=2017)
#'
#' # A Makeham-Gompertz mortality, approximating the Austrian annuitants 2017
#' mg = mortalityTable.MakehamGompertz(A = 0.0002, B = 0.00001, c = 1.11)
#' plot(mg, gmp, AVOe2005R.male, Period=2017)
#'
#' @export mortalityTable.MakehamGompertz
#' @exportClass mortalityTable.MakehamGompertz
mortalityTable.MakehamGompertz = setClass(
    "mortalityTable.MakehamGompertz",
    slots = list(
        A = "numeric",
        B = "numeric",
        c = "numeric",
        omega = "numeric"
    ),
    prototype = list(
        A = 0,
        B = 1,
        c = 1,
        omega = 120
    ),
    contains = "mortalityTable.period"
)

setMethod("initialize", "mortalityTable.MakehamGompertz", function(.Object, A = 0, B = 1, c = 1, omega = 120, name = NULL, ...) {
    generateName = missing(name) || is.null(name)
    if (generateName) {
        # The key and values of the generated name, to translate it in plots
        # (see tableLabel())
        if (A == 0) {
            name = paste("Gompertz mortality, B=", B, ", c=", c, collapse = "")
            nameKey = "Gompertz"
            nameValue = c(B, c)
        } else if (B == 0 || c == 1) {
            name = paste("Exponential mortality, mu=", A + B * c, collapse = "")
            nameKey = "exponential"
            nameValue = A + B * c
        } else {
            name = paste("Makeham-Gompertz mortality, A=", A, ", B=", B, ", c=", c, collapse = "")
            nameKey = "MakehamGompertz"
            nameValue = c(A, B, c)
        }
    }
    ages = 0:omega
    if (c == 1) {
        # Constant force of mortality mu = A + B for all ages
        deathProbs = rep(1 - exp(-(A + B)), length(ages))
    } else if (B == 0) {
        # Constant force of mortality mu = A for all ages
        deathProbs = rep(1 - exp(-A), length(ages))
    } else {
        deathProbs = 1 - exp(-A) * exp(B/log(c) * (c^ages - c^(ages + 1)))
    }
    .Object = callNextMethod(.Object, A = A, B = B, c = c, omega = omega, name = name, ages = ages, deathProbs = deathProbs, ...)
    if (generateName) {
        .Object = addNamePart(.Object, NULL, nameKey, nameValue, sep = "", text = name)
    }
    .Object
})

