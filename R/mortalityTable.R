#' Provide life table classes for life insurance purposes
#'
#' @section Language of plots:
#' The default axis labels and legend titles of the plot functions
#' (\code{\link{plotMortalityTables}}, \code{\link{plotMortalityTableComparisons}},
#' \code{\link{plotMortalityTrend}}) are translated, as are the parts of table
#' names that the package generates (e.g. ", YOB 1970" of
#' \code{\link{getCohortTable}}, ", Period 2020" of \code{\link{getPeriodTable}}
#' or " scaled" of \code{\link{mT.scaleProbs}}) when they are shown in a plot.
#' The stored table name (slot \code{name}) always stays English. Labels and
#' names given by the user are never translated.
#'
#' The output language is
#' \itemize{
#'   \item the option \code{MortalityTables.lang} (a language code such as
#'         \code{"de"} or \code{"en"}), if it is set, e.g. to produce German
#'         charts in an English R session. It needs R >= 4.2.0; older versions
#'         use the session language.
#'   \item otherwise the language in which R prints its messages (see
#'         \code{\link[base]{Sys.setLanguage}}).
#' }
#' Errors, warnings and notices always use R's message language. A plot keeps
#' the language in which it was created, even if it is printed after the option
#' has changed. Currently, the package provides English and German texts.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' # Create the same chart in German and in English
#' for (lang in c("de", "en")) {
#'     old = options(MortalityTables.lang = lang)
#'     print(plot(AVOe2005R.male, getCohortTable(AVOe2005R.male, YOB = 1970)))
#'     options(old)
#' }
#'
#' @import methods
#' @import ggplot2
#'
"_PACKAGE"


#' Class mortalityTable
#'
#' Class \code{mortalityTable} is the (virtual) base class for all mortality
#' tables. It contains the name and some general values applying to all
#' types of tables, but does not contain any data itself. Use a child class
#' to create actual mortality tables.
#'
#' @slot name     The human-readable name of the mortality table
#' @slot baseYear The base year of the mortality table (e.g. for tables with trend projection)
#' @slot modification A function that will be called with the final death probabilities
#'        to give the user a way to modify the final probabilities
#' @slot loading  Additional security loading on the resulting table (single numeric
#'        value, e.g. 0.05 adds 5\% security margin to the probabilities)
#' @slot data Placeholder list to make it possible to store any kind of data
#'        associated with the object inside the object (e.g. the underlying
#'        data used to derive the death probabilities, parameters for adjustment, etc.)
#'
#' @export mortalityTable
#' @exportClass mortalityTable
mortalityTable = setClass(
    "mortalityTable",
    slots = list(
        name = "character",
        baseYear = "numeric",
        loading = "numeric",
        modification = "function",
        data = "list"
    ),
    prototype = list(
        name = "Actuarial Mortality Table",
        baseYear = 0,
        loading = 0,
        modification = identity,
        data = list()
    ),
    contains = "VIRTUAL"
)
