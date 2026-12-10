#' @include mortalityTable.R periodDeathProbabilities.R
NULL

setClassUnion("mortalityTable(s)", c("mortalityTable", "list"))
#' Class mortalityTable.jointLives - Life table for multiple joint lives
#'
#' A cohort life table obtained by calculating joint death probabilities for
#' multiple lives, each possibly using a different mortality table.
#'
#' @slot table The \code{mortalityTable} object for all lives (vector if different tables should be used for the different persons)
#'
#' @examples
#' mortalityTables.load("Germany_Census")
#' table.JL = mortalityTable.jointLives(
#'     name = "ADSt 24/26 auf verbundene Leben",
#'     table = mort.DE.census.1924.26.male
#' )
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(1, 5, -5, 16))
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(0))
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(1, 5, 16))
#'
#' @export mortalityTable.jointLives
#' @exportClass mortalityTable.jointLives
mortalityTable.jointLives = setClass(
    "mortalityTable.jointLives",
    slots = list(
        table = "mortalityTable(s)"
    ),
    contains = "mortalityTable"
)


pad0 = function(v, l, value=0) {
    if (l >= length(v)) {
        c(v, rep(value, l - length(v)))
    } else {
        v[0:l]
    }
}
padLast = function(v, l) {
    pad0(v, l, utils::tail(v, n = 1))
}

#' Return a matrix of the persons' individual death probabilities of a joint-life
#' table (instance of \code{\link{mortalityTable.jointLives}})
#'
#' The matrix has one row per age of the first person (by default all ages of
#' the first table) and one column per person. Row \code{x} contains the death
#' probability of each person at the age they have when the first person is
#' aged \code{x}. Ages above the last age of a person's table use the last
#' value of that table (which for life tables should be q_x=1 anyway), negative
#' ages (the person is not yet born) have probability 0, and other ages not
#' covered by a table give \code{NA}.
#'
#' Age differences are always relative to the first life, and a positive
#' difference means that the other life is older: \code{ageDifferences[i]} is the
#' age of life \code{i+1} minus the age of the first life, so its birth year is
#' \code{YOB[1] - ageDifferences[i]}.
#'
#' @param tables List of life table objects (object inherited from
#'               \code{\link{mortalityTable}}). If there are fewer tables than
#'               persons, the last table is used for the remaining persons.
#' @param YOB The birth year of the first person, or the vector of birth years
#'            of all persons (then \code{ageDifferences} can be omitted). Only
#'            needed for tables that depend on the birth year; if \code{NULL},
#'            the default birth year of \code{\link{deathProbabilities}} (1975)
#'            is used for the first person.
#' @param ageDifferences The age differences of the other persons relative to
#'            the first person (positive: the other person is older). Without
#'            age differences or a \code{YOB} vector, there is only one person.
#' @param ages The ages of the first person (rows of the result). Default: all
#'            ages of the first table.
#'
#' @examples
#' mortalityTables.load("Germany_Census")
#' deathProbabilitiesIndividual(list(mort.DE.census.1924.26.male), 1977, c(0, 0))
#' deathProbabilitiesIndividual(list(mort.DE.census.1924.26.male), 1977, c(0, -5, 13))
#' # The same four lives, given by their birth years
#' deathProbabilitiesIndividual(list(mort.DE.census.1924.26.male), c(1977, 1977, 1982, 1964))
#'
#' @export deathProbabilitiesIndividual
deathProbabilitiesIndividual = function(tables, YOB = NULL, ageDifferences = NULL, ages = NULL) {
    if (is.null(YOB)) {
        YOB = 1975  # the default birth year of deathProbabilities()
    }
    lives = normalizeJointAges(YOB = YOB, ageDifferences = ageDifferences)
    tables = jointLivesTables(tables, length(lives$YOB))
    if (is.null(ages)) {
        ages = ages(tables[[1]])
    }
    qx = mapply(
        function(table, yob, difference) {
            lifeAges = ages + difference
            # Ages above the end of the table use its last value, negative ages
            # (person not yet born) have q = 0. YOB must be passed by name,
            # otherwise it ends up in the generic's ... argument
            q = deathProbabilities(table, YOB = yob, ages = pmin(lifeAges, getOmega(table)))
            q[lifeAges < 0] = 0
            q
        },
        tables, lives$YOB, c(0, lives$ageDifferences), SIMPLIFY = FALSE)
    # cbind keeps a matrix even for a single age or a single life
    do.call(cbind, qx)
}

#' Return a matrix of the persons' individual period death probabilities of a
#' joint-life table (instance of \code{\link{mortalityTable.jointLives}})
#'
#' The matrix is built like the one of \code{\link{deathProbabilitiesIndividual}},
#' but from the period death probabilities of the observation year.
#'
#' @param tables List of life table objects (object inherited from
#'               \code{\link{mortalityTable}}). If there are fewer tables than
#'               persons, the last table is used for the remaining persons.
#' @param period The observation period
#' @param ageDifferences The age differences of the other persons relative to
#'            the first person (positive: the other person is older). Without
#'            age differences, there is only one person.
#' @param ages The ages of the first person (rows of the result). Default: all
#'            ages of the first table.
#'
#' @examples
#' mortalityTables.load("Germany_Census")
#' periodDeathProbabilitiesIndividual(list(mort.DE.census.1924.26.male), 1977, c(0, 0))
#' periodDeathProbabilitiesIndividual(list(mort.DE.census.1924.26.male), 1977, c(0, -5, 13))
#'
#' @export periodDeathProbabilitiesIndividual
periodDeathProbabilitiesIndividual = function(tables, period, ageDifferences = NULL, ages = NULL) {
    ageDifferences = c(0, ageDifferences)
    tables = jointLivesTables(tables, length(ageDifferences))
    if (is.null(ages)) {
        ages = ages(tables[[1]])
    }
    qx = mapply(
        function(table, difference) {
            lifeAges = ages + difference
            # Ages above the end of the table use its last value, negative ages
            # (person not yet born) have q = 0
            q = periodDeathProbabilities(table, Period = period, ages = pmin(lifeAges, getOmega(table)))
            q[lifeAges < 0] = 0
            q
        },
        tables, ageDifferences, SIMPLIFY = FALSE)
    do.call(cbind, qx)
}

# Return the list of tables for n joint lives: the last table is used for all
# remaining lives. More tables than lives means that the age information is
# incomplete.
jointLivesTables = function(tables, n) {
    tables = c(tables)
    if (length(tables) > n) {
        stop("The joint-life table has ", length(tables), " tables, but age information ",
             "was given for only ", n, if (n == 1) " life" else " lives",
             ". Please provide ageDifferences, agesJoint or a vector of birth ",
             "years (YOB) for all lives.")
    }
    padLast(tables, n)
}

#' @describeIn ages Return the defined ages of the joint lives mortality table (returns the ages of the first table used for joint lives)
setMethod("ages", "mortalityTable.jointLives",
          function(object, ...) {
              ages(c(object@table)[[1]], ...);
          })

#' @describeIn baseTable Return the base table of the joint lives mortality table (returns the base table of the first table used for joint lives)
setMethod("baseTable", "mortalityTable.jointLives",
          function(object,  ...) {
              baseTable(c(object@table)[[1]], ...)
          })

#' @describeIn baseYear Return the base year of the life table
setMethod("baseYear", "mortalityTable.jointLives",
          function(object,  ...) {
              baseYear(c(object@table)[[1]], ...)
          })

# Determine the birth years (if YOB is given) and the age differences of all
# joint lives from the different ways of specifying them. They are evaluated in
# this order:
#   * YOB vector: birth years of all lives
#   * ageDifferences: age differences of the other lives to the first life
#   * agesJoint: attained ages of all lives (only their differences are used)
#   * none of these: a single life
# Convention: age differences are relative to the first life, positive means
# the other life is older, i.e. YOB[i] = YOB[1] - ageDifferences[i - 1].
# A scalar YOB is the birth year of the first life, NULL means no birth years.
normalizeJointAges = function(YOB = NULL, ageDifferences = NULL, agesJoint = NULL) {
    if (length(YOB) > 1) {
        ageDifferences = YOB[1] - YOB[-1]
    } else if (is.null(ageDifferences)) {
        ageDifferences = if (length(agesJoint) > 1) agesJoint[-1] - agesJoint[1] else numeric(0)
    }
    if (length(YOB) == 1) {
        YOB = YOB - c(0, ageDifferences)
    }
    list(YOB = YOB, ageDifferences = ageDifferences)
}


#' @describeIn deathProbabilities
#'   Return the (cohort) death probabilities of the life table given the birth year (if needed)
#'
#' @details
#' The ages and years of birth of the joint lives can be given in multiple
#' arguments. They are evaluated in the following order:
#' \itemize{
#'   \item \code{YOB}: vector of birth years for all joint lives
#'   \item \code{ageDifferences}: age differences of the other lives relative to the first life
#'   \item \code{agesJoint}: attained ages of all joint lives (only their differences are used)
#'   \item none of these: a single life
#' }
#' A scalar \code{YOB} is the birth year of the first life. It is only needed
#' for tables whose death probabilities depend on the birth year (e.g. tables
#' with a trend); it defaults to 1975 like for all other tables. Period tables
#' therefore only need \code{ageDifferences} or \code{agesJoint}.
#'
#' @param ages The vector of desired ages in the return value. This refers to the
#'             age of the first person in the joint-life status. The ages of the
#'             other persons will follow the given ageDifferences or YOB or age
#'             vectors
#' @param agesJoint The vector of attained ages of all joint lives (only the age
#'                  differences between the lives are used)
#' @param ageDifferences A vector of age differences of the other joint lives
#'             relative to the first person (positive: the other person is
#'             older, i.e. born \code{ageDifferences} years before the first person)
#' @param YOB The vector of birth-years, or the birth-year of the first person.
#'
#' @examples
#' mortalityTables.load("Germany_Census")
#' table.JL = mortalityTable.jointLives(
#'     name = "ADSt 24/26 auf verbundene Leben",
#'     table = mort.DE.census.1924.26.male
#' )
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(1, 5, -5, 16))
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(0))
#' deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(1, 5, 16))
#' # The census table is a period table, so the birth year is not needed:
#' deathProbabilities(table.JL, agesJoint = c(65, 62), ages = 60:70)
#'
setMethod("deathProbabilities", "mortalityTable.jointLives",
          function(object,  ..., agesJoint = NULL, ageDifferences = NULL, ages = NULL, YOB = 1975) {
              lives = normalizeJointAges(YOB = YOB, ageDifferences = ageDifferences, agesJoint = agesJoint)
              # Calculate all ages of the first life, so that the modification
              # gets the full age vector; select the requested ages at the end
              qxMatrix = deathProbabilitiesIndividual(object@table, YOB = lives$YOB, ageDifferences = lives$ageDifferences)

              # First death probabilities are characterized as p_x1x2x3.. = \prod p_xi, i.e.
              # q_x1x2x3... = 1 - \prod (1 - p_xi)
              qx = 1 - apply(1 - qxMatrix, 1, prod)
              qx = qx * (1 + object@loading)
              fillAges(object@modification(qx), givenAges = ages(object), neededAges = ages)
          })

#' @describeIn getOmega Return the maximum age of the joint lives mortality table (returns the maximum age of the first table used for joint lives, as the ages of the joint lives are not known to the function)
setMethod("getOmega", "mortalityTable.jointLives",
          function(object) {
              getOmega(c(object@table)[[1]])
          })


#' @describeIn periodDeathProbabilities
#' Return the (period) death probabilities of the joint lives mortality table for a given observation year
#'
#' @details
#' The age differences of the joint lives are given either by
#' \code{ageDifferences} (relative to the first life) or by \code{agesJoint}
#' (attained ages of all lives, only their differences are used). Without
#' either, the table describes a single life. No birth years are needed.
#' \code{ages} selects the ages of the first life in the result.
#'
#' @param ageDifferences A vector of age differences of the other joint lives
#'             relative to the first person (positive: the other person is older)
#' @param agesJoint The vector of attained ages of all joint lives (only the age
#'                  differences between the lives are used)
#'
#' @examples
#' mortalityTables.load("Germany_Census")
#' table.JL = mortalityTable.jointLives(
#'     name = "ADSt 24/26 auf verbundene Leben",
#'     table = mort.DE.census.1924.26.male
#' )
#' periodDeathProbabilities(table.JL, Period = 2017, ageDifferences = c(1, 5, -5, 16))
#' periodDeathProbabilities(table.JL, Period = 2017, ageDifferences = c(0))
#' periodDeathProbabilities(table.JL, Period = 2017, ageDifferences = c(1, 5, 16))
#' periodDeathProbabilities(table.JL, Period = 2017, agesJoint = c(65, 62), ages = 60:70)
#'

setMethod("periodDeathProbabilities", "mortalityTable.jointLives",
          function(object,  ..., agesJoint = NULL, ageDifferences = NULL, ages = NULL, Period = 1975) {
              lives = normalizeJointAges(ageDifferences = ageDifferences, agesJoint = agesJoint)
              qxMatrix = periodDeathProbabilitiesIndividual(object@table, period = Period, ageDifferences = lives$ageDifferences)
              # First death probabilities are characterized as p_x1x2x3.. = \prod p_xi, i.e.
              # q_x1x2x3... = 1 - \prod (1 - p_xi)
              qx = 1 - apply(1 - qxMatrix, 1, prod)
              qx = qx * (1 + object@loading)
              fillAges(object@modification(qx), givenAges = ages(object), neededAges = ages)
          })


# Examples
if (FALSE) {
    mortalityTables.load("Germany_Census")
    table.JL = mortalityTable.jointLives(
        name = "ADSt 24/26 auf verbundene Leben",
        table = mort.DE.census.1924.26.male
    )
    deathProbabilities(table.JL, YOB = 1977, ageDifferences = c(1, 5, -5, 16))
    deathProbabilities(table.JL, ageDifferences = c(0))
    deathProbabilities(table.JL, ageDifferences = c(1, 5, 16))

}
