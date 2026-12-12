#' @include mortalityTable.R mortalityTable.trendProjection.R mortalityTable.improvementFactors.R mortalityTable.mixed.R mortalityTable.jointLives.R pensionTable.R
NULL


fitExtrapolationLaw = function(data, ages, data.ages = ages, Dx = NULL, Ex = NULL, qx = NULL, method = "LF2", law = "HP", fit = 75:99, extrapolate = 80:120, fadeIn = 80:90, fadeOut = NULL, verbose = FALSE) {
    # Add the extrapolate ages to the needed ages
    neededAges = union(ages, extrapolate)
    # constrain the fit and fade-in range to given ages
    fit = intersect(ages, fit)
    if (!is.null(fadeIn))
        fadeIn = intersect(ages, fadeIn)
    if (!is.null(fadeOut))
        fadeOut = intersect(ages, fadeOut)

    # Hohe Alter: Fitte Heligman-Pollard im Bereich 75-99
    fitLaw = MortalityLaws::MortalityLaw(
        x = data.ages, Dx = Dx, Ex = Ex, qx = qx,
        law = law, opt.method = method,
        fit.this.x = fit)
    # summary(fitAP.m.75.99)
    # plot(fitAP.m.75.99)
    qPredict = predict(fitLaw, extrapolate)

    weights = rep(0, length(neededAges))
    names(weights) = neededAges
    if (!is.null(fadeIn)) {
        weights[neededAges < min(fadeIn)] = 0
        fadeInLen = length(fadeIn);
        weights[match(fadeIn, neededAges)] = (0:(fadeInLen - 1)) / (fadeInLen - 1)
        weights[neededAges > max(fadeIn)] = 1
    } else if (!is.null(fadeOut)) {
        weights[neededAges < min(fadeOut)] = 1
        fadeOutLen = length(fadeOut);
        weights[match(fadeOut, neededAges)] = ((fadeOutLen - 1):0) / (fadeOutLen - 1)
        weights[neededAges > max(fadeOut)] = 0
    }

    probs = fillAges(qPredict, givenAges = extrapolate, neededAges = neededAges, fill = 0) * weights +
        fillAges(data, givenAges = ages, neededAges = neededAges, fill = 0) * (1 - weights)

    if (verbose) {
        list(probs = probs, law = fitLaw, weights = weights)
    } else {
        probs
    }
}




#' Fit an exponential function to the data at a given position and extrapolate
#'
#' Fit an exponential function \eqn{f(x) = f_0 \exp(-A (x - idx))} with the value
#' \eqn{f_0} at position \code{idx} and the slope towards its neighbour (the
#' previous value for \code{up = TRUE}, the next value otherwise), and replace all
#' values after (\code{up = TRUE}) or before (\code{up = FALSE}) position
#' \code{idx} by this function.
#'
#' If the values decrease in absolute value in the direction of the
#' extrapolation, the extrapolated values decay exponentially towards 0 (also
#' for negative values, e.g. negative trends); if they increase, the
#' extrapolation grows exponentially. Constant values (including 0) are
#' extrapolated as a constant. If there is nothing to extrapolate (\code{idx} is the last position
#' for \code{up = TRUE} or the first for \code{up = FALSE}), the data are returned
#' unchanged.
#'
#' @param data A numeric vector to which an exponential function should be fit
#' @param idx Index (position in \code{data}) of the anchor of the fit
#' @param up Whether to extrapolate after (\code{TRUE}) or before (\code{FALSE}) the anchor
#' @param verbose Whether to also return the parameters of the fit
#'
#' @return The extrapolated vector. With \code{verbose = TRUE}, a list with the
#'         extrapolated vector (\code{data}), the decay rate \code{A}, the
#'         position \code{x0} where the function equals 1 (\eqn{f(x) = \exp(-A (x - x_0))},
#'         \code{NA} if it does not exist) and \code{idx}.
#'
#' @examples
#' # Extrapolate a decreasing trend beyond position 3:
#' fitExpExtrapolation(c(0.05, 0.04, 0.03, 0, 0), idx = 3)
#' # Extrapolate towards the start of the vector:
#' fitExpExtrapolation(c(0, 0, 0.01, 0.02, 0.04), idx = 3, up = FALSE, verbose = TRUE)
#'
#' @export
fitExpExtrapolation = function(data, idx, up = TRUE, verbose = FALSE) {
    n = length(data)
    if (length(idx) != 1 || is.na(idx) || idx < 1 || idx > n) {
        stop(gettextf("idx must be a position between 1 and %d.", n), domain = NA)
    }
    # Positions replaced by the extrapolation, and the neighbour giving the slope
    if (up) {
        targets = idx + seq_len(n - idx)
        neighbour = idx - 1
    } else {
        targets = seq_len(idx - 1)
        neighbour = idx + 1
    }
    f0 = data[[idx]]
    A = NA_real_
    newdata = data
    if (length(targets) > 0) {
        if (neighbour < 1 || neighbour > n) {
            stop("The fit needs the value next to idx on the other side of the extrapolation.")
        }
        # Slope at the anchor (per position, in the direction of increasing x)
        slope = if (up) f0 - data[[neighbour]] else data[[neighbour]] - f0
        if (is.na(f0) || is.na(slope)) {
            stop("The values at idx and its neighbour must not be NA.")
        }
        if (f0 == 0 && slope != 0) {
            stop("An exponential function cannot be fitted to the value 0 with a non-zero slope.")
        }
        # Relative slope (decay rate); a value of 0 with slope 0 stays constant at 0
        A = if (f0 == 0) 0 else -slope / f0
        newdata[targets] = f0 * exp(-A * (targets - idx))
    }
    if (verbose) {
        x0 = if (isTRUE(A != 0) && f0 > 0) idx + log(f0) / A else NA_real_
        list(data = newdata, A = A, x0 = x0, idx = idx)
    } else {
        newdata
    }
}


#' Sets a new name for the given mortality table or the list/table/array of mortalityTables
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param name New name for the table.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' mT.setName(AVOe2005R.male, name = "Austrian male Annuity table 2005-R")
#'
#' @export
mT.setName = function(table, name) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.setName, name = name),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.setName, name = name))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    table@name = name
    table
}


#' Restrict/expand a mortalityTable to certain ages
#'
#' Restrict the given \code{mortalityTable} object(s) to given ages, potentially filling with NA values to ensure they cover the full desired age range
#'
#' All age-dependent parts of a table are aligned by age with the new ages: the
#' base table, exposures, loadings, trends, improvement factors (vector, or the
#' rows of a matrix), the rows of observed tables and the raw data stored by the
#' smoothing functions. Ages that the table does not cover get the value
#' \code{fill} in the base table (and 0 for trends, improvement factors,
#' loadings and exposures). For mixed, joint-life and pension tables, all
#' component tables are filled.
#'
#' For age-shift tables, the shifted ages are looked up in the filled base
#' table, so the filled values are also used where a shift reaches beyond the
#' original ages.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param neededAges The vector of ages the returned objects should cover (even if the values are 0 or NA)
#' @param fill The value to use for all ages for which the original table(s) do not have any information
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' # return a table with only ages 100-130, where ages above 120 (not defined
#' # in the original table) are filled with qx=1:
#' mT.fillAges(AVOe2005R.male, neededAges = 100:130, fill = 1)
#'
#' @exportMethod mT.fillAges
setGeneric("mT.fillAges", function(table, neededAges, fill = 0) standardGeneric("mT.fillAges"))

#' @describeIn mT.fillAges Tables without age-dependent slots cannot be filled (error)
setMethod("mT.fillAges", "mortalityTable",
          function(table, neededAges, fill = 0) {
              stop(gettextf("Tables of class %s are not supported.", sQuote(class(table)[1])), domain = NA)
          })

#' @describeIn mT.fillAges Fill the base table, exposures, loadings and raw data of a period table
setMethod("mT.fillAges", "mortalityTable.period",
          function(table, neededAges, fill = 0) {
              existingAges = table@ages
              align = function(values, fill) {
                  fillAges(values, givenAges = existingAges, neededAges = neededAges, fill = fill)
              }
              table@ages = neededAges
              table@deathProbs = align(table@deathProbs, fill)
              if (length(table@exposures) > 1)
                  table@exposures = align(table@exposures, 0)
              if (length(table@loading) > 1)
                  table@loading = align(table@loading, 0)
              if (!is.null(table@data$deaths))
                  table@data$deaths = align(table@data$deaths, 0)
              if (!is.null(table@data$rawProbs))
                  table@data$rawProbs = align(table@data$rawProbs, 0)
              table
          })

#' @describeIn mT.fillAges Fill a trend projection table (also the trends)
setMethod("mT.fillAges", "mortalityTable.trendProjection",
          function(table, neededAges, fill = 0) {
              existingAges = table@ages
              table = callNextMethod()
              if (length(table@trend) > 1)
                  table@trend = fillAges(table@trend, givenAges = existingAges, neededAges = neededAges, fill = 0)
              if (length(table@trend2) > 1)
                  table@trend2 = fillAges(table@trend2, givenAges = existingAges, neededAges = neededAges, fill = 0)
              table
          })

#' @describeIn mT.fillAges Fill an improvement factor table (also the
#'             improvement vector or the rows of the improvement matrix)
setMethod("mT.fillAges", "mortalityTable.improvementFactors",
          function(table, neededAges, fill = 0) {
              existingAges = table@ages
              table = callNextMethod()
              if (is.matrix(table@improvement)) {
                  # One row per age (looked up by row name and by position), one
                  # column per calendar year
                  idx = match(neededAges, existingAges)
                  found = !is.na(idx)
                  improvement = matrix(0, nrow = length(neededAges), ncol = ncol(table@improvement),
                                       dimnames = list(neededAges, colnames(table@improvement)))
                  improvement[found, ] = table@improvement[idx[found], , drop = FALSE]
                  table@improvement = improvement
              } else if (length(table@improvement) > 1) {
                  table@improvement = fillAges(table@improvement, givenAges = existingAges, neededAges = neededAges, fill = 0)
              }
              table
          })

#' @describeIn mT.fillAges Fill both component tables of a mixed table
setMethod("mT.fillAges", "mortalityTable.mixed",
          function(table, neededAges, fill = 0) {
              table@table1 = mT.fillAges(table@table1, neededAges = neededAges, fill = fill)
              table@table2 = mT.fillAges(table@table2, neededAges = neededAges, fill = fill)
              table
          })

#' @describeIn mT.fillAges Fill the tables of all lives of a joint-life table
setMethod("mT.fillAges", "mortalityTable.jointLives",
          function(table, neededAges, fill = 0) {
              table@table = mT.fillAges(table@table, neededAges = neededAges, fill = fill)
              table
          })

#' @describeIn mT.fillAges Fill all sub-tables of a pension table
setMethod("mT.fillAges", "pensionTable",
          function(table, neededAges, fill = 0) {
              for (subtable in pensionTableSubtables) {
                  slot(table, subtable) = mT.fillAges(slot(table, subtable), neededAges = neededAges, fill = fill)
              }
              table
          })

#' @describeIn mT.fillAges Fill all mortalityTables stored in an array (NA entries are kept)
setMethod("mT.fillAges", "array",
          function(table, neededAges, fill = 0) {
              array(
                  lapply(table, fillAgesOfElement, neededAges = neededAges, fill = fill),
                  dim = dim(table), dimnames = dimnames(table))
          })

#' @describeIn mT.fillAges Fill all mortalityTables stored in a list (NA entries are kept)
setMethod("mT.fillAges", "list",
          function(table, neededAges, fill = 0) {
              lapply(table, fillAgesOfElement, neededAges = neededAges, fill = fill)
          })

# An element of a list or array of tables: tables are filled, NA entries are kept
fillAgesOfElement = function(table, neededAges, fill) {
    if (is.atomic(table) && length(table) == 1 && is.na(table)) {
        table
    } else {
        mT.fillAges(table, neededAges = neededAges, fill = fill)
    }
}

#' Scale all probabilities of the given \code{mortalityTable} object(s) by the given factor
#'
#' The scaled base table is capped to the valid range of the table (see
#' \code{\link{valueRange}}), i.e. death probabilities to at most 1.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param factor Scaling factor for the probabilities (1.0 means unchanged)
#' @param name.postfix String to append to the original name of the table
#' @param name New name, overwriting the existing name of the table (takes precedence over \code{name.postfix})
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' mT.scaleProbs(AVOe2005R.male, 1.5) # Add 50% to all death probabilities of the table
#'
#' @export
mT.scaleProbs = function(table, factor = 1.0, name.postfix = "scaled", name = NULL) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.scaleProbs, factor = factor, name.postfix = name.postfix, name = name),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.scaleProbs, factor = factor, name.postfix = name.postfix, name = name))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    # The scaled base table must stay a valid table (e.g. probabilities <= 1)
    table@deathProbs = capToRange(factor * table@deathProbs, valueRange(table))
    if (!is.null(name)) {
        table@name = name
    } else if (identical(name.postfix, "scaled")) {
        # The default postfix is translated in plots (see tableLabel()). Compare
        # the value instead of using missing(), because the function calls itself
        # for lists and passes name.postfix on.
        table = addNamePart(table, table, "scaled", sep = " ", text = " scaled")
    } else if (!is.null(name.postfix)) {
        table@name = paste(table@name, name.postfix)
    }
    table
}


#' Set a trend vector for the probabilities of the given \code{mortalityTable} object(s). Returns a \code{mortalityTable.trendProjection} object
#'
#' The base table of \code{table} is used as the base table of the trend
#' projection. An existing trend of the table is replaced (not added to).
#' Ages of the table that are not covered by \code{trendages} get a trend of 0.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param trend Trend vector to be applied to the mortality table (a single
#'              value is used for all \code{trendages})
#' @param trendages Ages corresponding to the values of the \code{trend} vector
#'                  (default: the ages of the table)
#' @param baseYear Base year for the trend projection (passed on to \code{mortalityTable.trendProjection}).
#'                 If not given, the base year of the table is used. An error
#'                 is raised if neither is set.
#' @param dampingFunction Trend damping (passed on to \code{mortalityTable.trendProjection})
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' # Project the 2011 census mortality with a yearly trend of 2% for all ages
#' AT11.trend = mT.setTrend(mort.AT.census.2011.male, trend = 0.02,
#'                          trendages = ages(mort.AT.census.2011.male), baseYear = 2011)
#' plotMortalityTables(mort.AT.census.2011.male, getPeriodTable(AT11.trend, Period = 2031),
#'                     title = "Census 2011 and projection to 2031")
#'
#' @export
mT.setTrend = function(table, trend, trendages = NULL, baseYear = NULL, dampingFunction = identity) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.setTrend, trend = trend, trendages = trendages, baseYear = baseYear, dampingFunction = dampingFunction),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.setTrend, trend = trend, trendages = trendages, baseYear = baseYear, dampingFunction = dampingFunction))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    if (is.null(baseYear)) {
        baseYear = table@baseYear
    }
    # The class prototype uses baseYear 0, i.e. no base year was set
    if (length(baseYear) != 1 || is.na(baseYear) || baseYear == 0) {
        stop(gettextf("Please provide the base year of the trend projection (argument baseYear). The table %s does not define one.",
                      sQuote(table@name)), domain = NA)
    }
    if (is.null(trendages)) {
        trendages = ages(table)
    }
    t = mortalityTable.trendProjection(
        table,
        baseYear = baseYear,
        trend = fillAges(rep_len(trend, length(trendages)), givenAges = trendages, neededAges = ages(table), fill = 0),
        dampingFunction = dampingFunction
    )
    t
}
#' @describeIn mT.setTrend Alias for \code{mT.setTrend} (returns a mortalityTable.trendProjection object)
#' @export
mT.addTrend = mT.setTrend



#' Extrapolate a mortality trend exponentially
#'
#' Extrapolate a mortality trend in a \code{mortalityTable} object using an exponential function (i.e. the trend decreases towards 0 exponentially).
#' This is mainly used to extrapolate an observed age-specific trend to very old ages.
#' Existing trend function values above (or below, respectively) the given \code{age} are overwritten.
#' The ages of the table are assumed to be consecutive.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param age The age of the table, where the exponential function is fitted to the existing trend
#' @param up Whether the fit is forward- or backward-facing (i.e. to old or young ages)
#' @param idx Deprecated: position of the fit in the trend vector (instead of
#'            the age). For tables starting at age 0, \code{idx = n} is the
#'            same as \code{age = n - 1}.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' # extrapolate the trend exponentially from age 95 instead (overwriting the existing trend)
#' avoe2005exp = mT.extrapolateTrendExp(AVOe2005R.male, age = 95)
#' plotMortalityTrend(mT.setName(avoe2005exp, "AVÖ 2005R with trend extrapolated from age 95 up"),
#'                    AVOe2005R.male, Period = 2020, ages = 60:120)
#' @export
mT.extrapolateTrendExp = function(table, age = NULL, up = TRUE, idx = NULL) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.extrapolateTrendExp, age = age, up = up, idx = idx),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.extrapolateTrendExp, age = age, up = up, idx = idx))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    # The fit works on positions in the trend vector, so convert the age.
    # The deprecated idx argument is such a position (kept for old code).
    if (!is.null(idx)) {
        warning("The argument idx (position in the trend vector) is deprecated, please use age instead.")
    } else if (is.null(age)) {
        stop("Please provide the age where the trend should be extrapolated.")
    } else {
        idx = match(age, ages(table))
        if (is.na(idx)) {
            stop(gettextf("Age %s is not an age of the table %s.", age, sQuote(table@name)), domain = NA)
        }
    }

    if (.hasSlot(table, "trend") && !is.null(table@trend) && length(table@trend) > 1) {
        fit = fitExpExtrapolation(table@trend, idx = idx, up = up, verbose = TRUE)
        table@trend = fit$data
        table@data$trendExtrapolationData = c(
            table@data$trendExtrapolationData,
            list(list(law = "Exp", age = ages(table)[idx], up = up, fit = fit)))
    }
    if (.hasSlot(table, "trend2") && !is.null(table@trend2) && length(table@trend2) > 1) {
        fit = fitExpExtrapolation(table@trend2, idx = idx, up = up, verbose = TRUE)
        table@trend2 = fit$data
        table@data$trend2ExtrapolationData = c(
            table@data$trend2ExtrapolationData,
            list(list(law = "Exp", age = ages(table)[idx], up = up, fit = fit)))
    }
    table
}


#' Translate base table of a cohort mortality table to a different observation year
#'
#' Translate the base table of a cohort life table to a different observation period,
#' using the existing base table and the trend functions. This only has an effect on
#' cohort life tables with a base table and a projection (objects of class
#' \code{mortalityTable.trendProjection} or \code{mortalityTable.improvementFactors}).
#' All other life tables (period life tables, age-shifted, observed, mixed, etc.)
#' are returned unchanged (except for the name).
#'
#' This function also does not modify the resulting death probabilities of the life table
#' object, it just reparameterizes the internal representation of a life table
#' with trend projection factors:
#' \itemize{
#'   \item The new base table is the projection of the old base table to the new base
#'         year, without loading and modification (both are still applied when the
#'         translated table is evaluated, so they are not applied twice). If this
#'         projection leaves \eqn{[0, 1]} at some ages (e.g. a death probability of 1
#'         projected backwards), it is capped there with a warning, and the translated
#'         table can give different probabilities at these ages.
#'   \item A damping function of a trend projection is re-expressed relative to the
#'         new base year: With one trend, the new damping is
#'         \eqn{G'(t) = G(t + \Delta) - G(\Delta)} with \eqn{\Delta} the shift of
#'         the base year. With two trends, the cumulative weight of the first trend
#'         becomes \eqn{w'(Y) = (w(Y) (Y - B) - w(B') (B' - B)) / (Y - B')} for the old
#'         and new base years \eqn{B} and \eqn{B'}.
#' }
#'
#' This functionality is often needed when publishing life tables. Typically,
#' the table is derived from a certain observation period, so the resulting base
#' table describes the middle of the observation period. Projection into the future
#' is then done using trend projection factors starting from that base table.
#' On the other hand, for the published table it is often desired to tabulate
#' not the middle of the observation period, but rather the current year as base
#' year for the extrapolation.
#' For the resulting period or cohort death probabilities, it is irrelevant, which
#' base year is used, as long as the shift to another base year (which includes
#' translating the base mortalities of the base year) is done consistently with the
#' trend functions. The function \code{mT.translate} ensures this.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class)
#'              or a list, table or array of mortalityTable objects
#' @param baseYear Target base year. The underlying period life table of the
#'                 cohort life table is translated to the desired target base
#'                 year by applying the trend factors of the table, resulting
#'                 in a consistent shift of the internal representation without
#'                 changing the resulting probabilities.
#' @param name (optional) new name for the mortality table
#'
#' @examples
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' # The AVOe2005R.male.nodamping has 2001 as the base year. Move its base year
#' # to 2020 without modifying cohort probabilities
#' avoe05r.shifted = mT.translate(AVOe2005R.male.nodamping, 2020, "AVÖ 2005-R, translated to 2020")
#' plotMortalityTables(
#'     getPeriodTable(AVOe2005R.male.nodamping),
#'     getPeriodTable(avoe05r.shifted),
#'     title = "Base tables of the AVÖ 2005R a translated version to 2020")
#' # Even though the base tables are shifted, the resulting probabilities are
#' # unchanged (except for numeric artefacts)
#' abs(periodDeathProbabilities(AVOe2005R.male.nodamping, Period = 2050) -
#'     periodDeathProbabilities(avoe05r.shifted, Period = 2050)) < 0.00000001
#' abs(deathProbabilities(AVOe2005R.male.nodamping, YOB = 2050) -
#'     deathProbabilities(avoe05r.shifted, YOB = 2050)) < 0.00000001
#' @export
mT.translate = function(table, baseYear, name = NULL) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.translate, baseYear = baseYear, name = name),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.translate, baseYear = baseYear, name = name))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    if (!is.null(name)) {
        table@name = name
    }
    # Only cohort tables with a projection of a base table have a base year to move
    if (!is(table, "mortalityTable.trendProjection") && !is(table, "mortalityTable.improvementFactors")) {
        return(table)
    }
    # Project the raw base table: loading and modification are applied again when
    # the translated table is evaluated. The generic caps the probabilities to
    # [0, 1], so call the method directly to see whether the projection leaves it.
    raw = table
    raw@loading = 0
    raw@modification = identity
    projectBase = selectMethod("periodDeathProbabilities", class(raw))
    newBase = as.numeric(projectBase(raw, Period = baseYear))
    outside = newBase != capToRange(newBase, valueRange(table))
    if (any(outside, na.rm = TRUE)) {
        warning(gettextf("The base table of %s projected to %s lies outside [0, 1] at the age(s) %s. It is capped there, so the translated table can give different probabilities at these ages.",
                         sQuote(table@name), baseYear, paste(ages(table)[which(outside)], collapse = ", ")),
                call. = FALSE, domain = NA)
    }
    table@deathProbs = capToRange(newBase, valueRange(table))
    if (is(table, "mortalityTable.trendProjection")) {
        twoTrends = !is.null(table@trend2) && length(table@trend2) > 1
        table@dampingFunction = translateDamping(table@dampingFunction,
            oldBase = table@baseYear, newBase = baseYear, twoTrends = twoTrends)
    }
    table@baseYear = baseYear
    table
}

# Re-express the damping function of a trend projection relative to a new base
# year, so that the translated table gives the same death probabilities.
# (Defined outside mT.translate, so the returned closure does not keep a copy
# of the table.)
translateDamping = function(damping, oldBase, newBase, twoTrends) {
    shift = newBase - oldBase
    if (!twoTrends) {
        if (identical(damping, identity)) {
            return(identity)
        }
        # Effective years since the new base year: G'(t) = G(t + shift) - G(shift)
        offset = damping(shift)
        function(t) damping(t + shift) - offset
    } else {
        # Cumulative weight of the first trend since the new base year, from
        # w'(Y) (Y - newBase) = w(Y) (Y - oldBase) - w(newBase) (newBase - oldBase).
        # In the new base year itself, the weight is irrelevant (no years elapsed).
        offset = damping(newBase) * shift
        function(year) {
            if (year == newBase) {
                damping(year)
            } else {
                (damping(year) * (year - oldBase) - offset) / (year - newBase)
            }
        }
    }
}

#' Extrapolate base table of a mortalityTable using an exponential function
#'
#' Extrapolate the base table of a \code{mortalityTable} object using an exponential
#' function (i.e. the death probabilities decreases towards 0 exponentially).
#' While death probabilities trending towards 0 for old ages is not realistic for
#' overall deaths, it can be useful to model causes of death that vanish in older age.
#' It is, however, most useful to extrapolate an observed base table to low ages
#' (e.g. for an insurance portfolio with practically no persons aged below 16). A
#' decline towards 0 for low ages makes sense in this case.
#'
#' The function needs only one age, from which the extrapolation using an exponential
#' function is applied. the strength of the exponential function is derived from the death probability at that age.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class)
#'              or a list, table or array of mortalityTable objects
#' @param age Index (typically age) of the position of the fit
#' @param up Whether the fit is forward- or backward-facing (i.e. to old or young ages)
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' # use the Austrian population mortalities from age 18 and exponentially
#' # extrapolate them to lower ages
#' AT11.lowAgesExp = mT.extrapolateProbsExp(mort.AT.census.2011.male, 18, up = FALSE)
#' plotMortalityTables(mT.setName(AT11.lowAgesExp, "Ages below 16 are extrapolated exponentially"),
#'                     mort.AT.census.2011.male)
#' @export
mT.extrapolateProbsExp = function(table, age, up = TRUE) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.extrapolateProbsExp, age = age, up = up),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.extrapolateProbsExp, age = age, up = up))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    if (.hasSlot(table, "deathProbs")) {
        idx = match(age, ages(table))
        if (is.na(idx)) {
            stop(gettextf("Age %s is not an age of the table %s.", age, sQuote(table@name)), domain = NA)
        }
        fit = fitExpExtrapolation(table@deathProbs, idx = idx, up = up, verbose = TRUE)
        table@deathProbs = capToRange(fit$data, valueRange(table))
        table@data$extrapolationData = c(
            table@data$extrapolationData,
            list(list(law = "Exp", idx = idx, up = up, fit = fit)))
    }
    table
}

#' Fit interpolation law to a mortality table and extrapolate
#'
#' Fit an extrapolation law (from the \code{MortalityLaws} Package to the base
#' table of the mortality table and use it for extrapolation.
#'
#' The fit is done using the \code{MortalityLaws::MortalityLaw} function, with the ages, death counts, exposures and death rates taken from the \code{table} mortality table object. The law and the fitting method can be given in the \code{mT.fitExtrapolationLaw} with
#' the law and the fitting method
#'
#' The age range \code{fit} is used to fit the law, while extrapolation is
#' applied only to ages given in parameter \code{extrapolate}. As fitting
#' does usually not result a smooth transition, a linear fade in or fade out
#' range can also be provided.
#'
#' @param table A life table object (instance of a \code{mortalityTable} class) or a list, table or array of mortalityTable objects
#' @param method The fitting method (passed on to [MortalityLaw])
#' @param law The mortality law fitted to the data(passed on to [MortalityLaw])
#' @param fit Age range to use for the fit
#' @param extrapolate Desired age range of the extrapolation (i.e. only those
#'        ages will be extrapolated and added to the base table)
#' @param fadeIn age range to linearly fade in from the existing base table's values to the extrapolated
#' @param fadeOut age range to linearly fade out from the extrapolated base table's values to the existing
#' @param raw (optional) raw data to use for fitting. If not given, the raw
#'            probabilities of the table (stored in \code{table@data$rawProbs})
#'            or the table's base table (\code{table@deathProbs}) is used by default.
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' # Fit the Opperman law to ages 5-15 of the Austrian population mortality
#' # and use it for ages 0-15 (fading out the fitted values over ages 5-15)
#' AT11.lowAges = mT.fitExtrapolationLaw(mort.AT.census.2011.male, law = "opperman",
#'                                       fit = 5:15, extrapolate = 0:15,
#'                                       fadeIn = NULL, fadeOut = 5:15)
#' AT11.oldAges = mT.fitExtrapolationLaw(mort.AT.census.2011.male, law = "HP",
#'                                       fit = 75:90, extrapolate = 75:120)
#' plotMortalityTables(mT.setName(AT11.lowAges, "Low ages fitted (ages 5-15 used)"),
#'                     mT.setName(AT11.oldAges, "old ages fitted (ages 75-90 used)"),
#'                     mort.AT.census.2011.male)
#' @export
mT.fitExtrapolationLaw = function(table, method = "LF2", law = "HP",
                                  fit = 75:99, extrapolate = 80:120,
                                  fadeIn = 80:90, fadeOut = NULL, raw = NULL) {
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable.")
    if (!requireNamespace("MortalityLaws", quietly = TRUE)) {
        warning("The package MortalityLaws is required for mT.fitExtrapolationLaw(). The table is returned unchanged.")
        return(table)
    }
    ages = ages(table)
    # if (!is.null(table@exposures) && !is.na(table@exposures)) {
        # Ex = table@exposures
        # qx = table@deathProbs
        # if (!is.null(table@data$deaths)) {
        #     Dx = table@data$deaths
        # } else {
        #     Dx = table@deathProbs * Ex
        # }
    # } else {
        # Ex = rep(1, length(ages))
        # Dx = table@deathProbs
        # qx = table@deathProbs
    # }
    if (!is.null(raw)) {
        rawData = raw
    } else if (!is.null(table@data$rawProbs)) {
        rawData = table@data$rawProbs
    } else {
        rawData = table@deathProbs
    }
    table  = mT.fillAges(table, neededAges = union(ages, extrapolate), fill = 0)
    fitted = fitExtrapolationLaw(
        data = table@deathProbs, ages = ages(table),
        qx = rawData, data.ages = ages,
        method = method, law = law,
        fit = fit, extrapolate = extrapolate,
        fadeIn = fadeIn, fadeOut = fadeOut,
        verbose = TRUE
    )
    # Store all fit parameters in the data slot of the mortality table
    table@data$extrapolationData = c(
        table@data$extrapolationData,
        list(list(law = law, method = method, fit = fit,
                  extrapolate = extrapolate, fadeIn = fadeIn, fadeOut = fadeOut,
                  result = fitted)))
    table@deathProbs = capToRange(fitted$probs, valueRange(table))

    table
}

#' Set additional information (year, description, type of risk, sex, etc.) for the pension table.
#'
#' A mortalityTable can store additional information to be used e.g. as additional
#' dimensions in ggplot calls. Typically, these information include sex, base
#' population, observation year, type of data (raw, smoothed), country, type of
#' risk, etc. These additional dimensions are stored in the \code{tbl@data} list
#' and will be used by plotMortalityTables and similar functions.
#' \code{pT.setDimInfo} works just like \code{mT.setDimInfo}, except that it sets
#' the information for the pension table and all its sub-tables at the same time.
#'
#' @param tbl The \code{pensionTable} object to assign dimensional information
#' @param ... The dimensional information as named arguments. All names except tbl and append are allowed.
#' @param append Whether to append to existing dimensional data (append=TRUE) or
#'               completely replace existing information (append=FALSE)
#'
#' @examples
#' # For examples, please see the \code{mT.setDimInfo} function.
#' @export
pT.setDimInfo = function(tbl, ..., append = TRUE) {
    if (is.array(tbl)) {
        return(array(
            lapply(tbl, pT.setDimInfo, ..., append = append),
            dim = dim(tbl), dimnames = dimnames(tbl))
        )
    } else if (is.list(tbl)) {
        return(lapply(tbl, pT.setDimInfo, ..., append = append))
    } else if (is.na(c(tbl))) {
        return(tbl)
    }
    if (!is(tbl, "pensionTable"))
        stop("First argument must be a pensionTable or a list of pensionTable objects.")

    # The pension table itself stores the dimensions like all other tables (in
    # tbl@data$dim, used by the plotting functions); other data is kept
    if (append) {
        tbl@data$dim[names(list(...))] = list(...)
    } else {
        tbl@data$dim = list(...)
    }
    for (subtable in pensionTableSubtables) {
        slot(tbl, subtable) = mT.setDimInfo(slot(tbl, subtable), ..., append = append)
    }
    tbl
}


#' Set additional information (year, description, type of risk, sex, etc.) for the mortality table.
#'
#' A mortalityTable can store additional information to be used e.g. as additional
#' dimensions in ggplot calls. Typically, these information include sex, base
#' population, observation year, type of data (raw, smoothed), country, type of
#' risk, etc. These additional dimensions are stored in the \code{tbl@data} list
#' and will be used by plotMortalityTables and similar functions.
#'
#' @param tbl The \code{mortalityTable} object to assign dimensional information
#' @param ... The dimensional information as named arguments. All names except tbl and append are allowed.
#' @param append Whether to append to existing dimensional data (append=TRUE) or
#'               completely replace existing information (append=FALSE)
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' mortalityTables.load("Austria_Annuities")
#' # The annuity tables use the population mortality as starting point. Set either
#' # population or anuuitants as dimensional info and use that dimension in a ggplot
#' # Most pre-defined tables already have the most important dimensions (like sex) stored.
#' at01.m = mT.setDimInfo(mort.AT.census.2001.male, population = "Population")
#' at01.f = mT.setDimInfo(mort.AT.census.2001.female, population = "Population")
#' av05r.m = mT.setDimInfo(AVOe2005R.male, population = "Annuitants")
#' plotMortalityTables(at01.m, at01.f, av05r.m) + aes(linetype = population, color = sex)
#' @export
mT.setDimInfo = function(tbl, ..., append = TRUE) {
    if (is.array(tbl)) {
        return(array(
            lapply(tbl, mT.setDimInfo, ..., append = append),
            dim = dim(tbl), dimnames = dimnames(tbl))
        )
    } else if (is.list(tbl)) {
        return(lapply(tbl, mT.setDimInfo, ..., append = append))
    } else if (is(tbl, "pensionTable")) {
        return(pT.setDimInfo(tbl, ..., append = append))
    } else if (is.na(c(tbl))) {
        return(tbl)
    }

    if (!is(tbl, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    if (append) {
        tbl@data$dim[names(list(...))] = list(...)
    } else {
        tbl@data$dim = list(...)
    }
    tbl
}


#' Extract a sub-table from a pensionTable
#'
#'  This function \code{pT.getSubTable} allows access to the individual components
#'  of a pension table. In contrast to a "normal" mortalityTable, which describes
#'  probabilities for only mortality or a single population, a pension table
#'  describes transition probabilities for other states, too:
#'  \itemize{
#'      \item active population (i.e. not disabled, not retired)
#'      \item disabled population (occupational disability)
#'      \item old-age pensioners
#'      \item widows/widowers
#'  }
#'
#'  The corresponding transition probabilities are:
#'  \describe{
#'      \item{qx}{mortality $q^a_x$ of actives (probability of death)}
#'      \item{ix}{morbidity $i_x$ of actives (probability occupational disability)}
#'      \item{qix}{mortality $q^i_x$ of disabled (probability of death)}
#'      \item{rx}{reactivation $r_x$ of invalids (probability of becoming active again)}
#'      \item{apx}{retirement probability $a^p_x$ of actives (transition to old-age pension)}
#'      \item{qpx}{mortality $q^p_x$ of old-age pensioners}
#'      \item{qgx}{mortality $q^g_x$ of the whole population (including actives and disabled)}
#'      \item{hx}{probability $h_x$ of leaving a widow/widower when dying at age $x$}
#'      \item{yx}{average age $y(x)$ of surviving widow/widower when dying at age $x$}
#'      \item{qwy}{mortality $q^w_y$ of widows/widowers}
#'  }
#'
#'  The function \code{pT.getSubTable} extracts a single transition probability
#'  from the pension table, using the keys given above. The returned object is
#'  also a \code{mortalityTable} object.
#'
#' @param table a \code{pensionTable} object (or a list or array of pension tables)
#' @param subtable the key describing the desired subtable (see above for the
#'                 full list). For several keys, a list of the sub-tables is
#'                 returned.
#'
#' @examples
#' pensionTables.load("USA_PensionPlan_RP2014")
#' # Mortality of active males
#' qx = pT.getSubTable(RP2014.male, "qx")
#' periodDeathProbabilities(qx, Period = 2020, ages = 60:65)
#'
#' @export
pT.getSubTable = function(table, subtable = "qx") {
    if (is.array(table)) {
        return(array(
            lapply(table, pT.getSubTable, subtable = subtable),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, pT.getSubTable, subtable = subtable))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "pensionTable"))
        stop("First argument must be a pensionTable or a list of pensionTable objects.")

    if (length(subtable) > 1) {
        return(lapply(subtable, function(st) pT.getSubTable(table, subtable = st)))
    } else {
        if (.hasSlot(table, subtable))
            slot(table, subtable)
        else
            NULL
    }
}

#' Switch over mortalities from one table to another at a given age
#'
#' This function modifies a \code{mortalityTable} by switching mortalities at a given
#' age to the mortalities of a second table.
#'
#' This function \code{mT.switchover} modifies the given \code{mortalityTable}
#' and replaces the mortalities starting from a given age by the mortalities
#' of a second table. By default, the transition from the original table to the
#' secondary table is a simple 0/1-switch at the given age \code{at}. This is done
#' internally by using \code{weights= (age >= at)}.
#'
#' By giving custom weights, one can also implement a smooth transition to the
#' secondary table. The weights are used as simple factors of a linear combination
#' of the two tables.
#'
#' Only the base table (slot \code{deathProbs}) of \code{table} is modified. It is
#' combined, age by age, with the period death probabilities of \code{to} in the
#' base year of \code{table} (including the loading and modification of \code{to}).
#' The trend or improvement factors, the loading and the modification of
#' \code{table} then apply to the combined base table. \code{to} must cover all
#' ages with a non-zero weight.
#'
#' @param table The \code{mortalityTable} to modify (transition the probabilities
#'              to the secondary table). It needs a base table (slot \code{deathProbs}),
#'              e.g. a period or trend projection table.
#' @param to The secondary \code{mortalityTable} containing the target probabilities
#' @param at The age at which to switch over to the secondary table (if \code{weights} are given, the \code{at} argument is ignored).
#' @param weights (optional) transition weights for transitioning the probabilities
#'                from the primary to the secondary table (as a linear combination),
#'                one weight for each age of \code{table}.
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' mort.AT.switchover = mT.switchover(mort.AT.census.2011.male, mort.AT.census.2011.female, 60)
#' plotMortalityTables(mort.AT.census.2011.male,
#'                     mT.setName(mort.AT.switchover, "Switched to female at age 60"))
#'
#' # A smooth switchover is possible with custom weights
#' mort.AT.switchover.smooth = mT.switchover(mort.AT.census.2011.male, mort.AT.census.2011.female,
#'     weights = c(rep(0, 55), 0:20/20, rep(1, 25)))
#' plotMortalityTables(mort.AT.census.2011.male,
#'     mT.setName(mort.AT.switchover.smooth, "Switched to female smoothly at ages 55-75"))
#'
#' @export
mT.switchover = function(table, to, at, weights = NULL) {
    if (is.array(table)) {
        return(array(
            lapply(table, mT.switchover, to = to, at = at, weights = weights),
            dim = dim(table), dimnames = dimnames(table))
        )
    } else if (is.list(table)) {
        return(lapply(table, mT.switchover, to = to, at = at, weights = weights))
    } else if (is.na(c(table))) {
        return(table)
    }
    if (!is(table, "mortalityTable"))
        stop("First argument must be a mortalityTable or a list of mortalityTable objects.")

    if (!.hasSlot(table, "deathProbs"))
        stop("mT.switchover needs a table with a base table (slot deathProbs), e.g. a period or trend projection table.")

    x = ages(table)
    if (is.null(weights)) {
        weights = 1 * (x >= at)
    }
    if (length(weights) != length(x)) {
        stop(gettextf("weights has %d values, but the table has %d ages", length(weights), length(x)), domain = NA)
    }
    # Probabilities of the target table aligned with the ages of the table (NA for
    # ages that 'to' does not cover)
    toProbs = periodDeathProbabilities(to, Period = baseYear(table), ages = x)
    switched = weights != 0
    if (any(is.na(toProbs[switched]))) {
        stop(gettextf("The table 'to' has no probabilities for the age(s) %s, which have a non-zero weight.",
                      paste(x[switched & is.na(toProbs)], collapse = ", ")), domain = NA)
    }
    table@deathProbs[switched] = capToRange(
        table@deathProbs[switched] * (1 - weights[switched]) + toProbs[switched] * weights[switched],
        valueRange(table))
    table
}



#' Round all components of a mortality table to the given number of digits
#'
#' The function mT.round rounds all components (base table, potentially also
#' trend functions or yearly improvement factors) to the given number of
#' decimal places. For pensionTable objects, the function is applied to all components
#'
#' @param object The mortalityTable object to be rounded (or a list / array of mortalityTable object)
#' @param digits the desired number of decimal places to round to
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' AT.rounded1 = mT.round(mort.AT.census.2011.male, 1)
#' AT.rounded2 = mT.round(mort.AT.census.2011.male, 2)
#' AT.rounded3 = mT.round(mort.AT.census.2011.male, 3)
#' plotMortalityTables(mort.AT.census.2001.male,
#'                     mT.setName(AT.rounded1, "rounded to 1 digit"),
#'                     mT.setName(AT.rounded3, "rounded to 3 digits"))
#'
#' @exportMethod mT.round
setGeneric("mT.round", function(object, digits = 8) standardGeneric("mT.round"));

#' @describeIn mT.round Round the given mortalityTable to a given number of digits
setMethod("mT.round", "mortalityTable",
          function(object, digits = 8) {
              object
          })
#' @describeIn mT.round Round the given period mortality table to a given number of digits (base table and loadings)
setMethod("mT.round", "mortalityTable.period",
          function(object, digits = 8) {
              o = callNextMethod()
              o@deathProbs = round(o@deathProbs, digits = digits)
              o@loading    = round(o@loading, digits = digits)
              o
          })
#' @describeIn mT.round Round the given mortalityTable with trend projection to a given number of digits (base table, loadings and trend(s))
setMethod("mT.round", "mortalityTable.trendProjection",
          function(object, digits = 8) {
              o = callNextMethod()
              if (!is.null(o@trend) && !all(is.na(o@trend))) {
                  o@trend  = round(o@trend, digits = digits)
              }
              if (!is.null(o@trend2) && !all(is.na(o@trend2))) {
                  o@trend2 = round(o@trend2, digits = digits)
              }
              o
          })
#' @describeIn mT.round Round the given mortalityTable with improvement factors to a given number of digits (base table, loadings and improvement factors)
setMethod("mT.round", "mortalityTable.improvementFactors",
          function(object, digits = 8) {
              o = callNextMethod()
              o@improvement = round(o@improvement, digits = digits)
              if (!is.null(o@loading) && !all(is.na(o@loading))) {
                  o@loading    = round(o@loading, digits = digits)
              }
              o
          })
#' @describeIn mT.round Round the mortalityTables stored in an array to a given number of digits
setMethod("mT.round", "array",
          function(object, digits = 8) {
              array(
                  lapply(object, mT.round, digits = digits),
                  dim = dim(object), dimnames = dimnames(object))
          })
#' @describeIn mT.round Round the mortalityTables stored in a list to a given number of digits
setMethod("mT.round", "list",
          function(object, digits = 8) {
              lapply(object, mT.round, digits = digits)
          })

#' @describeIn mT.round Round all components of a pensionTable to a given number of digits
setMethod("mT.round", "pensionTable",
          function(object, digits = 8) {
              for (subtable in pensionTableSubtables) {
                  slot(object, subtable) = mT.round(slot(object, subtable), digits = digits)
              }
              object
          })



#' Remove all non-essential data (raw data, etc.) from a mortalityTable object
#'
#' The function mT.cleanup removes all non-essential data from a given mortalityTable
#' object.
#'
#' Mortality tables are often generated from raw data, that is smoothed, extrapolated,
#' etc. The mortalityTable class and its implementations can internally store the
#' raw probabilities and the intermediate results and parameters. This method
#' removes those information. All essential information (base table, ages,
#' trend functions, etc.) are preserved.
#'
#' Removed information includes:
#'   * all elements of the \code{object@data} list, except for \code{dim}
#'   * exposures
#'   * names of named age, deathProbs and trend vectors
#'
#' For mortality tables with other mortalityTable components (pension, mixed and
#' joint-life tables), all components are cleaned. Observed tables keep the
#' column names (the observation years) of their data frame.
#'
#' @param object The mortalityTable object to be cleaned.
#'
#' @examples
#' mortalityTables.load("Austria_Census")
#' # Whittaker-Henderson smoothing stores the raw input and the weights in the
#' # \code{data} slot of the table:
#' AT.smoothed = whittaker.mortalityTable(mort.AT.census.2011.male)
#' AT.smoothed@data$rawProbs
#' AT.smoothed@data$whittaker
#'
#' # cleaning up the table removes those non-essential information again:
#' AT.smoothed.clean = mT.cleanup(AT.smoothed)
#' AT.smoothed.clean@data$rawProbs
#' AT.smoothed.clean@data$whittaker
#'
#' @exportMethod mT.cleanup
setGeneric("mT.cleanup", function(object) standardGeneric("mT.cleanup"));

#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mortalityTable object
setMethod("mT.cleanup", "mortalityTable",
          function(object) {
              nameParts = object@data$nameParts
              object@data = list(dim = object@data$dim)
              # Keep the parts of a generated name, so that plots can still show
              # it translated (see tableLabel()); nothing is added if there are none
              object@data$nameParts = nameParts
              object
          })
#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mortalityTable.period object
setMethod("mT.cleanup", "mortalityTable.period",
          function(object) {
              o = callNextMethod()
              o@ages = unname(o@ages)
              o@deathProbs = unname(o@deathProbs)
              o@exposures = NULL
              o
          })
#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mortalityTable.trendProjection object
setMethod("mT.cleanup", "mortalityTable.trendProjection",
          function(object) {
              o = callNextMethod()
              o@trend = unname(o@trend)
              o@trend2 = unname(o@trend2)
              o
          })
#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mortalityTable objects stored in the array
setMethod("mT.cleanup", "array",
          function(object) {
              array(
                  lapply(object, mT.cleanup),
                  dim = dim(object), dimnames = dimnames(object))
          })
#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mortalityTable objects stored in the list
setMethod("mT.cleanup", "list",
          function(object) {
              lapply(object, mT.cleanup)
          })

#' @describeIn mT.cleanup Clean up and remove all non-essential data from the mixed table and its two components
setMethod("mT.cleanup", "mortalityTable.mixed",
          function(object) {
              object = callNextMethod()
              object@table1 = mT.cleanup(object@table1)
              object@table2 = mT.cleanup(object@table2)
              object
          })

#' @describeIn mT.cleanup Clean up and remove all non-essential data from the joint-life table and the tables of all lives
setMethod("mT.cleanup", "mortalityTable.jointLives",
          function(object) {
              object = callNextMethod()
              object@table = mT.cleanup(object@table)
              object
          })

#' @describeIn mT.cleanup Clean up and remove all non-essential data from the pension table and all its sub-tables
setMethod("mT.cleanup", "pensionTable",
          function(object) {
              object = callNextMethod()
              for (subtable in pensionTableSubtables) {
                  slot(object, subtable) = mT.cleanup(slot(object, subtable))
              }
              object
          })


#' Calculate the total mortality of the pension table
#'
#' The function \code{pT.calculateTotalMortality} calculates the overall mortality from the mortality of actives and disabled
#'
#' Since a pension tables describes mortalities of actives and of disabled separately,
#' the overall mortality is a function of these two. The function \code{pT.calculateTotalMortality}
#' calculates this overall mortality in a way that is consistent with the
#' individual transition probabilities of the pension table.
#'
#' In particular, the pension table describes the mortalities of the individual
#' sub-populations of actives, disabled and old-age pensioners. The overall
#' mortality is the mortality that results when one discards the additional information
#' about the state and just observes deaths. Internally, the overall mortality
#' is calculated by starting from 100,000 actives and applying the transition dynamics
#' of the pension table to the sub-populations.
#'
#' For a detailed description, see e.g. the documentation of the Austrian pension
#' table AVÖ 2018-P or the German Heubeck Table DAV 2005-G.
#'
#' @references
#' R. Kainhofer, J. Hirz, A. Schubert. AVÖ 2018-P: Rechnungsgrundlagen für die Pensionsversicherung. Dokumentation der Pensionstafel. AVÖ-Arbeitskreis Rechnungsgrundlagen, 2008. \url{https://avoe.at/rechnungsgrundlagen/pensionskassen/}
#'
#' @param object a \code{pensionTable} object
#' @param ... (unused)
#'
#' @return \code{pT.calculateTotalMortality} returns the vector of the overall
#'         death probabilities in the base year of the table, for the ages of
#'         the active mortality \code{qx}.
#'
#' @examples
#' pensionTables.load("USA_PensionPlan_RP2014")
#' # RP2014 does not publish a total mortality (qgx is 0), so calculate it
#' head(pT.calculateTotalMortality(RP2014.male))
#' RP2014.male.qg = pT.recalculateTotalMortality(RP2014.male)
#' periodDeathProbabilities(RP2014.male.qg@qgx, Period = 2014, ages = 60:65)
#'
#' @export
pT.calculateTotalMortality = function(object, ...) {
    probs = transitionProbabilities(object, Period = object@baseYear, as.data.frame = TRUE)
    probs$qgALT = probs$qg

    la = utils::head(Reduce('*', (1 - probs$q - probs$i), init = 100000, accumulate = TRUE), -1)
    lg = la
    for (idx in seq_along(lg)) {
        probs$qg[idx] = probs$qi[idx] - la[idx]/lg[idx] * (probs$qi[idx] - probs$q[idx] - probs$i[idx] * 1/2 * probs$qi[idx] / (1 - 1/2*probs$qi[idx]))
        lg[idx + 1] = lg[idx] * (1 - probs$qg[idx])
    }
    lg = utils::head(lg, -1)

    probs$qg
}

#' @describeIn pT.calculateTotalMortality Calculate the total mortality of a
#' pension table (or a list or array of pension tables) and assign it to the
#' \code{qgx} slot of that table; returns the modified table.
#'
#' @export
pT.recalculateTotalMortality = function(object, ...) {
    if (is.array(object)) {
        return(array(
            lapply(object, pT.recalculateTotalMortality, ...),
            dim = dim(object), dimnames = dimnames(object))
        )
    } else if (is.list(object)) {
        return(lapply(object, pT.recalculateTotalMortality, ...))
    } else if (is.na(c(object))) {
        return(object)
    }
    if (!is(object, "pensionTable"))
        stop("First argument must be a pensionTable or a list of pensionTable objects.")
    if (!.hasSlot(object@qgx, "deathProbs"))
        stop("The qgx table of the pension table must store its death probabilities in a deathProbs slot (e.g. a mortalityTable.period).")

    qg = pT.calculateTotalMortality(object)
    # qg is given for the ages of the active mortality qx, align it with the ages of qgx
    object@qgx@deathProbs = fillAges(qg, givenAges = ages(object@qx), neededAges = ages(object@qgx))
    object
}

