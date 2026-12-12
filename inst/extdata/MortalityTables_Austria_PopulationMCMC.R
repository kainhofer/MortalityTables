# This dataset needs some optional packages. If one of them is not installed,
# stop with a clear message, so that mortalityTables.load() skips the dataset
# with a warning (and still loads all other datasets).
local({
    neededPackages = c("dplyr", "tidyr", "reshape2", "pracma", "MortalityLaws")
    missingPackages = neededPackages[!vapply(neededPackages, requireNamespace, FALSE, quietly = TRUE)]
    if (length(missingPackages) > 0) {
        stop("This dataset needs the package(s) ", paste(missingPackages, collapse = ", "),
             ", which are not installed.", call. = FALSE)
    }
})


###############################################################################
### Gesamtbevölkerung Österreich: Bevölkerungsprognose bis 2080 (mittleres Szenario)
### Datenquelle: Statistik Austria
###############################################################################

mort.AT.MCMC.load = function() {
    data = utils::read.csv(system.file("extdata", "Austria_Population_MCMC2018.csv", package = "MortalityTables"), skip = 5, encoding = "UTF-8", check.names = FALSE);
    # Long format with one row per parameter, age, sex and year; keep the fit
    # of 1980 and arrange it as an array age x sex x parameter
    data.long = tidyr::gather(data, Variable, Value, -Parameter, -Alter)
    data.long = tidyr::separate(data.long, Variable, into = c("Geschlecht", "Jahr"), sep = ", ")
    data.long = dplyr::filter(data.long, Jahr == "1980")
    data.long$Jahr = NULL
    data.array = reshape2::acast(data.long, Alter ~ Geschlecht ~ Parameter, value.var = "Value")

    exp(data.array[,,"alpha"])/2
    mort.AT.MCMC = array(
        data = c(mortalityTable.NA),
        dim = c(3),
        dimnames = list(Geschlecht = c("m", "w", "u"))
    )

    MCMC.trend.damping = function(t) { 200 * atan(t / 200) }

    # Parameter für Whittaker-Smoothing:
    d = 2
    lambda = 10
    # TODO: Eta einbauen
    # Each table: smoothed fit, then extrapolation of the probabilities to the
    # highest ages and of the trend above the given age
    tbl = mortalityTable.trendProjection(
        name = "Österreich MCMC Männer",
        ages = as.integer(dimnames(data.array)[[1]]),
        baseYear = 2008,
        deathProbs = exp(pracma::whittaker(data.array[,"Mann","alpha"], lambda = lambda, d = d))/2,
        trend = pracma::whittaker(-data.array[,"Mann","beta"], lambda = lambda, d = d),
        dampingFunction = MCMC.trend.damping,
        data = list(
            dim = list(sex = "m", collar = "Gesamtbevölkerung", type = "MCMC-Fit 1980-2017", data = "MCMC", year = "1980-2017", Tafel = "MCMC-Zerlegung Bevölkerungssterblichkeit")
        )
    )
    tbl = mT.fitExtrapolationLaw(tbl, law = "HP2", method = "LF2", fit = 80:98, extrapolate = 90:120, fadeIn = 90:99)
    mort.AT.MCMC[["m"]] = mT.extrapolateTrendExp(tbl, age = 91, up = TRUE)

    tbl = mortalityTable.trendProjection(
        name = "Österreich MCMC Frauen",
        ages = as.integer(dimnames(data.array)[[1]]),
        baseYear = 2008,
        deathProbs = exp(pracma::whittaker(data.array[,"Frau","alpha"], lambda = lambda, d = d))/2,
        trend = pracma::whittaker(-data.array[,"Frau","beta"], lambda = lambda, d = d),
        dampingFunction = MCMC.trend.damping,
        data = list(
            dim = list(sex = "w", collar = "Gesamtbevölkerung", type = "MCMC-Fit 1980-2017", data = "MCMC", year = "1980-2017", Tafel = "MCMC-Zerlegung Bevölkerungssterblichkeit")
        )
    )
    tbl = mT.fitExtrapolationLaw(tbl, law = "HP2", method = "LF2", fit = 80:98, extrapolate = 90:120, fadeIn = 90:99)
    mort.AT.MCMC[["w"]] = mT.extrapolateTrendExp(tbl, age = 93, up = TRUE)

    tbl = mortalityTable.trendProjection(
        name = "Österreich MCMC Unisex",
        ages = as.integer(dimnames(data.array)[[1]]),
        baseYear = 2008,
        deathProbs = exp(pracma::whittaker(data.array[,"Unisex","alpha"], lambda = lambda, d = d))/2,
        trend = pracma::whittaker(-data.array[,"Unisex","beta"], lambda = lambda, d = d),
        dampingFunction = MCMC.trend.damping,
        data = list(
            dim = list(sex = "u", collar = "Gesamtbevölkerung", type = "MCMC-Fit 1980-2017", data = "MCMC", year = "1980-2017", Tafel = "MCMC-Zerlegung Bevölkerungssterblichkeit")
        )
    )
    tbl = mT.fitExtrapolationLaw(tbl, law = "HP2", method = "LF2", fit = 80:98, extrapolate = 90:120, fadeIn = 90:99)
    mort.AT.MCMC[["u"]] = mT.extrapolateTrendExp(tbl, age = 97, up = TRUE)

    mort.AT.MCMC
}



mort.AT.MCMC = mort.AT.MCMC.load()


rm(mort.AT.MCMC.load)

###############################################################################

# mortalityTables.load("Austria*")
# plotMortalityTables(mort.AT.MCMC, Period = 2008)
# plotMortalityTrend(mort.AT.MCMC, Period = 2008)
