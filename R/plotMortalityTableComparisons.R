#' Plot multiple mortality tables (life tables) in one plot, relative to a given reference table
#'
#' \code{plotMortalityTableComparisons} prints multiple life tables (objects of child classes of \code{mortalityTable}) in one plot and scales each by the given reference table, so that the relative mortality can be easily seen. A legend is added showing the names of the tables.
#'
#' @inheritParams plotMortalityTables
#' @param ylab Y-axis label (default: "Death probability q_x relative to"
#'        followed by the name of the reference table; \code{NULL} to hide)
#' @param reference The reference table that determines the 100\% values. If
#'        not given, the first table of \code{data} is used as reference table.
#'        If \code{data} is a data frame (e.g. from \code{\link{makeQxDataFrame}}
#'        with a \code{reference}), it is plotted as given.
#'
#' @examples
#' # Load the Austrian census data
#' mortalityTables.load("Austria_Census")
#'
#' # Compare some census tables with the mortality of 2011 Austrian males
#' # plot with the reference argument is the same as calling plotMortalityTableComparisons
#' plot(mort.AT.census.1869.male, mort.AT.census.1869.female,
#'      mort.AT.census.1971.male, mort.AT.census.1971.female,
#'      mort.AT.census.2011.male, mort.AT.census.2011.female,
#'      title = "Austrian Census tables, relative to 1971 males",
#'      reference = mort.AT.census.1971.male)
#' plotMortalityTableComparisons(mort.AT.census.1869.male, mort.AT.census.1869.female,
#'      mort.AT.census.1971.male, mort.AT.census.1971.female,
#'      mort.AT.census.2011.male, mort.AT.census.2011.female,
#'      title = "Austrian Census tables, relative to 1971 males",
#'      reference = mort.AT.census.1971.male)
#'
#' @import scales
#' @export
plotMortalityTableComparisons = function(
    data, ...,
    aes = NULL,
    ages = NULL,
    xlim = NULL, ylim = NULL,
    xlab = NULL, ylab = NULL,
    title = "",
    legend.position = c(0.9,0.1), legend.justification = c(1, 0),
    legend.title,
    legend.key.width = unit(25, "mm"),
    reference = NULL)
{
    # If no reference mortality table is given, use the first table (data
    # itself, or the first entry of a list of tables). A data frame is
    # plotted as given (it is assumed to hold relative values already).
    if (missing(reference) && !is.data.frame(data)) {
        reference = unlist(list(data))[[1]]
    }
    if (!is.data.frame(data)) {
        data = makeQxDataFrame(data, ..., reference = reference);
    }
    if (!is.null(ages)) {
        data = data[data$x %in% ages,]
    }
    # Ages without a value (e.g. outside a table's age range) would widen the age axis
    data = data[!is.na(data$y), ]
    # Default labels in the output language (option MortalityTables.lang).
    # Plotmath (q_x) cannot be part of a translated text, so the texts before
    # and after it are translated separately.
    if (missing(legend.title)) legend.title = withOutputLanguage(gettext("Mortality table"))
    if (missing(xlab)) xlab = withOutputLanguage(gettext("Age"))
    if (missing(ylab)) {
        ylab = withOutputLanguage(
            if (is.null(reference)) {
                bquote(.(gettext("Death probability")) ~ q[x] ~ .(gettext("(relative)")))
            } else {
                bquote(.(gettext("Death probability")) ~ q[x] ~
                           .(gettextf("relative to %s", tableLabel(reference))))
            })
    }

    pl = ggplot(data, aes(x = x, y = y, color = group))
    if (!is.null(aes)) {
        pl = pl + aes
    }
    pl = pl +
        theme_bw() +
        theme(
            plot.title = element_text(size=18, face="bold"),
            legend.title = element_text(size=14, face="bold.italic"),
            # legend in bottom right corner of the plot
            legend.justification = legend.justification, legend.position=legend.position,
            # No box around legend entries
            legend.key = element_blank(),
            legend.key.width = legend.key.width,
            legend.background = element_rect(colour="gray50", linetype="solid")
        ) +
        geom_line() +
        coord_cartesian(xlim=xlim, ylim=ylim) +
        scale_y_continuous(
            name=ylab,
            labels=percent
            #            # breaks = scales::trans_breaks('log10', function(x) 10^x),
            #            # labels = scales::trans_format('log10', scales::math_format(10^.x))
            #            #minor_breaks = log(c(sapply(x, function(x) seq(0, x, x/10))), 10)
        ) +
        scale_x_continuous(
            name = xlab,
            breaks = ageBreaks,
            minor_breaks = function (limits) seq(max(round(min(limits)),0),round(max(limits)),1)#,
            #labels = scales::trans_format('log10', scales::math_format(10^.x))

        ) +
        labs(colour = legend.title);
    if (title != "") {
        pl = pl + ggtitle(title);
    }
    pl
}

globalVariables(c("x", "y"))

