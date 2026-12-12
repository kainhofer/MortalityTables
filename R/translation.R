# Translation of plot labels and generated table names
# =====================================================
#
# The texts are translated with R's gettext mechanism: the German translations
# are in po/R-de.po, compiled to inst/po/de/LC_MESSAGES/R-MortalityTables.mo by
# tools::update_pkg_po(). Every translatable text must be written out literally
# in a gettext(), gettextf() or ngettext() call (or as the message of stop(),
# warning() or message()), otherwise update_pkg_po() does not extract it.
#
# Two languages are distinguished:
#   * Output language (plot labels, table names shown in plots): the option
#     MortalityTables.lang if set, otherwise R's message language.
#   * Message language (errors, warnings, notices): always R's message language.


# Evaluate 'expr' in the output language: the option MortalityTables.lang if
# set, otherwise the session language. gettext() calls in 'expr' then translate
# into that language. Only the lookup of output texts is wrapped, so that
# messages raised elsewhere stay in the session language.
withOutputLanguage = function(expr) {
    lang = getOption("MortalityTables.lang")
    if (is.null(lang)) {
        return(expr)
    }
    if (getRversion() < "4.2.0") {
        # Sys.setLanguage() and the cache flush of bindtextdomain(NULL) are new
        # in R 4.2.0: older versions cannot switch the language within a session
        warning(gettext("The option MortalityTables.lang needs R >= 4.2.0. The session language is used."),
                call. = FALSE)
        return(expr)
    }
    if (Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX") && startsWith(lang, "en")) {
        # Nothing is translated in a C locale, so the output is English anyway
        return(expr)
    }
    old = Sys.getenv("LANGUAGE", unset = NA)
    on.exit({
        # Restore the previous state exactly. The value returned by
        # Sys.setLanguage() cannot be used: it is "en" if LANGUAGE was unset,
        # which would switch e.g. a German-locale session to English.
        if (is.na(old)) Sys.unsetenv("LANGUAGE") else Sys.setenv(LANGUAGE = old)
        # Clear the cache of translations already looked up
        bindtextdomain(NULL)
    })
    Sys.setLanguage(lang)
    # 'expr' is a promise, so it is evaluated only now, in the output language
    expr
}


# Generated table names
# ---------------------
# Functions that derive a table (e.g. getCohortTable()) or create a parametric
# table generate its name. The slot @name always holds the English text, so that
# code, tests and saved objects do not depend on the language. In addition,
# @data$nameParts records the parts of a generated name, so that plots can show
# it in the output language (see tableLabel()).
#
# nameParts is a list. A character string in it is a literal part, e.g. the
# name of the source table: it is data and never translated. The other elements
# are generated parts, each a list with
#   key   ... selects the translatable template in translateNamePart()
#   value ... the values that fill the template
#   sep   ... the separator in front of the part (outside the translated text,
#             because translators tend to drop leading spaces)
#   text  ... the English text of the part including sep, as appended to @name


# Append a generated part (e.g. ", YOB 1970") to the name of a table derived
# from the table 'from' (NULL for a newly created table without a source).
# @name gets the English text 'text'.
addNamePart = function(table, from, key, value = NULL, sep = ", ", text) {
    if (is.null(from)) {
        parts = list()
        name = ""
    } else {
        parts = nameParts(from)
        name = from@name
    }
    table@name = paste0(name, text)
    table@data$nameParts = c(parts, list(list(key = key, value = value, sep = sep, text = text)))
    table
}

# The English text of a list of name parts
namePartsText = function(parts) {
    paste(vapply(parts, function(part) if (is.character(part)) part else part$text, ""),
          collapse = "")
}

# The name parts of a table. The user may have changed @name after the parts
# were recorded: they are used only if @name still starts with their English
# text, and any text appended by the user is kept as a literal part.
nameParts = function(table) {
    parts = table@data$nameParts
    if (is.null(parts)) {
        return(list(table@name))
    }
    english = namePartsText(parts)
    if (!startsWith(table@name, english)) {
        return(list(table@name))
    }
    rest = substring(table@name, nchar(english) + 1)
    if (nzchar(rest)) c(parts, list(rest)) else parts
}

# The text of one name part in the current language
translateNamePart = function(part) {
    if (is.character(part)) {
        return(part)
    }
    v = part$value
    # Each template is written out here, so that update_pkg_po() extracts it
    text = switch(part$key,
        YOB = gettextf("YOB %s", v[[1]]),
        Period = gettextf("Period %s", v[[1]]),
        scaled = gettext("scaled"),
        smoothed = gettext("smoothed"),
        deMoivre = gettextf("de Moivre mortality, omega=%s", v[[1]]),
        Gompertz = gettextf("Gompertz mortality, B=%s, c=%s", v[[1]], v[[2]]),
        exponential = gettextf("Exponential mortality, mu=%s", v[[1]]),
        MakehamGompertz = gettextf("Makeham-Gompertz mortality, A=%s, B=%s, c=%s", v[[1]], v[[2]], v[[3]]),
        Weibull = gettextf("Weibull mortality, k=%s, n=%s", v[[1]], v[[2]]),
        # An unknown key (e.g. from a newer package version): keep the English text
        return(part$text)
    )
    paste0(part$sep, text)
}

# The name of a table as shown in plots: its generated parts are translated into
# the current language. Call it inside withOutputLanguage().
tableLabel = function(table) {
    paste(vapply(nameParts(table), translateNamePart, ""), collapse = "")
}
