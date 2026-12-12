#' @include mortalityTables.list.R
NULL

# Name of the search-path entry that holds the loaded tables
tablesEnvName = "MortalityTables:tables"

# The search-path environment holding the loaded tables, created on first use.
# Tables are put there instead of into the user's workspace: they can be used
# by name, but do not appear in ls(), never overwrite a user object of the
# same name (a user object masks them instead), and disappear when the
# package is detached or unloaded.
getTablesEnv = function() {
    if (!(tablesEnvName %in% search())) {
        # attach() is the only way to add an entry to the search path. The
        # entry holds nothing but the tables the user explicitly loaded.
        attach(NULL, name = tablesEnvName, warn.conflicts = FALSE)
    }
    as.environment(tablesEnvName)
}

# Remove the tables environment from the search path (if it is there)
detachTablesEnv = function() {
    if (tablesEnvName %in% search()) {
        detach(tablesEnvName, character.only = TRUE)
    }
}

.onDetach = function(libpath) {
    detachTablesEnv()
}

# The tables can also be loaded without attaching the package (e.g. with
# MortalityTables::mortalityTables.load()), so .onDetach() is not always called
.onUnload = function(libpath) {
    detachTablesEnv()
}

# TRUE for a table object, or a list or array of table objects (NA entries,
# e.g. for missing combinations in an array of tables, are allowed)
isTableObject = function(x) {
    isTable = function(e) is(e, "mortalityTable")   # includes pension tables
    if (isTable(x)) {
        return(TRUE)
    }
    if ((is.list(x) || is.array(x)) && length(x) > 0) {
        return(all(vapply(x, function(e) isTable(e) || (length(e) == 1 && is.na(e)), FALSE)))
    }
    FALSE
}

# Record where a table (or each table of a list/array) was loaded from
setTableSource = function(x, source) {
    if (is(x, "mortalityTable")) {
        x@data$source = source
    } else if (is.list(x)) {
        for (i in seq_along(x)) {
            if (is(x[[i]], "mortalityTable")) {
                x[[i]]@data$source = source
            }
        }
    }
    x
}

# Evaluate one table definition script in its own environment and copy the
# tables it defines to 'envir'. Helper objects of the script (data frames,
# intermediate results) stay in the private environment. Functions defined by
# the script (e.g. damping functions stored in a table) keep that environment
# as their enclosure, so they still find the helpers they use.
# Returns the names of the copied tables.
loadTableScript = function(filename, source, envir = getTablesEnv()) {
    # The script sees all functions of MortalityTables (also if the package is
    # not attached) and, behind them, the global environment and the search path
    scriptEnv = new.env(parent = asNamespace("MortalityTables"))
    # Read with explicit encoding (required on Windows, otherwise UTF-8 strings
    # are broken), as sys.source() would do it
    lines = readLines(filename, encoding = "UTF-8", warn = FALSE)
    srcfile = srcfilecopy(filename, lines, file.mtime(filename), isFile = TRUE)
    exprs = parse(text = lines, srcfile = srcfile, keep.source = TRUE)
    for (i in seq_along(exprs)) {
        eval(exprs[i], envir = scriptEnv)
    }
    objs = mget(ls(scriptEnv), envir = scriptEnv)
    tables = objs[vapply(objs, isTableObject, FALSE)]
    tables = lapply(tables, setTableSource, source = source)
    list2env(tables, envir = envir)
    names(tables)
}


#' Load a named set of mortality tables provided by the \link{MortalityTables} package
#'
#' @param dataset The set(s) of life tables to be loaded. A list of all available
#'                data sets is provided by the function \code{\link{mortalityTables.list}}.
#'                Wildcards (*) are allowed to match and load multiple datasets.
#' @param package The package that contains the dataset in its \code{extdata/}
#'                directory. Defaults to all packages starting with names that
#'                start with "MortalityTables" or "PensionTables".
#'                Multiple packages can be given as a vector, even using regular expressions.
#'                This package is not automatically loaded. If a provided
#'                dataset needs its proving package loaded, it can do so explicitly.
#' @param prefix The prefix for the data sets (default is "MortalityTables").
#'
#' @details
#' The datasets are R scripts \code{extdata/[prefix]_[dataset].R} of all
#' installed packages whose name matches \code{package}. Loading a dataset
#' therefore runs R code shipped by these packages. Other directories with a
#' matching name in a library are ignored. If a
#' package is installed in several libraries, only the first copy in
#' \code{\link{.libPaths}()} is used, like \code{\link{library}} does. (With
#' \code{devtools::load_all()}, the scripts therefore come from the installed
#' copy of the package, so changed table definitions need to be installed
#' before they can be tested.)
#'
#' Each script is evaluated in its own environment. Only the tables it defines
#' (table objects, and lists or arrays of tables) are kept, in the environment
#' \code{"MortalityTables:tables"} on the search path (see \code{\link{search}()}),
#' which is created when the first dataset is loaded. Helper objects of the
#' scripts are not kept, and the user's workspace (the global environment) is
#' not changed. The tables can be used by name, but they are not listed by
#' \code{ls()} and not saved with the workspace. An object of the same name in
#' the workspace takes precedence over (masks) a loaded table.
#' The environment is removed when the package is detached or unloaded.
#'
#' Each loaded table records its origin in \code{table@data$source}: the
#' providing package, its version and the dataset.
#'
#' If a dataset cannot be loaded (e.g. because it needs a package that is not
#' installed) or is not found, it is skipped with a warning and the remaining
#' datasets are still loaded.
#'
#' @return The names of the loaded datasets (invisibly), e.g.
#'         \code{"Austria_Annuities_AVOe2005R"} for the tables of the AVOe 2005-R.
#'
#' @examples
#' mortalityTables.list()
#' mortalityTables.load("Austria_Annuities_*")
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' mortalityTables.load("*Annuities")
#' # The tables are in their own environment on the search path, not in the workspace:
#' head(ls("MortalityTables:tables"))
#' AVOe2005R.male@data$source
#' \dontrun{mortalityTables.load("MyCustomTable", package = c("MyCustomPackage"))}
#'
#' @export
mortalityTables.load = function(dataset, package = c("^MortalityTables", "^PensionTables"), prefix = "MortalityTables") {
    if (missing(dataset) || length(dataset) == 0) {
        stop("No datasets given to load the tables. Please list at least one dataset (or a corresponding pattern).")
    }

    # The installed extension packages; each one provides the scripts
    #   [package directory]/extdata/[prefix]_[dataset].R
    packs = findTablePackages(package)

    loadedSets = character()
    for (set in dataset) {
        files = Sys.glob(file.path(packs, "extdata", paste(prefix, "_", set, ".R", sep = "")))

        if (length(files) == 0) {
            warning(gettextf("Unable to locate the dataset %s in the package(s) %s.",
                             sQuote(set), paste(sQuote(package), collapse = ", ")),
                    call. = FALSE, domain = NA)
        }

        for (filename in files) {
            # The dataset name is the file name without prefix and extension
            setName = sub(paste0("^", prefix, "_(.*)\\.R$"), "\\1", basename(filename))
            # The providing package is the directory above extdata/
            packDir = dirname(dirname(filename))
            pkg = basename(packDir)
            source = c(package = pkg,
                       version = utils::packageDescription(pkg, lib.loc = dirname(packDir), fields = "Version"),
                       dataset = setName)
            # A dataset that fails to load (e.g. because it needs a package that
            # is not installed) is skipped with a warning, so that the remaining
            # datasets are still loaded
            loaded = tryCatch({
                loadTableScript(filename, source = source)
                TRUE
            }, error = function(e) {
                warning(gettextf("Skipping the tables in %s, which could not be loaded: %s",
                                 sQuote(filename), conditionMessage(e)),
                        call. = FALSE, domain = NA)
                FALSE
            })
            if (loaded) {
                loadedSets = c(loadedSets, setName)
            }
        }
    }
    invisible(unique(loadedSets))
}


#' Load a named set of pension tables provided by the \link{MortalityTables} package
#'
#' The tables are loaded like those of \code{\link{mortalityTables.load}}, into
#' the environment \code{"MortalityTables:tables"} on the search path.
#'
#' @param dataset The set of pension tables to be loaded. A list of all available
#'                data sets is provided by the function \code{\link{pensionTables.list}}.
#'                Wildcards (*) are allowed to match and load multiple datasets.
#' @param package The package that contains the dataset in its \code{extdata/}
#'                directory. Defaults to all packages starting with names that
#'                start with "MortalityTables" or "PensionTables".
#'                Multiple packages can be given as a vector, even using regular expressions.
#'
#' @return The names of the loaded datasets (invisibly), see
#'         \code{\link{mortalityTables.load}}.
#'
#' @examples
#' pensionTables.list()
#' pensionTables.load("USA_PensionPlan_RP2014")
#'
#' @export
pensionTables.load = function(dataset, package = c("^MortalityTables", "^PensionTables")) {
    mortalityTables.load(dataset = dataset, package = package, prefix = "PensionTables")
}
