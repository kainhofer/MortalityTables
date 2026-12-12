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
#' installed packages matching \code{package}. If a package is installed in
#' several libraries, only the first copy in \code{\link{.libPaths}()} is used,
#' like \code{\link{library}} does. (With \code{devtools::load_all()}, the
#' scripts therefore come from the installed copy of the package, so changed
#' table definitions need to be installed before they can be tested.)
#'
#' If a dataset cannot be loaded (e.g. because it needs a package that is not
#' installed) or is not found, it is skipped with a warning and the remaining
#' datasets are still loaded.
#'
#' @return The names of the loaded datasets (invisibly), e.g.
#'         \code{"Austria_Annuities_AVOe2005R"} for the tables of the AVOe 2005-R.
#'         The tables themselves are created in the global environment.
#'
#' @examples
#' mortalityTables.list()
#' mortalityTables.load("Austria_Annuities_*")
#' mortalityTables.load("Austria_Annuities_AVOe2005R")
#' mortalityTables.load("*Annuities")
#' \dontrun{mortalityTables.load("MyCustomTable", package = c("MyCustomPackage"))}
#'
#' @export
mortalityTables.load = function(dataset, package = c("^MortalityTables", "^PensionTables"), prefix = "MortalityTables") {
    # TODO: Generalize lib.loc to a function parameter

    # We want all files that are of the following form:
    #   [LIBDIR]/MortalityTables*/extdata/[PREFIX]_[NAME].R
    # where [NAME] matches the dataset argument and load them

    if (missing(dataset) || length(dataset) == 0) {
        stop("No datasets given to load the tables. Please list at least one dataset (or a corresponding pattern).")
    }

    loadedSets = character()
    for (set in dataset) {
        lib.loc <- .libPaths()
        # Get a list of all directories under lib.loc for MortalityTables / PensionTable extensions packages
        # (list each library separately: list.files() would sort the results of
        # several directories alphabetically instead of keeping their order)
        packs = unlist(lapply(lib.loc, function(lib) {
            unlist(lapply(package, FUN = function(p) { list.files(lib, p, full.names = TRUE)}))
        }))
        # Use only the first copy of each package (in the order of .libPaths()),
        # like library() does, so an older copy in another library is ignored
        packs = packs[!duplicated(basename(packs))]
        # From those directories, list all extdata/[prefix]_[set].R files
        files = Sys.glob(file.path(packs, "extdata", paste(prefix, "_", set, ".R", sep = "")))

        if (length(files) == 0) {
            warning(gettextf("Unable to locate the dataset %s in the package(s) %s.",
                             sQuote(set), paste(sQuote(package), collapse = ", ")),
                    call. = FALSE, domain = NA)
        }

        for (filename in files) {
            # Taken from the definition of sys.source and adjusted to include the
            # encoding (required for Windows, otherwise UTF8-strings will be broken!)
            # A dataset that fails to load (e.g. because it needs a package that
            # is not installed) is skipped with a warning, so that the remaining
            # datasets are still loaded
            loaded = tryCatch({
                lines = readLines(filename, encoding = "UTF-8", warn = FALSE)
                srcfile = srcfilecopy(filename, lines, file.mtime(filename), isFile = TRUE)
                exprs = parse(text = lines, srcfile = srcfile, keep.source = TRUE)
                for (i in seq_along(exprs))
                    eval(exprs[i], envir = globalenv())
                TRUE
            }, error = function(e) {
                warning(gettextf("Skipping the tables in %s, which could not be loaded: %s",
                                 sQuote(filename), conditionMessage(e)),
                        call. = FALSE, domain = NA)
                FALSE
            })
            if (loaded) {
                # The dataset name is the file name without prefix and extension
                loadedSets = c(loadedSets, sub(paste0("^", prefix, "_(.*)\\.R$"), "\\1", basename(filename)))
            }
        }
    }
    invisible(unique(loadedSets))
}


#' Load a named set of pension tables provided by the \link{MortalityTables} package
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

