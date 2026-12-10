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
#' installed), it is skipped with a warning and the remaining datasets are
#' still loaded.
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

    if (missing(dataset)) {
        warning("No datasets given to load mortality tables. Please list at least one dataset (or a corresponding pattern)")
    }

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
            warning(sprintf("Unable to locate dataset '%s' provided by the package(s) %s!", dataset, paste(c(package), collapse = " or ")));
        }

        loaded = FALSE
        for(filename in files) {
            # Taken from the definition of sys.source and adjusted to include the
            # encoding (required for Windows, otherwise UTF8-strings will be broken!)
            # A dataset that fails to load (e.g. because it needs a package that
            # is not installed) is skipped with a warning, so that the remaining
            # datasets are still loaded
            tryCatch({
                lines = readLines(filename, encoding = "UTF-8", warn = FALSE)
                srcfile = srcfilecopy(filename, lines, file.mtime(filename), isFile = TRUE)
                exprs = parse(text = lines, srcfile = srcfile, keep.source = TRUE)
                for (i in seq_along(exprs))
                    eval(exprs[i], envir = globalenv())
            }, error = function(e) {
                warning(sprintf("Skipping the tables in '%s', which could not be loaded:\n%s",
                                filename, conditionMessage(e)), call. = FALSE)
            })

            # sys.source(filename, envir = globalenv())
            loaded = TRUE

        }
        if (!loaded) {
            warning(sprintf("Unable to locate dataset '%s' provided by the %s package!", set, package));
        }
    }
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
#' @examples
#' pensionTables.list()
#' pensionTables.load("USA_PensionPlan_RP2014")
#'
#' @export
pensionTables.load = function(dataset, package = c("^MortalityTables", "^PensionTables")) {
    mortalityTables.load(dataset = dataset, package = package, prefix = "PensionTables")
}

