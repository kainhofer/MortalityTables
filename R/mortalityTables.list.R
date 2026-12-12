#' List all available sets of life tables provided by the \link[MortalityTables]{MortalityTables-package} package
#' An existing life table can then be loaded with \link{mortalityTables.load}.
#'
#' @param pattern Restrict the results only to life table sets that match the pattern with wildcards (default: "*" to show all sets)
#' @param package The package that contains the desired dataset in its \code{extdata/}
#'                directory. Defaults to the "MortalityTables" package.
#'                Multiple packages can be given as a vector, even using regular expressions.
#' @param prefix The file prefix, defaults to MortalityTables. Can be overridden to list other types of files, like "PensionTables"
#'
#' @examples
#' mortalityTables.list()
#' mortalityTables.list("Austria_*")
#' mortalityTables.list("*Annuities")
#' mortalityTables.list(package = c("MyCustomPackage"))
#'
#' @export
mortalityTables.list = function(pattern = "*", package = c("^MortalityTables", "^PensionTables"), prefix = "MortalityTables") {
    # The datasets are the files [package directory]/extdata/[prefix]_[name].R
    # of the installed extension packages; return all [name] parts
    packs = findTablePackages(package)
    res = c()
    for (p in pattern) {
        files = Sys.glob(file.path(packs, "extdata", paste(prefix, "_", p, ".R", sep = "")))
        # Extract the name, i.e. everything after the prefix and without the .R:
        res = c(res, gsub(paste('^', prefix, '_(.*).R$', sep = ""), '\\1', basename(files)))
    }
    unique(res)
}

# The directories of the packages whose name matches one of the regular
# expressions in 'package'.
findTablePackages = function(package) {
    candidates = unique(list.files(.libPaths(), paste(package, collapse = "|")))
    # Like library(), find.package() uses the first copy of a package along
    # .libPaths() and skips directories that are not packages. (With an
    # explicit lib.loc, it also ignores a package loaded by
    # devtools::load_all() from its source directory.)
    find.package(candidates, lib.loc = .libPaths(), quiet = TRUE)
}

#' List all available sets of pension tables provided by the \link[MortalityTables]{MortalityTables-package} package
#' An existing pension table can then be loaded with \link{pensionTables.load}.
#'
#' @param pattern Restrict the results only to pension table sets that match the pattern with wildcards (default: "*" to show all sets)
#' @param package The package that contains the desired dataset in its \code{extdata/}
#'                directory. Defaults to the "MortalityTables" package.
#'                Multiple packages can be given as a vector, even using regular expressions.
#'
#' @examples
#' pensionTables.list()
#' pensionTables.list("USA_*")
#' pensionTables.list(package = c("MyCustomPackage"))
#'
#' @export
pensionTables.list = function(pattern = "*", package = c("^MortalityTables", "^PensionTables")) {
    mortalityTables.list(pattern = pattern, package = package, prefix = "PensionTables")
}
