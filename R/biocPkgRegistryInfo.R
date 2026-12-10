#' One package's registry record (experimental)
#'
#' The registry's record of one package in one Bioconductor version: its
#' repository, current publication, publication history, latest gate
#' decisions and its entry in `checks.json`, so a package that is not
#' published says why. See [BiocRegistry::registry] for the registry's
#' status and configuration.
#'
#' @param pkg `character(1)` A package name (case sensitive).
#'
#' @inheritParams BiocRegistry::biocPkgIndex
#'
#' @return A list of class `biocRegistryPkg`, the parsed response, with
#'   elements `bioc_version`, `repo`, `package`, `current` (`NULL` when
#'   nothing is published), `history`, `decisions` and `checks`. Printing it
#'   shows a summary. `NULL`, with a message, when the registry has no
#'   record of the package in that version.
#'
#' @family registry
#'
#' @examples
#' info <- biocPkgRegistryInfo("limma")
#' info
#' info$current$version
#' @export
biocPkgRegistryInfo <- function(pkg, version = "release") {
    if (!is.character(pkg) || length(pkg) != 1L || is.na(pkg) ||
        !grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg))
        stop("'pkg' must be a single package name")
    if (length(version) != 1L || is.na(version))
        stop("'version' must be a single Bioconductor version")
    ## the endpoint resolves 'release' / 'devel' / branch names itself and
    ## the response carries the version number, so no versions.json lookup
    version <- as.character(version)
    res <- BiocRegistry::registryJSON(
        paste0("api/v1/packages/", version, "/", pkg)
    )
    if (is.null(res)) {
        message(
            "The Bioconductor registry has no record of '", pkg,
            "' in version '", version, "'"
        )
        return(invisible(NULL))
    }
    structure(res, class = c("biocRegistryPkg", "list"))
}

#' @export
print.biocRegistryPkg <- function(x, ...) {
    cur <- x[["current"]]
    checks <- x[["checks"]]
    gate <- checks[["gate"]]
    cat(
        "<biocRegistryPkg> ", x[["package"]], " (Bioconductor ",
        x[["bioc_version"]], ", ", x[["repo"]], ")\n", sep = ""
    )
    if (is.null(cur)) {
        cat("  published: nothing\n")
    } else {
        cat("  published: ", .reg_chr(cur, "version"), " from ",
            .reg_chr(cur, "origin"), "\n", sep = "")
        archs <- .reg_chrv(cur, "archs")
        cat("  archs:     ",
            if (length(archs)) paste(archs, collapse = ", ") else "none",
            "\n", sep = "")
    }
    if (is.null(gate)) {
        cat("  gate:      no decision\n")
    } else {
        failed <- Filter(function(r) isFALSE(r[["ok"]]), gate[["reasons"]])
        verdict <- if (isTRUE(gate[["propagate"]])) "propagates" else "blocked"
        cat("  gate:      ", .reg_chr(gate, "version"), " ", verdict, "\n",
            sep = "")
        for (r in failed)
            cat("             ", .reg_chr(r, "rule"), ": ",
                .reg_chr(r, "detail"), "\n", sep = "")
    }
    jobs <- checks[["jobs"]]
    status <- vapply(jobs, .reg_chr, character(1L), "check")
    bad <- status %in% c("ERROR", "FAIL", "FAILURE")
    cat("  failing:   ",
        if (any(bad))
            paste0(
                vapply(jobs[bad], .reg_chr, character(1L), "config"),
                " (", status[bad], ")", collapse = ", "
            )
        else if (!length(jobs)) "no builds"
        else "none",
        "\n", sep = "")
    failure <- checks[["failure"]]
    if (!is.null(failure))
        cat("  newer build failed: ", .reg_chr(failure, "version"), " on ",
            .reg_chr(failure, "config"), " (job ", .reg_job(failure), ")\n",
            sep = "")
    invisible(x)
}
