## fetch checks.json for each repository, in parallel
.registry_checks <- function(version, repos) {
    paths <- paste0("packages/", version, "/", unname(repos), "/checks.json")
    res <- .registry_json_many(paths)
    res <- lapply(res, function(x) {
        pkgs <- if (is.null(x)) list() else x[["packages"]]
        if (is.null(pkgs)) list() else pkgs
    })
    names(res) <- names(repos)
    structure(
        res, class = "biocRegistryChecks", version = version, repos = repos
    )
}

#' Check results and propagation decisions from the registry (experimental)
#'
#' Read the registry's `checks.json`: for each package, the r-universe
#' check result of every build configuration, the propagation (gate)
#' decision and the rules behind it, and any build of a newer commit that
#' failed. See [registry] for the registry's status and configuration.
#'
#' `biocCheckResults()` and `biocGateDecisions()` read the same file. To
#' get both without fetching it twice, fetch it once with
#' `biocChecksData()` and pass the result as `checks`:
#'
#' ```
#' x <- biocChecksData("release")
#' biocCheckResults(checks = x)
#' biocGateDecisions(checks = x)
#' ```
#'
#' When `checks` is given, no request is made and `version` and `pkgType`
#' are taken from it.
#'
#' @inheritParams biocPkgIndex
#'
#' @param pkgType `character()` One or more of `"software"`,
#'   `"data-experiment"`, `"data-annotation"`, `"workflows"` and `"books"`.
#'   Defaults to `"software"`. Several repositories are fetched in parallel.
#'
#' @param packages `character()` Package names to keep, or `NULL` (the
#'   default) for all packages.
#'
#' @param checks A `biocRegistryChecks` object from `biocChecksData()`, or
#'   `NULL` to fetch the data.
#'
#' @return `biocChecksData()`: a `biocRegistryChecks` object, the parsed
#'   `checks.json` of each repository, for `checks =`.
#'
#' @family registry
#'
#' @examples
#' x <- biocChecksData("release", "software")
#' res <- biocCheckResults(packages = "limma", checks = x)
#' res[, c("Package", "config", "check")]
#' gate <- biocGateDecisions(checks = x)
#' ## packages blocked from propagating, and why
#' gate[!gate$ok, c("Package", "rule", "detail")]
#' @export
biocChecksData <- function(version = "release", pkgType = "software") {
    repos <- .registry_pkgtypes(pkgType)
    version <- .registry_version(version)
    .registry_checks(version, repos)
}

.registry_checks_arg <- function(checks, version, pkgType) {
    if (is.null(checks))
        return(biocChecksData(version = version, pkgType = pkgType))
    if (!inherits(checks, "biocRegistryChecks"))
        stop("'checks' must be an object from biocChecksData()")
    checks
}

.registry_filter_pkgs <- function(entries, packages) {
    if (is.null(packages))
        return(entries)
    entries[names(entries) %in% packages]
}

.registry_check_rows <- function(entry, pkg, pkgType) {
    gate <- entry[["gate"]]
    failure <- entry[["failure"]]
    published <- entry[["published"]]
    jobs <- entry[["jobs"]]
    if (!length(jobs))
        jobs <- list(list())
    n <- length(jobs)
    tibble::tibble(
        Package = rep(pkg, n),
        pkgType = rep(pkgType, n),
        config = vapply(jobs, .reg_chr, character(1L), "config"),
        version = vapply(jobs, .reg_chr, character(1L), "version"),
        r = vapply(jobs, .reg_chr, character(1L), "r"),
        check = vapply(jobs, .reg_chr, character(1L), "check"),
        time_s = vapply(jobs, .reg_num, numeric(1L), "time_s"),
        job = vapply(jobs, .reg_job, character(1L)),
        commit = vapply(jobs, .reg_chr, character(1L), "commit"),
        gating = vapply(jobs, .reg_lgl, logical(1L), "gating"),
        published_version = rep(.reg_chr(published, "version"), n),
        propagate = rep(.reg_lgl(gate, "propagate"), n),
        failure_version = rep(.reg_chr(failure, "version"), n),
        failure_config = rep(.reg_chr(failure, "config"), n),
        failure_job = rep(.reg_job(failure), n)
    )
}

#' @rdname biocChecksData
#'
#' @return `biocCheckResults()`: a `tibble`, one row per package and build
#'   configuration, with columns `Package`, `pkgType`, `config`, `version`
#'   (the version built), `r`, `check` (`"OK"`, `"NOTE"`, `"WARNING"`,
#'   `"ERROR"`, ...), `time_s`, `job` (the r-universe job id, as
#'   character), `commit`, `gating` (whether the configuration counts for
#'   propagation), `published_version` (`NA` when nothing is published),
#'   `propagate` (the gate's decision, `NA` when there is none), and
#'   `failure_version`, `failure_config` and `failure_job`, which describe a
#'   build of a newer commit that failed (`NA` when there is none). A package
#'   with no builds, e.g. because its source build failed, has one row with
#'   `NA` `config` and `check`. Attributes: `version` and `pkgType`.
#'
#' @export
biocCheckResults <- function(
    version = "release", pkgType = "software", packages = NULL, checks = NULL
) {
    checks <- .registry_checks_arg(checks, version, pkgType)
    repos <- attr(checks, "repos")
    rows <- Map(
        function(entries, pkgType) {
            entries <- .registry_filter_pkgs(entries, packages)
            if (!length(entries))
                return(list())
            Map(.registry_check_rows, entries, names(entries), pkgType)
        },
        unclass(checks), names(repos)
    )
    res <- do.call(
        vctrs::vec_rbind, unlist(rows, recursive = FALSE, use.names = FALSE)
    )
    if (is.null(res) || !nrow(res))
        res <- .registry_check_rows(list(), character(), character())[0L, ]
    attr(res, "version") <- attr(checks, "version")
    attr(res, "pkgType") <- names(repos)
    res
}

.registry_gate_rows <- function(entry, pkg, pkgType) {
    gate <- entry[["gate"]]
    reasons <- gate[["reasons"]]
    n <- length(reasons)
    tibble::tibble(
        Package = rep(pkg, n),
        pkgType = rep(pkgType, n),
        version = rep(.reg_chr(gate, "version"), n),
        propagate = rep(.reg_lgl(gate, "propagate"), n),
        rule = vapply(reasons, .reg_chr, character(1L), "rule"),
        ok = vapply(reasons, .reg_lgl, logical(1L), "ok"),
        detail = vapply(reasons, .reg_chr, character(1L), "detail"),
        decided_at = .reg_time(rep(.reg_chr(gate, "decided_at"), n))
    )
}

#' @rdname biocChecksData
#'
#' @return `biocGateDecisions()`: a `tibble`, one row per package and gate
#'   rule, with columns `Package`, `pkgType`, `version` (the version the
#'   gate decided on), `propagate` (the decision), `rule`, `ok` (whether the
#'   rule passed), `detail` and `decided_at` (`POSIXct`, UTC). Packages
#'   without a gate decision have no rows. Attributes: `version` and
#'   `pkgType`.
#'
#' @export
biocGateDecisions <- function(
    version = "release", pkgType = "software", packages = NULL, checks = NULL
) {
    checks <- .registry_checks_arg(checks, version, pkgType)
    repos <- attr(checks, "repos")
    rows <- Map(
        function(entries, pkgType) {
            entries <- .registry_filter_pkgs(entries, packages)
            if (!length(entries))
                return(list())
            Map(.registry_gate_rows, entries, names(entries), pkgType)
        },
        unclass(checks), names(repos)
    )
    res <- do.call(
        vctrs::vec_rbind, unlist(rows, recursive = FALSE, use.names = FALSE)
    )
    if (is.null(res) || !nrow(res))
        res <- .registry_gate_rows(list(), character(), character())
    attr(res, "version") <- attr(checks, "version")
    attr(res, "pkgType") <- names(repos)
    res
}

#' @export
print.biocRegistryChecks <- function(x, ...) {
    n <- vapply(unclass(x), length, integer(1L))
    cat(
        "<biocRegistryChecks> Bioconductor ", attr(x, "version"), ": ",
        paste0(n, " ", names(n), collapse = ", "), " packages\n",
        sep = ""
    )
    invisible(x)
}
