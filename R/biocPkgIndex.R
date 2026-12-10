#' Bioconductor versions known to the registry (experimental)
#'
#' Lists every Bioconductor version in the registry's `versions.json`, with
#' its R version and its role. See [registry] for the registry's status and
#' configuration.
#'
#' @return A `tibble` with columns `version`, `r_minor` (the R `x.y` line)
#'   and `role` (`"release"`, `"devel"` or `NA`), sorted by version.
#'
#' @family registry
#'
#' @examples
#' biocRegistryVersions()
#' @export
biocRegistryVersions <- function() {
    x <- .registry_versions_json()
    versions <- x[["versions"]]
    res <- tibble::tibble(
        version = names(versions),
        r_minor = vapply(versions, .reg_chr, character(1L), "r_minor",
            USE.NAMES = FALSE),
        role = vapply(versions, .reg_chr, character(1L), "role",
            USE.NAMES = FALSE)
    )
    res[order(package_version(res[["version"]])), ]
}

.registry_index_scalars <- c(
    "Package", "Version", "Title", "Maintainer", "License", "BugReports",
    "URL", "git_branch"
)

.registry_index_flags <- c("hasREADME", "hasNEWS", "hasINSTALL", "hasLICENSE")

.registry_index_lists <- c(
    "Depends", "Imports", "LinkingTo", "Suggests", "Enhances", "biocViews",
    "dependsOnMe", "importsMe", "suggestsMe", "linksToMe"
)

## fetch packages.json for each repository, in parallel
.registry_packages <- function(version, repos) {
    path <- paste0("api/v1/metadata/", version, "/packages.json")
    res <- .registry_json_many(
        rep(path, length(repos)),
        lapply(unname(repos), function(r) list(repo = r))
    )
    ## an unknown version is caught by .registry_version(); NULL here means
    ## the repository has nothing published
    res <- lapply(res, function(x) if (is.null(x)) list() else x)
    names(res) <- names(repos)
    structure(
        res, class = "biocRegistryPackages", version = version, repos = repos
    )
}

.registry_packages_tbl <- function(records, pkgType, repo) {
    records <- unname(records)
    scalars <- lapply(
        stats::setNames(nm = .registry_index_scalars),
        function(f) vapply(records, .reg_chr, character(1L), f)
    )
    flags <- lapply(
        stats::setNames(nm = .registry_index_flags),
        function(f) vapply(records, .reg_lgl, logical(1L), f)
    )
    lists <- lapply(
        stats::setNames(nm = .registry_index_lists),
        function(f) lapply(records, .reg_chrv, f)
    )
    n <- length(records)
    tibble::as_tibble(c(
        scalars[c("Package", "Version")],
        list(pkgType = rep(pkgType, n), repo = rep(repo, n)),
        scalars[setdiff(.registry_index_scalars, c("Package", "Version"))],
        flags,
        lists
    ))
}

#' Bioconductor package index from the registry (experimental)
#'
#' Package metadata, dependencies and reverse dependencies for one
#' Bioconductor version, from the registry's `packages.json`: the file
#' bioconductor.org's package landing pages use. It is an alternative to
#' `BiocPkgTools::biocPkgList()` that needs one small request per repository
#' and no parsing of `VIEWS` files. See [registry] for the registry's status and
#' configuration.
#'
#' One request is sent per selected repository, all in parallel. Nothing is
#' cached; see the *Caching* section of [registry].
#'
#' The index lists the packages the registry currently publishes. A package
#' that the propagation gate blocked in this version, and that has no
#' earlier publication, is absent (see [biocGateDecisions()] for why), so
#' the index can have fewer packages than `BiocPkgTools::biocPkgList()`.
#'
#' Reverse dependencies (`dependsOnMe`, `importsMe`, `suggestsMe`,
#' `linksToMe`) list Bioconductor packages only; CRAN packages are not
#' included yet. The registry leaves out some `VIEWS` fields on purpose,
#' including `dependencyCount`, `Rank` and `NeedsCompilation`; they are not
#' returned.
#'
#' @param version `character(1)` A Bioconductor version (`"3.24"`),
#'   `"release"`, `"devel"` or a branch name (`"RELEASE_3_24"`).
#'
#' @param pkgType `character()` One or more of `"software"`,
#'   `"data-experiment"`, `"data-annotation"`, `"workflows"` and `"books"`.
#'   Defaults to all of them.
#'
#' @return A `tibble`, one row per package, with columns `Package`,
#'   `Version`, `pkgType`, `repo` (the registry's repository name), `Title`,
#'   `Maintainer`, `License`, `BugReports`, `URL`, `git_branch`, the logical
#'   `hasREADME`, `hasNEWS`, `hasINSTALL` and `hasLICENSE`, and the list
#'   columns `Depends`, `Imports`, `LinkingTo`, `Suggests`, `Enhances`,
#'   `biocViews`, `dependsOnMe`, `importsMe`, `suggestsMe` and `linksToMe`
#'   (each a `character()` vector, empty when absent). Missing values are
#'   `NA`. Attributes: `version` (a version number), `pkgType`,
#'   `source = "registry"` and `retrieved` (the time of the request).
#'
#' @family registry
#'
#' @examples
#' idx <- biocPkgIndex("release", "software")
#' idx[idx$Package == "limma", c("Package", "Version", "Maintainer")]
#' ## reverse dependencies
#' idx$importsMe[[match("limma", idx$Package)]]
#' @export
biocPkgIndex <- function(
    version = "release",
    pkgType = c(
        "software", "data-experiment", "data-annotation", "workflows", "books"
    )
) {
    repos <- .registry_pkgtypes(pkgType)
    version <- .registry_version(version)
    retrieved <- Sys.time()
    pkgs <- .registry_packages(version, repos)
    res <- do.call(vctrs::vec_rbind, unname(Map(
        .registry_packages_tbl, pkgs, names(repos), unname(repos)
    )))
    if (is.null(res) || !nrow(res))
        res <- .registry_packages_tbl(list(), character(), character())
    attr(res, "version") <- version
    attr(res, "pkgType") <- names(repos)
    attr(res, "source") <- "registry"
    attr(res, "retrieved") <- retrieved
    res
}
