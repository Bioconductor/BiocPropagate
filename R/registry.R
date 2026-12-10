#' BiocPropagate: check that Bioconductor packages propagate
#'
#' @description
#' A new version of a Bioconductor package reaches users only if it
#' *propagates*: it must build, pass its checks on the supported platforms,
#' carry a higher version than the one already published, and have its
#' dependencies available. BiocPropagate checks this in two ways.
#'
#' Before you push, [valid_version()], [is_incremental()],
#' [runiverse_status()] and [runiverse_ok()] compare a local package with its
#' build in the Bioconductor r-universe.
#'
#' After it builds, the Bioconductor registry (`registry-next`) reports the
#' propagation gate's decision and the rules behind it
#' ([biocGateDecisions()]), per-platform check results for a whole repository
#' ([biocCheckResults()]), the package index with reverse dependencies
#' ([biocPkgIndex()]), one package's record ([biocPkgRegistryInfo()]) and
#' build-job details ([biocJob()]).
#'
#' **The registry functions are experimental.** The registry is a shadow
#' deployment: nothing reads from it yet, its hostname will change, and
#' fields may be added to its responses.
#'
#' @section Registry base URL:
#' The registry's base URL is taken, in order, from
#' * the `BiocPropagate.registry` option,
#' * the `BIOCPROPAGATE_REGISTRY` environment variable,
#' * the default, `https://bioc-registry-next.seandavi.workers.dev`.
#'
#' @section Versions:
#' Every function's `version` accepts a Bioconductor version number
#' (`"3.24"`), `"release"`, `"devel"` or a branch name (`"RELEASE_3_24"`).
#' It is resolved to a number with the registry's `versions.json`, and the
#' number is stored in the result's `"version"` attribute.
#'
#' @section Caching:
#' The registry client caches nothing: no HTTP cache, no `BiocFileCache`, no
#' memoisation. Every call fetches current data. The files are small (a few
#' MB at most) and parse in well under a second.
#'
#' To avoid fetching a file twice:
#' * fetch check results once with [biocChecksData()] and pass the result as
#'   `checks =` to [biocCheckResults()] and [biocGateDecisions()];
#' * long-running consumers, such as Shiny apps, should cache results
#'   themselves (e.g. with `shiny::bindCache()`), where the right lifetime
#'   is known.
#'
#' @section Errors:
#' An HTTP error other than 404, or a network failure, raises an error of
#' class `biocpropagate_registry_error` with fields `status` (`NA` for a
#' network failure) and `url`.
#'
#' @seealso [biocRegistryVersions()], [biocPkgIndex()], [biocChecksData()],
#'   [biocCheckResults()], [biocGateDecisions()], [biocPkgRegistryInfo()],
#'   [biocJob()]
#'
#' @name BiocPropagate-package
#' @aliases BiocPropagate registry biocpropagate_registry_error
"_PACKAGE"

.registry_default_url <- "https://bioc-registry-next.seandavi.workers.dev"

.registry_url <- function() {
    env <- Sys.getenv("BIOCPROPAGATE_REGISTRY", "")
    if (!nzchar(env))
        env <- .registry_default_url
    url <- getOption("BiocPropagate.registry", env)
    sub("/+$", "", url)
}

## pkgType (the vocabulary BiocPkgTools uses) -> registry repository
.registry_repos <- c(
    "software" = "bioc",
    "data-experiment" = "data/experiment",
    "data-annotation" = "data/annotation",
    "workflows" = "workflows",
    "books" = "books"
)

.registry_abort <- function(
    message, status = NA_integer_, url = NA_character_
) {
    cond <- structure(
        class = c("biocpropagate_registry_error", "error", "condition"),
        list(message = message, call = NULL, status = status, url = url)
    )
    stop(cond)
}

.registry_request <- function(path, query = list()) {
    req <- httr2::request(paste0(.registry_url(), "/", path))
    if (length(query))
        req <- do.call(httr2::req_url_query, c(list(req), query))
    req <- httr2::req_user_agent(
        req,
        paste0("BiocPropagate/", utils::packageVersion("BiocPropagate"))
    )
    req <- httr2::req_timeout(req, 60)
    req <- httr2::req_retry(
        req,
        max_tries = 3,
        is_transient = function(resp)
            httr2::resp_status(resp) %in% c(429L, 503L)
    )
    httr2::req_error(req, is_error = function(resp) FALSE)
}

## turn a response (or the error from performing a request) into parsed JSON,
## NULL for a 404, or a biocpropagate_registry_error
.registry_parse <- function(resp, req) {
    url <- req$url
    if (inherits(resp, "error"))
        .registry_abort(
            paste0(
                "could not reach the Bioconductor registry at ", url, ": ",
                conditionMessage(resp)
            ),
            url = url
        )
    status <- httr2::resp_status(resp)
    if (identical(status, 404L))
        return(NULL)
    if (status >= 400L) {
        detail <- tryCatch(
            jsonlite::fromJSON(httr2::resp_body_string(resp))[["error"]],
            error = function(e) NULL
        )
        .registry_abort(
            paste0(
                "Bioconductor registry request failed (HTTP ", status, "): ",
                url,
                if (is.character(detail) && length(detail))
                    paste0("\n  ", detail[[1L]])
            ),
            status = status, url = url
        )
    }
    jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
}

.registry_json <- function(path, query = list()) {
    req <- .registry_request(path, query)
    resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
    .registry_parse(resp, req)
}

## several requests, sent in parallel; results in the order of `paths`
.registry_json_many <- function(paths, queries = NULL) {
    if (is.null(queries))
        queries <- rep(list(list()), length(paths))
    if (length(paths) == 1L)
        return(list(.registry_json(paths[[1L]], queries[[1L]])))
    reqs <- Map(.registry_request, paths, queries)
    resps <- httr2::req_perform_parallel(
        unname(reqs), on_error = "continue", progress = FALSE
    )
    Map(.registry_parse, resps, unname(reqs))
}

.registry_versions_json <- function() {
    x <- .registry_json("packages/versions.json")
    if (is.null(x))
        .registry_abort(
            "the Bioconductor registry has no versions.json", status = 404L,
            url = paste0(.registry_url(), "/packages/versions.json")
        )
    x
}

## resolve 'release', 'devel', 'RELEASE_3_24' or '3.24' to a version number
.registry_version <- function(version, versions = .registry_versions_json()) {
    if (length(version) != 1L || is.na(version))
        stop("'version' must be a single Bioconductor version")
    version <- as.character(version)
    if (version %in% c("release", "devel"))
        return(as.character(versions[[version]]))
    if (grepl("^RELEASE_[0-9]+_[0-9]+$", version))
        version <- gsub("_", ".", sub("^RELEASE_", "", version))
    known <- names(versions[["versions"]])
    if (!version %in% known)
        stop(
            "Unknown Bioconductor version '", version, "'; the registry knows ",
            "'release', 'devel' and ", known[1L], " to ", utils::tail(known, 1L)
        )
    version
}

## pkgType values -> named registry repositories
.registry_pkgtypes <- function(pkgType) {
    pkgType <- match.arg(pkgType, names(.registry_repos), several.ok = TRUE)
    .registry_repos[unique(pkgType)]
}

## --- small extractors for parsed JSON (lists) --------------------------------

.reg_chr <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]])
}

.reg_lgl <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA else as.logical(v[[1L]])
}

.reg_num <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA_real_ else as.numeric(v[[1L]])
}

.reg_chrv <- function(x, field) {
    v <- x[[field]]
    if (is.null(v))
        return(character(0L))
    as.character(unlist(v, use.names = FALSE))
}

## job ids are larger than .Machine$integer.max; keep them as digit strings
.reg_job <- function(x, field = "job") {
    v <- x[[field]]
    if (is.null(v) || !length(v))
        return(NA_character_)
    v <- v[[1L]]
    if (is.numeric(v)) formatC(v, format = "f", digits = 0) else as.character(v)
}

.reg_time <- function(x) {
    x[!nzchar(x)] <- NA_character_
    as.POSIXct(
        sub("(\\.[0-9]+)?(Z|[+-]00:?00)$", "", x),
        format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"
    )
}
