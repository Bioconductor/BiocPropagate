.registry_job_id <- function(job) {
    if (is.numeric(job) && length(job) == 1L && !is.na(job))
        job <- formatC(job, format = "f", digits = 0)
    if (!is.character(job) || length(job) != 1L || is.na(job) ||
        !grepl("^[0-9]+$", job))
        stop("'job' must be a single r-universe job id (digits only)")
    job
}

.registry_job_fetch <- function(prefix, job, what) {
    res <- .registry_json(paste0(prefix, "/", job))
    if (is.null(res))
        stop("The Bioconductor registry has no ", what, " for job ", job)
    res
}

#' r-universe build jobs in the registry (experimental)
#'
#' The registry keeps a record of each r-universe build job it has seen:
#' the job's result, its sibling jobs (the other configurations built from
#' the same commit), the last job of the same configuration that passed,
#' the check logs and the versions of the packages it was built against.
#' Job ids appear in the `job` column of [biocCheckResults()]. See
#' [registry] for the registry's status and configuration.
#'
#' No function here downloads the full build log, which can be hundreds of
#' MB; it is at `<registry>/logs/<job>`, with `<registry>` the URL in the
#' *Base URL* section of [registry].
#'
#' @param job `character(1)` An r-universe job id, digits only. A whole
#'   number is accepted too.
#'
#' @return `biocJob()`: a list, the job's record, with elements including
#'   `package`, `version`, `config`, `r`, `check`, `commit`, `siblings` and
#'   `last_pass` (`NULL` when no job of this configuration has passed).
#'
#' @family registry
#'
#' @examples
#' res <- biocCheckResults(packages = "limma")
#' job <- res$job[res$config %in% "linux-release-x86_64"][1]
#' biocJob(job)$check
#' head(biocJobCheckLog(job))
#' head(biocJobBuildEnv(job)$deps)
#' biocJobDepsDiff(job)
#' @export
biocJob <- function(job) {
    job <- .registry_job_id(job)
    .registry_job_fetch("api/v1/jobs", job, "record")
}

#' @rdname biocJob
#'
#' @param file `character(1)` The name of a captured file, such as
#'   `"00check.log"` (the default), `"00install.out"` or a test's `.Rout`.
#'
#' @return `biocJobCheckLog()`: a `character()` vector, the lines of `file`.
#'   The error message lists the available files when `file` is not one of
#'   them.
#'
#' @export
biocJobCheckLog <- function(job, file = "00check.log") {
    job <- .registry_job_id(job)
    logs <- .registry_job_fetch("checks", job, "check logs")
    if (is.null(logs[[file]]))
        stop(
            "Job ", job, " has no '", file, "'; available: ",
            paste(names(logs), collapse = ", ")
        )
    strsplit(logs[[file]], "\n", fixed = TRUE)[[1L]]
}

#' @rdname biocJob
#'
#' @return `biocJobBuildEnv()`: a list with `image` (the container image),
#'   `repos` (`character()`, the repositories used) and `deps` (a named
#'   `character()` vector of package versions, named by package).
#'
#' @export
biocJobBuildEnv <- function(job) {
    job <- .registry_job_id(job)
    env <- .registry_job_fetch("builds", job, "build environment")
    deps <- env[["deps"]]
    list(
        image = .reg_chr(env, "image"),
        repos = .reg_chrv(env, "repos"),
        deps = if (length(deps))
            vapply(deps, function(v) as.character(v[[1L]]), character(1L))
        else
            stats::setNames(character(0L), character(0L))
    )
}

#' @rdname biocJob
#'
#' @return `biocJobDepsDiff()`: a `tibble` with columns `package`, `before`
#'   (the version in the job's `last_pass` job) and `after` (the version in
#'   `job`), one row per dependency whose version changed, was added
#'   (`before` is `NA`) or was removed (`after` is `NA`). It is empty when
#'   nothing changed; an error when the job has no `last_pass`.
#'
#' @export
biocJobDepsDiff <- function(job) {
    job <- .registry_job_id(job)
    rec <- biocJob(job)
    last <- .reg_job(rec[["last_pass"]])
    if (is.na(last))
        stop("Job ", job, " has no passing job of the same configuration ",
            "to compare with")
    after <- biocJobBuildEnv(job)$deps
    before <- biocJobBuildEnv(last)$deps
    pkgs <- sort(union(names(before), names(after)))
    res <- tibble::tibble(
        package = pkgs,
        before = unname(before[pkgs]),
        after = unname(after[pkgs])
    )
    changed <- is.na(res$before) | is.na(res$after) | res$before != res$after
    res <- res[changed, ]
    attr(res, "job") <- job
    attr(res, "last_pass") <- last
    res
}
