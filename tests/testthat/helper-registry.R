## Offline mock of the Bioconductor registry for test_registry.R.
##
## local_registry_mock() points BiocPropagate at a fake host and answers every
## request from tests/testthat/fixtures/registry/. It returns an environment
## whose `urls` records each request made, so tests can count them.
##
## `overrides` maps a path (with query, relative to the host) to either an
## httr2 response or a string of JSON served with status 200.

registry_fixture <- function(file) {
    testthat::test_path("fixtures", "registry", file)
}

.registry_test_host <- "https://registry.test"

.registry_fixture_routes <- c(
    "packages/versions.json" = "versions.json",
    "api/v1/metadata/3.24/packages.json?repo=bioc" = "packages-3.24-bioc.json",
    "api/v1/metadata/3.24/packages.json?repo=data%2Fexperiment" =
        "packages-3.24-data-experiment.json",
    "packages/3.25/bioc/checks.json" = "checks-3.25-bioc.json",
    "api/v1/packages/release/limma" = "pkg-3.24-limma.json",
    "api/v1/packages/3.24/limma" = "pkg-3.24-limma.json",
    "api/v1/jobs/138739533044" = "job-138739533044.json",
    "builds/138739533044" = "builds-138739533044.json",
    "builds/138715569427" = "builds-138715569427.json",
    "checks/138739533044" = "checklog-138739533044.json"
)

json_response <- function(body, status = 200L) {
    httr2::response(
        status_code = status,
        headers = list(`Content-Type` = "application/json"),
        body = if (is.raw(body)) body else charToRaw(enc2utf8(body))
    )
}

local_registry_mock <- function(overrides = list(), env = parent.frame()) {
    log <- new.env(parent = emptyenv())
    log$urls <- character()
    withr::local_options(
        BiocPropagate.registry = .registry_test_host, .local_envir = env
    )
    httr2::local_mocked_responses(function(req) {
        log$urls <- c(log$urls, req$url)
        path <- sub(paste0("^", .registry_test_host, "/"), "", req$url)
        if (!is.null(overrides[[path]])) {
            resp <- overrides[[path]]
            if (is.character(resp))
                resp <- json_response(resp)
            return(resp)
        }
        file <- .registry_fixture_routes[path]
        if (is.na(file))
            return(json_response(read_fixture_raw("404.json"), 404L))
        json_response(read_fixture_raw(file))
    }, env = env)
    log
}

read_fixture_raw <- function(file) {
    path <- registry_fixture(file)
    readBin(path, "raw", file.size(path))
}

## a fixture, parsed, for building modified overrides
read_registry_fixture <- function(file) {
    jsonlite::fromJSON(registry_fixture(file), simplifyVector = FALSE)
}

## and back to JSON, keeping large integers (job ids) exact
to_registry_json <- function(x) {
    as.character(
        jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA)
    )
}
