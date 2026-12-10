## Network gating for the test suite.
##
## Set BIOCPROPAGATE_NO_NETWORK=true to skip every test that needs the
## network:
##
##   BIOCPROPAGATE_NO_NETWORK=true Rscript -e 'devtools::test()'

network_disabled <- function() {
    isTRUE(as.logical(Sys.getenv("BIOCPROPAGATE_NO_NETWORK", "false")))
}

.registry_reachable_cache <- new.env(parent = emptyenv())

.registry_reachable <- function(timeout_sec = 5) {
    if (network_disabled() || !curl::has_internet())
        return(FALSE)
    if (!is.null(.registry_reachable_cache$ok))
        return(.registry_reachable_cache$ok)
    ok <- tryCatch({
        req <- httr2::request(
            paste0(BiocPropagate:::.registry_url(), "/packages/versions.json")
        )
        req <- httr2::req_options(req, timeout_ms = timeout_sec * 1000)
        req <- httr2::req_method(req, "HEAD")
        resp <- httr2::req_perform(req)
        httr2::resp_status(resp) < 400
    }, error = function(e) FALSE)
    .registry_reachable_cache$ok <- isTRUE(ok)
    .registry_reachable_cache$ok
}

## Skip a test unless the Bioconductor registry is reachable
skip_if_registry_offline <- function() {
    testthat::skip_on_cran()
    testthat::skip_if_not(
        .registry_reachable(), "the Bioconductor registry is not reachable"
    )
}
