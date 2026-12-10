## Offline tests use local_registry_mock() (helper-registry.R), which serves
## tests/testthat/fixtures/registry/ and records every request.

## --- biocCheckResults() and biocGateDecisions() -----------------------------

check_cols <- c(
    "Package", "pkgType", "config", "version", "r", "check", "time_s", "job",
    "commit", "gating", "published_version", "propagate",
    "failure_version", "failure_config", "failure_job"
)

test_that("biocCheckResults returns one row per package and config", {
    log <- local_registry_mock()
    res <- biocCheckResults("devel")
    expect_s3_class(res, "tbl_df")
    expect_identical(names(res), check_cols)
    expect_type(res$time_s, "double")
    expect_type(res$gating, "logical")
    expect_type(res$propagate, "logical")
    expect_type(res$job, "character")
    expect_true(all(grepl("^[0-9]+$", res$job[!is.na(res$job)])))
    expect_setequal(unique(res$Package), c("anansi", "BamScale", "limma"))
    expect_identical(attr(res, "version"), "3.25")
    expect_identical(attr(res, "pkgType"), "software")
    ## one versions.json lookup plus one checks.json
    expect_length(log$urls, 2L)
    expect_match(log$urls[2L], "/packages/3\\.25/bioc/checks\\.json$")
})

test_that("a package with no jobs still appears, with NA config", {
    log <- local_registry_mock()
    res <- biocCheckResults("devel", packages = "BamScale")
    expect_identical(nrow(res), 1L)
    expect_true(is.na(res$config))
    expect_true(is.na(res$check))
    expect_false(res$propagate)
    expect_true(is.na(res$published_version))
})

test_that("a newer failed build is reported in the failure columns", {
    log <- local_registry_mock()
    res <- biocCheckResults("devel", packages = c("anansi", "limma"))
    anansi <- res[res$Package == "anansi", ]
    expect_false(anyNA(anansi$failure_job))
    expect_match(anansi$failure_job[1L], "^[0-9]+$")
    expect_true(all(is.na(res$failure_job[res$Package == "limma"])))
})

test_that("checks = is used without a request", {
    log <- local_registry_mock()
    x <- BiocRegistry::biocChecksData("devel")
    expect_s3_class(x, "biocRegistryChecks")
    expect_output(print(x), "3.25: 3 software packages")
    n <- length(log$urls)
    expect_identical(n, 2L)
    res <- biocCheckResults(checks = x)
    gate <- biocGateDecisions(checks = x)
    expect_length(log$urls, n)
    expect_identical(attr(res, "version"), "3.25")
    expect_identical(attr(gate, "version"), "3.25")
    expect_error(biocCheckResults(checks = list()), "biocChecksData")
})

test_that("biocGateDecisions returns one row per package and rule", {
    log <- local_registry_mock()
    gate <- biocGateDecisions("devel")
    expect_identical(
        names(gate),
        c("Package", "pkgType", "version", "propagate", "rule", "ok",
          "detail", "decided_at")
    )
    expect_type(gate$ok, "logical")
    expect_s3_class(gate$decided_at, "POSIXct")
    expect_false(anyNA(gate$decided_at))
    bam <- gate[gate$Package == "BamScale", ]
    expect_false(unique(bam$propagate))
    expect_identical(bam$rule[!bam$ok], "deps")
    expect_identical(
        nrow(biocGateDecisions(checks = BiocRegistry::biocChecksData("devel"),
            packages = "none")),
        0L
    )
})

test_that("checks parsing tolerates null and extra fields", {
    ck <- read_registry_fixture("checks-3.25-bioc.json")
    ck$packages$limma$gate <- NULL
    ck$packages$limma$surprise <- list(a = 1)
    ck$packages$limma$jobs[[1L]]$gating <- NULL
    log <- local_registry_mock(overrides = list(
        "packages/3.25/bioc/checks.json" = to_registry_json(ck)
    ))
    x <- BiocRegistry::biocChecksData("devel")
    res <- biocCheckResults(checks = x, packages = "limma")
    expect_identical(names(res), check_cols)
    expect_true(all(is.na(res$propagate)))
    expect_true(is.na(res$gating[1L]))
    expect_identical(
        nrow(biocGateDecisions(checks = x, packages = "limma")), 0L
    )
})

## --- biocPkgRegistryInfo() --------------------------------------------------

test_that("biocPkgRegistryInfo returns and prints a package record", {
    log <- local_registry_mock()
    info <- biocPkgRegistryInfo("limma")
    expect_s3_class(info, "biocRegistryPkg")
    expect_identical(info$package, "limma")
    expect_identical(info$bioc_version, "3.24")
    expect_identical(info$current$version, "4.0.0")
    expect_length(log$urls, 1L)
    out <- capture.output(print(info))
    expect_match(out[1L], "limma \\(Bioconductor 3.24, bioc\\)")
    expect_true(any(grepl("published: 4.0.0 from r-universe", out)))
    expect_true(any(grepl("gate:\\s+4.0.0 propagates", out)))
    expect_true(any(grepl("failing:.*bioc-checks \\(ERROR\\)", out)))
})

test_that("biocPkgRegistryInfo gives NULL with a message on 404", {
    log <- local_registry_mock()
    expect_message(
        res <- biocPkgRegistryInfo("NotAPackage"), "no record of 'NotAPackage'"
    )
    expect_null(res)
    expect_error(biocPkgRegistryInfo("../jobs"), "single package name")
    expect_error(biocPkgRegistryInfo(c("a", "b")), "single package name")
    expect_length(log$urls, 1L)
})

test_that("biocPkgRegistryInfo propagates server errors", {
    log <- local_registry_mock(overrides = list(
        "api/v1/packages/release/limma" =
            json_response('{"error":"boom"}', 500L)
    ))
    expect_error(
        biocPkgRegistryInfo("limma"), class = "biocregistry_error"
    )
})

test_that("the live registry gives check results and gate decisions", {
    skip_if_registry_offline()
    x <- BiocRegistry::biocChecksData("release", "software")
    res <- biocCheckResults(checks = x, packages = "limma")
    expect_gt(nrow(res), 0L)
    gate <- biocGateDecisions(checks = x)
    expect_gt(nrow(gate), 1000L)
})
