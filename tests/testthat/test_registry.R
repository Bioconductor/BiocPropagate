## Offline tests use local_registry_mock() (helper-registry.R), which serves
## tests/testthat/fixtures/registry/ and records every request.

## --- request layer ----------------------------------------------------------

test_that("the registry base URL is configurable", {
    withr::local_options(BiocPropagate.registry = NULL)
    withr::local_envvar(BIOCPROPAGATE_REGISTRY = NA)
    expect_identical(
        BiocPropagate:::.registry_url(),
        "https://bioc-registry-next.seandavi.workers.dev"
    )
    withr::local_envvar(BIOCPROPAGATE_REGISTRY = "https://env.example/")
    expect_identical(BiocPropagate:::.registry_url(), "https://env.example")
    withr::local_options(BiocPropagate.registry = "https://opt.example")
    expect_identical(BiocPropagate:::.registry_url(), "https://opt.example")
})

test_that("requests send a generic user agent", {
    req <- BiocPropagate:::.registry_request("packages/versions.json")
    expect_match(req$options$useragent, "^BiocPropagate/[0-9.]+$")
})

test_that(".registry_version resolves release, devel and branch names", {
    log <- local_registry_mock()
    expect_identical(BiocPropagate:::.registry_version("release"), "3.24")
    expect_identical(BiocPropagate:::.registry_version("devel"), "3.25")
    expect_identical(BiocPropagate:::.registry_version("RELEASE_3_24"), "3.24")
    expect_identical(BiocPropagate:::.registry_version("3.20"), "3.20")
    expect_identical(
        BiocPropagate:::.registry_version(package_version("3.24")), "3.24"
    )
    expect_error(
        BiocPropagate:::.registry_version("9.99"),
        "Unknown Bioconductor version '9.99'"
    )
    expect_error(BiocPropagate:::.registry_version(c("3.24", "3.25")), "single")
    expect_length(log$urls, 6L)
    expect_true(all(grepl("versions\\.json$", log$urls)))
})

test_that("a 404 gives NULL and other errors are classed conditions", {
    log <- local_registry_mock(overrides = list(
        "boom" = json_response('{"error":"database unavailable"}', 500L),
        "plain" = json_response("bad gateway", 502L)
    ))
    expect_null(BiocPropagate:::.registry_json("api/v1/packages/3.24/nope"))
    err <- expect_error(
        BiocPropagate:::.registry_json("boom"),
        class = "biocpropagate_registry_error"
    )
    expect_identical(err$status, 500L)
    expect_identical(err$url, "https://registry.test/boom")
    expect_match(conditionMessage(err), "HTTP 500")
    expect_match(conditionMessage(err), "database unavailable")
    err <- expect_error(
        BiocPropagate:::.registry_json("plain"),
        class = "biocpropagate_registry_error"
    )
    expect_identical(err$status, 502L)
})

test_that("a network failure is a classed condition with NA status", {
    withr::local_options(BiocPropagate.registry = "https://registry.test")
    httr2::local_mocked_responses(function(req) {
        stop(structure(
            class = c("httr2_failure", "httr2_error", "error", "condition"),
            list(message = "Could not resolve host", call = NULL)
        ))
    })
    err <- expect_error(
        BiocPropagate:::.registry_json("packages/versions.json"),
        class = "biocpropagate_registry_error"
    )
    expect_true(is.na(err$status))
    expect_match(conditionMessage(err), "could not reach")
})

test_that(".registry_json_many returns results in order, one request each", {
    log <- local_registry_mock()
    res <- BiocPropagate:::.registry_json_many(
        c("packages/versions.json", "api/v1/packages/3.24/nope",
          "api/v1/packages/release/limma")
    )
    expect_length(res, 3L)
    expect_identical(res[[1L]]$release, "3.24")
    expect_null(res[[2L]])
    expect_identical(res[[3L]]$package, "limma")
    expect_length(log$urls, 3L)
})

test_that("nothing is cached: identical calls repeat their request", {
    cache <- withr::local_tempdir()
    withr::local_envvar(R_USER_CACHE_DIR = cache)
    log <- local_registry_mock()
    BiocPropagate:::.registry_json("packages/versions.json")
    BiocPropagate:::.registry_json("packages/versions.json")
    expect_length(log$urls, 2L)
    expect_length(list.files(cache, recursive = TRUE, all.files = TRUE), 0L)
})

## --- biocRegistryVersions() and biocPkgIndex() ------------------------------

test_that("biocRegistryVersions lists versions with their roles", {
    log <- local_registry_mock()
    v <- biocRegistryVersions()
    expect_s3_class(v, "tbl_df")
    expect_identical(names(v), c("version", "r_minor", "role"))
    expect_type(v$r_minor, "character")
    expect_identical(v$version[v$role %in% "release"], "3.24")
    expect_identical(v$version[v$role %in% "devel"], "3.25")
    expect_false(is.unsorted(package_version(v$version)))
    expect_identical(v$version[1:2], c("1.6", "1.7"))
    expect_length(log$urls, 1L)
})

index_cols <- c(
    "Package", "Version", "pkgType", "repo", "Title", "Maintainer",
    "License", "BugReports", "URL", "git_branch",
    "hasREADME", "hasNEWS", "hasINSTALL", "hasLICENSE",
    "Depends", "Imports", "LinkingTo", "Suggests", "Enhances", "biocViews",
    "dependsOnMe", "importsMe", "suggestsMe", "linksToMe"
)

test_that("biocPkgIndex returns typed columns from packages.json", {
    log <- local_registry_mock()
    idx <- biocPkgIndex("release", "software")
    expect_s3_class(idx, "tbl_df")
    expect_identical(names(idx), index_cols)
    expect_identical(
        idx$Package, c("a4Base", "annotate", "BiocGenerics", "limma")
    )
    for (col in index_cols[1:10])
        expect_type(idx[[col]], "character")
    for (col in index_cols[11:14])
        expect_type(idx[[col]], "logical")
    for (col in index_cols[15:24]) {
        expect_type(idx[[col]], "list")
        expect_true(all(vapply(idx[[col]], is.character, logical(1L))))
    }
    expect_identical(unique(idx$pkgType), "software")
    expect_identical(unique(idx$repo), "bioc")
    limma <- idx[idx$Package == "limma", ]
    expect_identical(limma$Maintainer, "Gordon Smyth <smyth@wehi.edu.au>")
    expect_true("edgeR" %in% limma$dependsOnMe[[1L]])
    expect_true("a4Base" %in% limma$importsMe[[1L]])
    ## absent fields: NA scalars, empty vectors
    expect_identical(limma$LinkingTo[[1L]], character(0L))
    expect_identical(attr(idx, "version"), "3.24")
    expect_identical(attr(idx, "pkgType"), "software")
    expect_identical(attr(idx, "source"), "registry")
    expect_s3_class(attr(idx, "retrieved"), "POSIXct")
    ## one versions.json lookup plus one packages.json
    expect_length(log$urls, 2L)
    expect_match(log$urls[2L], "packages\\.json\\?repo=bioc$")
})

test_that("biocPkgIndex sends one request per repository and tags repo", {
    log <- local_registry_mock()
    idx <- biocPkgIndex("3.24", c("software", "data-experiment"))
    expect_length(log$urls, 3L)
    expect_setequal(
        sub(".*repo=", "", log$urls[-1L]), c("bioc", "data%2Fexperiment")
    )
    expect_identical(
        idx$repo[idx$Package %in% c("ALL", "airway")],
        rep("data/experiment", 2L)
    )
    expect_identical(
        idx$pkgType[idx$Package %in% c("ALL", "airway")],
        rep("data-experiment", 2L)
    )
    expect_identical(attr(idx, "pkgType"), c("software", "data-experiment"))
})

test_that("biocPkgIndex tolerates extra and missing fields", {
    pk <- read_registry_fixture("packages-3.24-bioc.json")
    pk$limma$SomeNewField <- list("x", "y")
    pk$limma$Maintainer <- NULL
    pk$limma$hasNEWS <- NULL
    pk$limma$importsMe <- NULL
    log <- local_registry_mock(overrides = list(
        "api/v1/metadata/3.24/packages.json?repo=bioc" = to_registry_json(pk)
    ))
    idx <- biocPkgIndex("release", "software")
    expect_identical(names(idx), index_cols)
    limma <- idx[idx$Package == "limma", ]
    expect_true(is.na(limma$Maintainer))
    expect_true(is.na(limma$hasNEWS))
    expect_identical(limma$importsMe[[1L]], character(0L))
})

test_that("biocPkgIndex returns an empty index for an empty repository", {
    log <- local_registry_mock(overrides = list(
        "api/v1/metadata/3.24/packages.json?repo=books" = "{}"
    ))
    idx <- biocPkgIndex("release", "books")
    expect_identical(nrow(idx), 0L)
    expect_identical(names(idx), index_cols)
})

test_that("biocPkgIndex rejects unknown versions and pkgTypes early", {
    log <- local_registry_mock()
    expect_error(biocPkgIndex("9.99", "software"), "Unknown Bioconductor")
    expect_error(biocPkgIndex("release", "cran"), "should be one of")
    expect_length(log$urls, 1L)
})

test_that("the live registry serves versions and a package index", {
    skip_if_registry_offline()
    v <- biocRegistryVersions()
    expect_true("release" %in% v$role)
    idx <- biocPkgIndex("release", "software")
    expect_gt(nrow(idx), 1000L)
})

## --- biocChecksData(), biocCheckResults() and biocGateDecisions() -----------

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
    x <- biocChecksData("devel")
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
        nrow(biocGateDecisions(checks = biocChecksData("devel"),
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
    x <- biocChecksData("devel")
    res <- biocCheckResults(checks = x, packages = "limma")
    expect_identical(names(res), check_cols)
    expect_true(all(is.na(res$propagate)))
    expect_true(is.na(res$gating[1L]))
    expect_identical(
        nrow(biocGateDecisions(checks = x, packages = "limma")), 0L
    )
})

## --- biocPkgRegistryInfo() and job helpers ----------------------------------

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
        biocPkgRegistryInfo("limma"), class = "biocpropagate_registry_error"
    )
})

test_that("job ids are validated before any request", {
    log <- local_registry_mock()
    expect_error(biocJob("12a"), "digits only")
    expect_error(biocJob("../logs/1"), "digits only")
    expect_error(biocJobCheckLog(c("1", "2")), "digits only")
    expect_error(biocJobBuildEnv(NA), "digits only")
    expect_error(biocJobDepsDiff(""), "digits only")
    expect_length(log$urls, 0L)
})

test_that("biocJob, biocJobCheckLog and biocJobBuildEnv read job files", {
    log <- local_registry_mock()
    job <- biocJob(138739533044)
    expect_identical(job$package, "limma")
    expect_identical(job$config, "linux-release-x86_64")
    expect_match(log$urls[1L], "/api/v1/jobs/138739533044$")

    chk <- biocJobCheckLog("138739533044")
    expect_type(chk, "character")
    expect_match(chk[1L], "using log directory")
    expect_type(biocJobCheckLog("138739533044", "00install.out"), "character")
    expect_error(
        biocJobCheckLog("138739533044", "nope.log"), "available: 00check.log"
    )

    env <- biocJobBuildEnv("138739533044")
    expect_identical(names(env), c("image", "repos", "deps"))
    expect_type(env$deps, "character")
    expect_false(is.null(names(env$deps)))
    expect_identical(env$deps[["Biostrings"]], "2.82.0")

    expect_error(biocJob("1"), "no record for job 1")
    expect_false(any(grepl("/logs/", log$urls)))
})

test_that("biocJobDepsDiff reports only changed versions", {
    log <- local_registry_mock()
    d <- biocJobDepsDiff("138739533044")
    expect_identical(names(d), c("package", "before", "after"))
    expect_identical(d$package, "Biostrings")
    expect_identical(d$before, "2.81.9")
    expect_identical(d$after, "2.82.0")
    expect_identical(attr(d, "last_pass"), "138715569427")
    expect_length(log$urls, 3L)
})

test_that("biocJobDepsDiff shows added and removed dependencies", {
    b <- read_registry_fixture("builds-138739533044.json")
    b$deps$newpkg <- "1.0"
    b$deps$rlang <- NULL
    log <- local_registry_mock(overrides = list(
        "builds/138739533044" = to_registry_json(b)
    ))
    d <- biocJobDepsDiff("138739533044")
    expect_identical(d$package, c("Biostrings", "newpkg", "rlang"))
    expect_true(is.na(d$before[d$package == "newpkg"]))
    expect_true(is.na(d$after[d$package == "rlang"]))
})

test_that("biocJobDepsDiff errors without a last_pass", {
    j <- read_registry_fixture("job-138739533044.json")
    j$last_pass <- NULL
    log <- local_registry_mock(overrides = list(
        "api/v1/jobs/138739533044" = to_registry_json(j)
    ))
    expect_error(biocJobDepsDiff("138739533044"), "no passing job")
})
