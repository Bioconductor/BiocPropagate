#' BiocPropagate: check that Bioconductor packages propagate
#'
#' @description
#' A new version of a Bioconductor package reaches users only if it
#' *propagates*: it must build, pass its checks on the supported platforms,
#' carry a higher version than the one already published, and have its
#' dependencies available. BiocPropagate checks this in three ways.
#'
#' [check_propagation()] evaluates a package's r-universe jobs against
#' Bioconductor's propagation criteria: package-level gates (vignettes,
#' version, no large files, no `Remotes`, ...) and per-platform criteria. The
#' criteria can be changed with [register_criterion()] and
#' [unregister_gates()]; see [default_criteria()].
#'
#' Before you push, [valid_version()], [is_incremental()],
#' [runiverse_status()] and [runiverse_ok()] compare a local package with its
#' build in the Bioconductor r-universe.
#'
#' After it builds, the Bioconductor registry reports the propagation gate's
#' decision and the rules behind it ([biocGateDecisions()]), per-platform
#' check results for a whole repository ([biocCheckResults()]) and one
#' package's record ([biocPkgRegistryInfo()]). These functions read the
#' registry through the BiocRegistry package, which also provides the package
#' index, build-job details and the registry's configuration; see
#' [BiocRegistry::registry].
#'
#' **The registry functions are experimental.** The registry is a shadow
#' deployment: nothing reads from it yet, its hostname will change, and
#' fields may be added to its responses.
#'
#' @name BiocPropagate-package
#' @aliases BiocPropagate
"_PACKAGE"
