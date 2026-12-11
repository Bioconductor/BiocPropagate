#' BiocPropagate: check that Bioconductor packages propagate
#'
#' @description
#' A new version of a Bioconductor package reaches users only if it
#' *propagates*: it must build, pass its checks on the supported platforms,
#' carry a higher version than the one already published, and have its
#' dependencies available. BiocPropagate checks this.
#'
#' [check_propagation()] evaluates a package's r-universe jobs against
#' Bioconductor's propagation criteria: package-level gates (vignettes,
#' version, no large files, no `Remotes`, ...) and per-platform criteria. The
#' criteria can be changed with [register_criterion()] and
#' [unregister_gates()]; see [default_criteria()].
#'
#' To see the decision the Bioconductor registry made for a package that
#' has already been built, use `BiocRegistry::biocGateDecisions()`.
#'
#' @name BiocPropagate-package
#' @aliases BiocPropagate
"_PACKAGE"
