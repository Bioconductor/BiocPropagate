# BiocPropagate 0.99.8

* Fixed the `no_gitlfs` gate, which failed every package whose `gitlfs` was
  `FALSE`, the default in `check_propagation()`. It now fails only when
  `gitlfs` is `TRUE`.
* Removed the r-universe pre-flight checks `valid_version()`,
  `is_incremental()`, `runiverse_status()` and `runiverse_ok()`. The
  propagation gates in `check_propagation()` cover the version-bump and
  check-status rules they applied to a locally installed package.
* `base64enc`, `BiocBaseUtils` and `rjsoncons` are no longer imported,
  `gh` is no longer suggested, and `jsonlite` moves to Suggests.
* `biocCheckResults()`, `biocGateDecisions()` and `biocPkgRegistryInfo()`
  move to the BiocRegistry package, which BiocPropagate no longer imports.
  `tibble` and `vctrs` are no longer imported, and `httr2` and `withr` are
  no longer suggested.

# BiocPropagate 0.99.7

* New, experimental functions built on the Bioconductor registry, read
  through the BiocRegistry package:
  * `biocCheckResults()` returns r-universe check results for whole
    repositories, one row per package and build configuration.
  * `biocGateDecisions()` returns the propagation gate's decision for each
    package and the rules behind it.
  * `biocPkgRegistryInfo()` summarises one package's registry record.
  * Both tables accept a `BiocRegistry::biocChecksData()` object as
    `checks =`, so the data are fetched once.
* `valid_version()` and `is_incremental()` are now documented.
* The vignette covers the registry functions and the r-universe pre-flight
  checks (`valid_version()`, `is_incremental()`, `runiverse_status()`).
