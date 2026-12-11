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
