# BiocPropagate 0.99.2

* New, experimental client for the Bioconductor registry (see `?registry`),
  merged from a BiocPkgTools branch:
  * `biocRegistryVersions()` lists Bioconductor versions and their roles.
  * `biocPkgIndex()` returns package metadata, dependencies and Bioconductor
    reverse dependencies.
  * `biocChecksData()`, `biocCheckResults()` and `biocGateDecisions()` return
    r-universe check results and the propagation gate's decisions for whole
    repositories.
  * `biocPkgRegistryInfo()` summarises one package's registry record.
  * `biocJob()`, `biocJobCheckLog()`, `biocJobBuildEnv()` and
    `biocJobDepsDiff()` inspect r-universe build jobs.
  * The base URL is set with the `BiocPropagate.registry` option or the
    `BIOCPROPAGATE_REGISTRY` environment variable. Nothing is cached.
* `valid_version()` and `is_incremental()` are now documented.
* Added a vignette and a test suite.
