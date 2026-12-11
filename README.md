
# BiocPropagate

The purpose of this package is to consolidate propagation decisions
given the package build results in R Universe and Bioconductor
propagation criteria.

## Checking propagation

`check_propagation(args)` where `args` is a named list passing

| Element       | Required | Description                                       |
|---------------|----------|---------------------------------------------------|
| `package`     | x        | Package name                                      |
| `universe`    | x        | r-universe universe name                          |
| `jobs`        | x        | A data.frame of r-universe job data               |
| `source_path` | x        | Path to the extracted source package              |
| `gitlfs`      |          | true if package uses GIT LFS                      |
| `criteria`    |          | A criteria list, defaults to `default_criteria()` |

The `universe` determines the Bioconductor branch internally.
Bioconductor’s published package data is always fetched live.

## Design

The package has a default set of propagation criteria but can allow
additional criteria to be specified or excluded. There are two types of
criteria operating at different levels. Unlike platform criteria, such
as `status`, that independently evaluate the `R CMD check` result of the
package on a platform, gate criteria, such as `package_version` or
`no_remotes`, check for package-level problems that render the
propagation as `FALSE` for all platforms.

    GATES (once, package-level)
      vignettes, package_version, no_large_files, no_gitlfs,
      no_additional_repositories, no_remotes, no_secrets
            |
       any fail? -> every row's propagate = FALSE
            |
       all pass
            v
    PLATFORM CRITERIA (each _jobs row, independently)
      status, unsupported, platform_version
            |
       all pass -> that row's propagate = TRUE

The result of `check_propagation` is the `_jobs` data.frame with an
extra `propagate` column that is `TRUE`, `FALSE` or `NA` (see below).

### Details

- Unsupported platforms in `Config/Bioconductor/UnsupportedPlatforms`
  evaluate to `FALSE`
- In R Universe, vignettes are checked in the `source` job
- The package version for a platform is evaluated by the
  `platform_version` criteria to prevent a version from being propagated
  again
- OS-r_version-arch combinations not valid for a given Bioconductor
  branch evaluate to `NA`

#### Default criteria

``` r
library(BiocPropagate)

criteria <- default_criteria()
names(criteria$gates)
#> [1] "vignettes"                  "package_version"           
#> [3] "no_large_files"             "no_gitlfs"                 
#> [5] "no_additional_repositories" "no_remotes"                
#> [7] "no_secrets"
names(criteria$platform)
#> [1] "status"           "unsupported"      "platform_version"
```

#### Additional criteria

Additional criteria may be added. Gates may also be removed.

``` r
criteria <- default_criteria()

# Add
criteria <- register_criterion(
    criteria, "always_pass",
    function(pkg_data, branch, bioc_pkg_data, source_path)
        list(pass = TRUE, message = NA_character_),
        type = "gates"
    )
names(criteria$gates)

# Remove
criteria <- unregister_gates(criteria, "always_pass")
names(criteria$gates)
```

Packages granted exemptions from gate-level criteria can also be defined
in an exemptions.txt DCF file in the package manifest with the following
format:

    # manifest/exemptions.txt
    Package: package1
    Exemptions: no_large_files, no_remotes

    Package: package2
    Exemptions: no_remotes

Note: A deploy key should be provided to the organization building the
universe if the manifest is private.

## Example

We’ll do an example with live `_jobs` data from r-universe’s public JSON
API. `DESCRIPTION` is reconstructed from the same payload and the result
will be based on the default criteria and exemptions for
*[flowCore](https://bioconductor.org/packages/3.25/flowCore)*, which is
exempt from `no_large_files`.

``` r
library(BiocPropagate)

pkg <- jsonlite::fromJSON("https://bioc-release.r-universe.dev/api/packages/flowCore")

dir <- tempfile()
dir.create(dir)
writeLines(
    c(paste("Package:", pkg[["Package"]]), paste("Version:", pkg[["Version"]])),
    file.path(dir, "DESCRIPTION")
)

args <- list(
    package = pkg[["Package"]],
    universe = "bioc-release",
    jobs = pkg[["_jobs"]],
    gitlfs = ifelse("_gitlfs" %in% names(pkg), pkg[["_gitlfs"]], FALSE),
    source_path = dir
)

propagation <- check_propagation(args)
#> propagation check failed for flowCore -- gate 'package_version': version 2.26.0 is not a valid propagation over 2.26.0
print(propagation)
#>             job time                 config     r   check    artifact propagate
#> 1  138807806400  182            bioc-checks 4.6.2 WARNING 14969650972        NA
#> 2  138807806501  232      linux-devel-arm64 4.7.0 WARNING 14969905697        NA
#> 3  138807806512  308     linux-devel-x86_64 4.7.0 WARNING 14970030626        NA
#> 4  138807806428  223    linux-release-arm64 4.6.2 WARNING 14968114590     FALSE
#> 5  138807806382  355   linux-release-x86_64 4.6.2 WARNING 14968284894     FALSE
#> 6  138807806695  213     macos-oldrel-arm64 4.5.3 WARNING 14969311909        NA
#> 7  138807806593  338    macos-oldrel-x86_64 4.5.3 WARNING 14969002577        NA
#> 8  138807806594  235    macos-release-arm64 4.6.2 WARNING 14968633944     FALSE
#> 9  138807806637  403   macos-release-x86_64 4.6.2 WARNING 14969927422     FALSE
#> 10 138805081313  289                 source 4.6.2      OK 14969365436        NA
#> 11 138807806352  129           wasm-release 4.6.0    FAIL                    NA
#> 12 138807806658  432    windows-devel-arm64 4.7.0 WARNING 14968269962        NA
#> 13 138807806614  273   windows-devel-x86_64 4.7.0 WARNING 14969950713        NA
#> 14 138807806445  258  windows-oldrel-x86_64 4.5.3 WARNING 14970065437        NA
#> 15 138807806517  461  windows-release-arm64 4.6.2 WARNING 14968886874     FALSE
#> 16 138807806691  316 windows-release-x86_64 4.6.2 WARNING 14969216271     FALSE
```

## Decisions from the Bioconductor registry

`check_propagation()` evaluates the criteria locally. The Bioconductor
registry also records the decision its own propagation gate made for
each package; the `BiocRegistry` package reports it, with
`biocGateDecisions()`, `biocCheckResults()` and `biocPkgRegistryInfo()`.
