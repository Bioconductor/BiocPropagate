MANIFEST <- "https://github.com/jwokaty/manifest"

test_that(".get_exemptions returns character(0) if no exemptions", {
    expect_equal(character(0),
                 .get_exemptions("package3", "devel", manifest = MANIFEST))
    expect_equal("nonexistant_gate",
                 .get_exemptions("package4", "devel", manifest = MANIFEST))
})

test_that(".get_exemptions clones the branch and returns exemptions", {
    expect_equal(c("no_gitlfs"),
                 .get_exemptions("package2", "devel", manifest = MANIFEST))
    expect_equal(c("no_large_files", "no_secrets", "no_additional_repositories"),
                 .get_exemptions("package1", "devel", manifest = MANIFEST))
    expect_equal(c("no_large_files", "no_secrets"),
                 .get_exemptions("package1", "RELEASE_3_23", manifest = MANIFEST))
})

test_that(".bioc_branch_to_git_branch returns devel", {
    expect_equal("devel",
                 .bioc_branch_to_git_branch("devel"))
})

test_that(".bioc_branch_to_git_branch formats a release as RELEASE_X_Y", {
    local_mocked_bindings(
        .branch_bioc_version = function(branch) package_version("3.99")
    )
    expect_identical(.bioc_branch_to_git_branch("release"), "RELEASE_3_99")
})

test_that(".bioc_branch_to_git_branch maps 'release' to the current release", {
    skip_if_offline()
    map <- BiocManager:::.version_map()
    release <- map[["Bioc"]][match("release", map[["BiocStatus"]])]
    expected <- paste0("RELEASE_", gsub(".", "_", release, fixed = TRUE))
    expect_identical(.bioc_branch_to_git_branch("release"), expected)
})
