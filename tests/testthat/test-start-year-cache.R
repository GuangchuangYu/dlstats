test_that("cran_stats() uses a start year that is set after the first query", {
    old <- options(dlstats_cran_start_year = NULL)
    on.exit(options(old))
    # one row per queried month
    local_mocked_bindings(
        get_start_year = function(pkg, ...) getOption("dlstats_cran_start_year", 2024),
        fromJSON = function(...) data.frame(start = "2020-01-01", end = "2020-01-31",
                                            downloads = 1L, package = "startYearPkg"))
    before <- cran_stats("startYearPkg", progress = FALSE)
    set_cran_start_year(2022)
    after <- cran_stats("startYearPkg", progress = FALSE)
    expect_equal(nrow(after), nrow(before) + 24L)
})

test_that("set_cran_start_year() keeps cached Bioconductor stats", {
    old <- options(dlstats_cran_start_year = NULL)
    on.exit(options(old))
    dlstats_cache(data.frame(start = as.Date("2020-01-01"), end = as.Date("2020-01-31"),
                             Nb_of_downloads = 2L, package = factor("startYearBioc")),
                  "bioc:Software")
    set_cran_start_year(2022)
    expect_equal(nrow(get_from_cache("startYearBioc", "bioc:Software")), 1L)
})

test_that("set_cran_start_year() works before anything is cached", {
    old <- options(dlstats_cran_start_year = NULL)
    on.exit(options(old))
    yulab.utils::rm_cache_item("dlstats")
    expect_no_error(set_cran_start_year(2022))
    expect_equal(getOption("dlstats_cran_start_year"), 2022)
})
