test_that("cran_stats() returns cached packages when the others have no data", {
    cached <- data.frame(start = as.Date("2020-01-01"), end = as.Date("2020-01-31"),
                         downloads = 20L, package = factor("cachedCran"))
    dlstats_cache(cached, "cran")

    # no year with downloads
    local_mocked_bindings(get_start_year = function(pkg, ...) NULL)
    expect_warning(res <- cran_stats(c("cachedCran", "noStats"), progress = FALSE), "OMITTED")
    expect_equal(res, cached)

    # every monthly query fails
    local_mocked_bindings(get_start_year = function(pkg, ...) 2026,
                          fromJSON = function(...) stop("offline"))
    expect_warning(res <- cran_stats(c("cachedCran", "noStats"), progress = FALSE), "OMITTED")
    expect_equal(res, cached)
})

test_that("bioc_stats() returns the same rows when a call is repeated", {
    local_mocked_bindings(read.table = function(file, ...) {
        if (!grepl("cachedBioc", file)) stop("404")
        data.frame(Year = 2020, Month = "Jan", Nb_of_distinct_IPs = 5, Nb_of_downloads = 9)
    })
    pkgs <- c("cachedBioc", "noStats")
    expect_warning(first <- bioc_stats(pkgs, progress = FALSE), "OMITTED")
    expect_warning(second <- bioc_stats(pkgs, progress = FALSE), "OMITTED")
    expect_equal(nrow(first), 1L)
    expect_equal(second, first)
})
