test_that("cran_stats() does not cache results with a failed request", {
    local_mocked_bindings(get_start_year = function(pkg, ...) 2026)
    n <- 0
    fail <- 2
    local_mocked_bindings(fromJSON = function(...) {
        n <<- n + 1
        if (n %in% fail) stop("offline")
        data.frame(start = "2026-01-01", end = "2026-01-31",
                   downloads = 1L, package = "partialCran")
    })
    expect_warning(first <- cran_stats("partialCran", progress = FALSE), "Failed to fetch 1")

    fail <- integer()
    second <- cran_stats("partialCran", progress = FALSE)
    expect_equal(nrow(second), nrow(first) + 1L)
})
