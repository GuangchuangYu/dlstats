test_that("bioc_stats() ends each period on the last day of its month", {
    # 2020 is a leap year, and each month with downloads precedes one without
    tab <- data.frame(Year = rep(2020:2021, each = 12), Month = month.abb,
                      Nb_of_distinct_IPs = 0, Nb_of_downloads = 0)
    tab[c(2, 4, 12, 14), 3:4] <- 9
    local_mocked_bindings(read.table = function(...) tab)
    res <- bioc_stats("monthEndPkg", use_cache = FALSE, progress = FALSE)
    expect_equal(res$end, as.Date(c("2020-02-29", "2020-04-30", "2020-12-31", "2021-02-28")))
})

test_that("bioc_stats() ends the current month today", {
    today <- as.POSIXlt(Sys.Date())
    tab <- data.frame(Year = today$year + 1900, Month = month.abb[today$mon + 1],
                      Nb_of_distinct_IPs = 1, Nb_of_downloads = 1)
    local_mocked_bindings(read.table = function(...) tab)
    res <- bioc_stats("currentMonthPkg", use_cache = FALSE, progress = FALSE)
    expect_equal(res$end, as.Date(today))
})
