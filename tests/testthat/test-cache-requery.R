test_that("use_cache = FALSE replaces cached stats that have fewer months", {
    months <- 2
    local_mocked_bindings(read.table = function(...) {
        data.frame(Year = 2020, Month = month.abb[seq_len(months)],
                   Nb_of_distinct_IPs = 5, Nb_of_downloads = 9)
    })
    bioc_stats("requeryBioc", progress = FALSE)
    months <- 3
    res <- bioc_stats("requeryBioc", use_cache = FALSE, progress = FALSE)
    expect_equal(nrow(res), 3L)
    expect_equal(bioc_stats("requeryBioc", progress = FALSE), res)
})

test_that("bioc_stats() returns a package whose first download failed", {
    offline <- "lateBioc"
    local_mocked_bindings(read.table = function(file, ...) {
        if (any(grepl(offline, file))) stop("offline")
        data.frame(Year = 2020, Month = c("Jan", "Feb"),
                   Nb_of_distinct_IPs = 5, Nb_of_downloads = 9)
    })
    pkgs <- c("earlyBioc", "lateBioc")
    expect_warning(bioc_stats(pkgs, progress = FALSE), "OMITTED: lateBioc")
    offline <- "none"
    res <- bioc_stats(pkgs, progress = FALSE)
    expect_equal(c(table(as.character(res$package))), c(earlyBioc = 2L, lateBioc = 2L))
})
