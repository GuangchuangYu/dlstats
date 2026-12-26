# cranlogs answers with one entry per requested name, repeats included
cranlogs_reply <- function(url, ...) {
    day <- regmatches(url, regexpr("[0-9-]{10}", url))
    data.frame(start = day, end = day, downloads = 5L,
               package = strsplit(basename(url), ",")[[1]])
}

bioc_table <- function(...) {
    data.frame(Year = 2020, Month = "Jan", Nb_of_distinct_IPs = 5, Nb_of_downloads = 9)
}

test_that("cran_stats() returns and caches each month once for a repeated name", {
    local_mocked_bindings(get_start_year = function(pkg, ...) 2026,
                          fetch_cran_json = cranlogs_reply)
    first <- cran_stats(c("twiceCran", "twiceCran"), progress = FALSE)
    expect_equal(anyDuplicated(first), 0L)
    expect_equal(cran_stats("twiceCran", progress = FALSE), first)
    expect_equal(cran_stats(c("twiceCran", "twiceCran"), progress = FALSE), first)
})

test_that("bioc_stats() returns and caches each month once for a repeated name", {
    local_mocked_bindings(read.table = bioc_table)
    first <- bioc_stats(c("twiceBioc", "twiceBioc"), progress = FALSE)
    expect_equal(nrow(first), 1L)
    expect_equal(bioc_stats("twiceBioc", progress = FALSE), first)
    expect_equal(bioc_stats(c("twiceBioc", "twiceBioc"), progress = FALSE), first)
})

test_that("cran_stats() and bioc_stats() accept a factor of package names", {
    local_mocked_bindings(get_start_year = function(pkg, ...) 2026,
                          fetch_cran_json = cranlogs_reply, read.table = bioc_table)
    pkgs <- factor(c("factorTwo", "factorOne"))
    cran <- cran_stats(pkgs, progress = FALSE)
    expect_equal(levels(cran$package), c("factorTwo", "factorOne"))
    bioc <- bioc_stats(pkgs, progress = FALSE)
    expect_equal(as.character(bioc$package), c("factorTwo", "factorOne"))
})
