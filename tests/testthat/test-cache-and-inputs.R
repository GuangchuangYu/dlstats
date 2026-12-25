test_that("setup_stats accepts duplicated package names", {
    d <- data.frame(start = as.Date("2020-01-01"), end = as.Date("2020-01-31"),
                    downloads = 1L, package = c("dlstats", "dlstats"))
    res <- dlstats:::setup_stats(d, c("dlstats", "dlstats"))
    expect_equal(levels(res$package), "dlstats")
})

test_that("cache keys isolate CRAN, Bioconductor and repository types", {
    df <- data.frame(start = as.Date("2020-01-01"), end = as.Date("2020-01-31"),
                     downloads = 1L, package = factor("dlstats"))
    keys <- c("cran:dlstats", "bioc:Software:dlstats")
    on.exit(yulab.utils::update_cache_item(
        "dlstats", setNames(list(NULL, NULL), keys)), add = TRUE)

    dlstats:::dlstats_cache(df, "cran")
    expect_equal(nrow(dlstats:::get_from_cache("dlstats", "cran")), 1L)
    expect_null(dlstats:::get_from_cache("dlstats", "bioc:Software"))

    dlstats:::dlstats_cache(df, "bioc:Software")
    expect_equal(nrow(dlstats:::get_from_cache("dlstats", "bioc:Software")), 1L)
    expect_null(dlstats:::get_from_cache("dlstats", "bioc:ExperimentData"))
})

test_that("bioc_rank returns NA for packages missing from the score table", {
    x <- data.frame(pkg = c("ChIPseeker", "ggtree"))
    expect_equal(dlstats:::bioc_rank("ggtree", x), 2L)
    expect_equal(dlstats:::bioc_rank("NoSuchPackage", x), NA_integer_)
})

test_that("fetch_cran_json records failed requests", {
    failures <- new.env(parent = emptyenv())
    failures$urls <- character()
    expect_null(suppressWarnings(dlstats:::fetch_cran_json("http://127.0.0.1:1/nope", failures)))
    expect_length(failures$urls, 1L)
})

test_that("cran_stats rejects more than 500 packages", {
    expect_error(cran_stats(1:501), "500 packages")
})
