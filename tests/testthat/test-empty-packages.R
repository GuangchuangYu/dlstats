test_that("bioc_stats returns a 0-row data.frame with expected columns for empty input", {
    expected_cols <- c("start", "end", "Nb_of_distinct_IPs", "Nb_of_downloads", "package")

    for (empty_input in list(character(), NULL, list())) {
        for (use_cache in c(TRUE, FALSE)) {
            res <- bioc_stats(empty_input, use_cache = use_cache, progress = FALSE)
            expect_s3_class(res, "data.frame")
            expect_equal(nrow(res), 0L)
            expect_named(res, expected_cols)
            expect_s3_class(res$start, "Date")
            expect_s3_class(res$end, "Date")
            expect_type(res$Nb_of_distinct_IPs, "integer")
            expect_type(res$Nb_of_downloads, "integer")
            expect_s3_class(res$package, "factor")
        }
    }
})

test_that("cran_stats returns a 0-row data.frame with expected columns for empty input", {
    expected_cols <- c("start", "end", "downloads", "package")

    for (empty_input in list(character(), NULL, list())) {
        for (use_cache in c(TRUE, FALSE)) {
            res <- cran_stats(empty_input, use_cache = use_cache, progress = FALSE)
            expect_s3_class(res, "data.frame")
            expect_equal(nrow(res), 0L)
            expect_named(res, expected_cols)
            expect_s3_class(res$start, "Date")
            expect_s3_class(res$end, "Date")
            expect_type(res$downloads, "integer")
            expect_s3_class(res$package, "factor")
        }
    }
})

test_that("empty stats data.frames rbind cleanly with non-empty stats", {
    sample_bioc <- data.frame(
        start = as.Date("2020-01-01"),
        end = as.Date("2020-01-31"),
        Nb_of_distinct_IPs = 10L,
        Nb_of_downloads = 20L,
        package = factor("DelayedArray")
    )
    empty_bioc <- bioc_stats(character(), progress = FALSE)
    combined_bioc <- rbind(empty_bioc, sample_bioc)
    expect_equal(nrow(combined_bioc), 1L)
    expect_equal(combined_bioc$package, factor("DelayedArray"))

    sample_cran <- data.frame(
        start = as.Date("2020-01-01"),
        end = as.Date("2020-01-31"),
        downloads = 20L,
        package = factor("dlstats")
    )
    empty_cran <- cran_stats(character(), progress = FALSE)
    combined_cran <- rbind(empty_cran, sample_cran)
    expect_equal(nrow(combined_cran), 1L)
    expect_equal(combined_cran$package, factor("dlstats"))
})

test_that("plot helpers handle empty package lists with warning and NULL", {
    expect_warning(res_bioc <- plot_bioc_stats(character()), "OMITTED")
    expect_null(res_bioc)

    expect_warning(res_cran <- plot_cran_stats(character()), "OMITTED")
    expect_null(res_cran)
})

test_that("bioc_stats validates type even for empty package lists", {
    expect_error(bioc_stats(character(), type = "BOGUS", progress = FALSE))
})
