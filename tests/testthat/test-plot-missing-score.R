test_that("plot_bioc_stats() plots the other packages when one has no download score", {
    stats <- data.frame(start = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01")),
                        end = as.Date(c("2020-01-31", "2020-02-29", "2020-03-31")),
                        Nb_of_distinct_IPs = 1:3, Nb_of_downloads = 4:6,
                        package = factor("scored"))
    local_mocked_bindings(
        bioc_stats = function(packages, ...) stats,
        read.delim = function(...) data.frame(Package = c("other", "scored"),
                                              Download_score = c(2, 1)))
    p <- plot_bioc_stats(c("unscored", "scored"))
    expect_equal(ggplot2::get_guide_data(p, "colour")$.label, "scored: 2")
})
