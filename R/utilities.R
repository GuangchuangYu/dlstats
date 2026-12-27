get_from_cache <- function(packages, source) {
    keys <- paste0(source, ":", packages)
    vals <- yulab.utils::get_cache_element("dlstats", keys)
    if (length(keys) == 1L) vals <- list(vals)
    res <- do.call('rbind', Filter(Negate(is.null), unname(vals)))
    rownames(res) <- NULL
    return(res)
}


dlstats_cache <- function(stats, source) {
    new_query <- split(stats, stats$package)
    names(new_query) <- paste0(source, ":", names(new_query))
    ## update_cache_item() merges data frames column by column: remove the old ones first
    yulab.utils::update_cache_item("dlstats",
        stats::setNames(vector("list", length(new_query)), names(new_query)))
    yulab.utils::update_cache_item("dlstats", new_query)
}


empty_stats_df <- function(count_cols) {
    df <- data.frame(
        start = as.Date(character()),
        end = as.Date(character()),
        stringsAsFactors = FALSE
    )
    for (col in count_cols) {
        df[[col]] <- integer()
    }
    df$package <- factor()
    return(df)
}
