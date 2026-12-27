#' Get monthly download stats of CRAN package(s)
#'
#' @description
#' Get monthly download stats of CRAN package(s), up to 500 packages at a time.
#'
#' @details
#' By default only the last six years are queried. Call set_cran_start_year()
#' to query further back (at the cost of more HTTP requests).
#'
#' @param packages packages
#' @param use_cache logical, should cached data be used? Default: TRUE. If set to FALSE, it will re-query download stats and update cache.
#' @param progress logical, should a progress bar be shown? Default: TRUE. When TRUE, a text progress bar will display “fetching data for `year-month`” as each month’s range is fetched.
#' @return data.frame
#' @importFrom jsonlite fromJSON
#' @importFrom magrittr %>%
#' @importFrom utils setTxtProgressBar txtProgressBar
#' @export
cran_stats <- function(packages, use_cache=TRUE, progress=TRUE) {
    packages <- unique(as.character(packages))
    if (length(packages) == 0) {
        return(empty_stats_df("downloads"))
    }
    if (length(packages) > 500) {
        stop(paste0("You have requested ", length(packages), " packages. You can only get up to 500 packages at a time. Please query in batches of at most 500."))
    }

    source <- "cran"
    stats_cache <- get_from_cache(packages, source)
    if (use_cache) {
        packages <- packages[!packages %in% stats_cache$package]
    }
    if (length(packages) == 0) {
        return(stats_cache)
    }

    pkgs <- paste(vapply(packages, function(p) utils::URLencode(p, reserved = TRUE), character(1)),
                  collapse = ',')
    failures <- new.env(parent = emptyenv())
    failures$urls <- character()
    year <- get_start_year(pkgs, failures)
    if (is.null(year)) {
        warning(paste("--> OMITTED:", pkgs, "download stats not found or currently not available..."))
        warn_fetch_failures(failures)
        return(if (use_cache) stats_cache)
    }

    start <- as.Date(paste0(year, "-01-01"))
    end <- as.Date(format(Sys.time(), "%Y-%m-%d"))

    all_months <- seq(start, end, by = 'month')
    months <- data.frame(
        mstart = all_months,
        mend = c(all_months[-1] - 1, end),
        stringsAsFactors = FALSE
    )
    months$url <- paste0("https://cranlogs.r-pkg.org/downloads/total/",
                         months$mstart, ":", months$mend, "/", pkgs)
    n <- nrow(months)

    if (progress) {
        pb <- txtProgressBar(min = 0, max = n, style = 3)
        cat("\r\033[K") # clear the initial bar line
    }
    stats <- do.call('rbind', lapply(seq_len(n), function(i) {
        mstart <- months$mstart[i]
        if (progress) {
            # clear previous message+bar on iterations >1
            if (i > 1) {
                cat("\033[1A\r\033[K")  # clear old bar line
                cat("\033[1A\r\033[K")  # clear old message line
            }
            # update message with current month
            cat(sprintf("dlstats: fetching data for %s\n", format(mstart, "%Y-%m")))
            # render progress bar
            setTxtProgressBar(pb, i)
            cat("\n")
        }

        fetch_cran_json(months$url[i], failures)
    }))
    if (progress) {
        close(pb)
    }

    warn_fetch_failures(failures)

    if (is.null(stats)) {
        warning(paste("--> OMITTED:", pkgs, "download stats not found or currently not available..."))
        return(if (use_cache) stats_cache)
    }

    stats <- stats[stats$downloads != 0,]
    res <- setup_stats(stats, packages)
    res <- res[order(res$package, res$start),]
    ## results with a failed request are incomplete: query them again next time
    if (length(failures$urls) == 0) {
        dlstats_cache(res, source)
    }

    if (use_cache) return(rbind(res, stats_cache))
    return(res)
}

fetch_cran_json <- function(url, failures = NULL) {
    res <- tryCatch(
        fromJSON(suppressWarnings(readLines(url))),
        error = function(e) NULL
    )
    if (is.null(res) && !is.null(failures)) {
        failures$urls <- c(failures$urls, url)
    }
    res
}

warn_fetch_failures <- function(failures) {
    n <- length(failures$urls)
    if (n > 0) {
        warning("--> Failed to fetch ", n,
                " CRAN download stats request(s); results may be incomplete.")
    }
}

##' @importFrom magrittr %<>%
setup_stats <- function(stats, packages) {
    stats$package <- factor(stats$package, levels = unique(packages))
    stats$start %<>% as.Date
    stats$end %<>% as.Date
    rownames(stats) <- NULL
    return(stats)
}

##' set query start year for `cran_stats`
##'
##'
##' @title set_cran_start_year
##' @param year start year
##' @return NULL
##' @export
##' @author Guangchuang Yu
set_cran_start_year <- function(year) {
    ## cached CRAN stats were queried with the previous start year
    keys <- names(yulab.utils::get_cache_item("dlstats"))
    cran <- grep("^cran:", keys, value = TRUE)
    if (length(cran) > 0) {
        yulab.utils::update_cache_item("dlstats",
            stats::setNames(vector("list", length(cran)), cran))
    }
    ## https://github.com/GuangchuangYu/dlstats/issues/4
    options(dlstats_cran_start_year = year)
}


get_start_year <- function(pkg, failures = NULL) {
    end_year <- format(Sys.time(), "%Y") %>% as.numeric
    start_year <- end_year - 5
    start_year <- getOption('dlstats_cran_start_year', default = start_year)

    for (year in start_year:end_year) {
        url <- paste0("https://cranlogs.r-pkg.org/downloads/total/",
                      year, "-01-01:", year, "-12-31/", pkg)
        d <- fetch_cran_json(url, failures)
        if (is.null(d))
            next
        if (any(d$downloads > 0)) {
            return(year)
        }
    }
    return(NULL)
}


utils::globalVariables(".data")
