library("shiny")
library("dlstats")
library("ggplot2")
library("DT")

shinyServer(function(input, output, session) {
    bioc_pkg_stats <- eventReactive(input$bioc_go, {
        pkgs <- gsub("\\s*", "", unlist(strsplit(input$bioc_pkg_input, split=',')))
        bioc_stats(pkgs, type = input$bioc_type)
    })
  
    output$bioc_trendplot <- renderPlot({
        stats <- bioc_pkg_stats()
        validate(need(!is.null(stats) && nrow(stats) > 0,
                      "No download stats found for the selected packages and repository."))
        ggplot(stats, aes(end, Nb_of_downloads, color=package)) + geom_line() + xlab(NULL) + ylab(NULL)
    })

    output$tbl <- DT::renderDataTable({
        stats <- bioc_pkg_stats()
        validate(need(!is.null(stats) && nrow(stats) > 0,
                      "No download stats found for the selected packages and repository."))
        stats
    }, options = list(lengthChange = FALSE))
})






