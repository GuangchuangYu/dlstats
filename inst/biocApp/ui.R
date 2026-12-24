shinyUI(fluidPage(
    titlePanel("dlstats: Download stats of R packages"),
    
    sidebarLayout(
        sidebarPanel(
            textInput("bioc_pkg_input", label = h3("BioC packages"), value = "ChIPseeker, clusterProfiler, DOSE, ggtree, GOSemSim, ReactomePA"),
            selectInput("bioc_type", label = h3("BioC repository"),
                        choices = c("Software", "AnnotationData", "ExperimentData", "Workflow")),
            actionButton("bioc_go", "Go!")
        ),

        mainPanel(
            tabsetPanel(
                tabPanel("Trend",
                         plotOutput("bioc_trendplot")
                         ),
                tabPanel("Data",
                         DT::dataTableOutput('tbl')
                         )
                
            )
        )
    )
))

