# Code developed by Epi-interactive -----------------------------------------------------------


# Code developed by Epi-interactive (www.epi-interactive.com)
# CLIENT: WHO
# PROJECT: GLASS Dashboard
# DATE: 14/11/2024
#
# Code users agree to appropriately acknowledge the code developer using the following citation: Code developed by Epi-interactive (www.epi-interactive.com) for WHO for GLASS Dashboard, 25/01/2023.
# Restrictions regarding sharing and distributing the code of this project may apply, please contact Epi-interactive for clarification or consult our Services Agreement (if provided as part of the contract).
# Restrictions may include:
#  - the distribution of any source codes, header files, make files, or libraries of the software.
#  - any merging, compiling, or copying of the software.
#  - alteration or removal of any notices in or on the software or within the documentation included within the software.
#  - any distribution of the software that is not conducted with approval from Epi-interactive.
#  - disclosure of any source codes pertaining to the software to third parties not included in this agreement.


# ---------------------------------------------------------------------------------------------


implementation_ind_ui <- function(id) {
    ns <- NS(id)

    div(
        id = "plot-implementation-ind", class = "map-container", style = "padding-bottom: 100px",
        div(class = "section-head", "GLASS-AMR implementation indicators"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                "Implementation status, quality assurance and standards of national surveillance systems for countries, territories and areas (CTAs) reporting to GLASS-AMR."
            ),
            div(
                class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                downloadLink(ns("dl-img"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download image")
                    )
                ),
                downloadLink(ns("dl-data"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download data")
                    )
                )
            )
        ),
        div(
            class = "amr-filter d-flex flex-wrap",
            div(
                class = "me-5",
                selectizeInput(ns("region-select"),
                    label = "Region",
                    choices = g_glassRegions
                )
            )
        ),
        amr_implementation_ind_legends(),
        uiOutput(ns("amr_implementation_ind")) %>% g_Spinner()
    )
}


# Server --------------------------------------------------------------------------------------


implementation_ind_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns

            # Reactives -----------------------------------------------------------------------------------


            implementation_ind_data <- reactive({
                req(input[["region-select"]])

                selected_region <- input[["region-select"]]
                selected_year <- max(g_yearRange)

                return(xm_get_implementation_ind_data(selected_year, selected_region))
            }) |>
                bindCache(input[["region-select"]])




            ncc_data <- reactive({
                req(implementation_ind_data())

                format_implementation_ind_data(
                    implementation_ind_data(), "NCC_ESTABLISHED",
                    c("Available", "In progress", "Not available", "No data")
                )
            })

            nrl_data <- reactive({
                req(implementation_ind_data())

                format_implementation_ind_data(
                    implementation_ind_data(), "NRL_DESIGNATED",
                    c("Available", "Not available", "No data")
                )
            })

            eqa_nrl_data <- reactive({
                req(implementation_ind_data())

                format_implementation_ind_data(
                    implementation_ind_data(), "NRL_PARTICIPATE_EQA",
                    c("Available", "Not available", "No data")
                )
            })

            eqa_glass_labs_data <- reactive({
                req(implementation_ind_data())

                format_implementation_ind_data(
                    implementation_ind_data(), "EQA_GLASS_LABS",
                    c("Available", "Not available", "No data")
                )
            })

            asts_data <- reactive({
                req(implementation_ind_data())

                format_implementation_ind_data(
                    implementation_ind_data(), "AST_STANDARDS",
                    c("Available", "Not available", "No data")
                )
            })


            # Individual circle chart outputs -------------------------------------------------------------


            output$nccOutput <- renderPlot({
                create_circular_graph(ncc_data())
            })
            output$nrlOutput <- renderPlot({
                create_circular_graph(nrl_data())
            })
            output$eqa_nrlOutput <- renderPlot({
                create_circular_graph(eqa_nrl_data())
            })
            output$eqa_glass_labsOutput <- renderPlot({
                create_circular_graph(eqa_glass_labs_data())
            })
            output$astsOutput <- renderPlot({
                create_circular_graph(asts_data())
            })


            # Parent element for all circle charts --------------------------------------------------------


            output[["amr_implementation_ind"]] <- renderUI({
                tagList(
                    div(
                        class = "d-flex flex-wrap", style = "position: relative",
                        div(
                            style = "position: absolute; bottom: 0; left: calc(50% - 150px)",
                            div(
                                style = "width: 300px; text-align: center; font-size: 18px",
                                "Percentage of enrolled CTAs (%)"
                            )
                        ),
                        div(
                            class = "col-6 mt-5 d-flex flex-column justify-content-center align-items-center",
                            div(class = "plot-header", "National Coordination Centre (NCC)"),
                            plotOutput(ns("nccOutput"), height = "500px") # |> g_Spinner(size = 0.75)
                        ),
                        div(
                            class = "col-6 mt-5 d-flex flex-column justify-content-center align-items-center",
                            div(class = "plot-header", "National Reference Laboratory (NRL)"),
                            plotOutput(ns("nrlOutput"), height = "500px")
                        ),
                        div(
                            class = "col-6 mt-5 d-flex flex-column justify-content-center align-items-center",
                            div(class = "plot-header", "External Quality Assurance (EQA) of NRL"),
                            plotOutput(ns("eqa_nrlOutput"), height = "500px")
                        ),
                        div(
                            class = "col-6 mt-5 d-flex flex-column justify-content-center align-items-center",
                            div(class = "plot-header", "EQA of all laboratories reporting AST to GLASS"),
                            plotOutput(ns("eqa_glass_labsOutput"), height = "500px")
                        ),
                        div(
                            class = "col-6 mt-5 d-flex flex-column justify-content-center align-items-center",
                            div(class = "plot-header", "International standards for AST"),
                            plotOutput(ns("astsOutput"), height = "500px")
                        )
                    )
                )
            })


            # Download handlers ---------------------------------------------------------------------------


            download_title <- "GLASS-AMR implementation indicators"

            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]

                    return(sprintf("%s_%s.csv", download_title, selected_region))
                },
                content = function(con) {
                    df_list <- list(
                        "National Coordination Centre (NCC)" = ncc_data(),
                        "National Reference Laboratory (NRL)" = nrl_data(),
                        "External Quality Assurance (EQA) of NRL" = eqa_nrl_data(),
                        "EQA of all laboratories reporting AST to GLASS" = eqa_glass_labs_data(),
                        "International standards for AST" = asts_data()
                    )

                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]

                    # Start a sink file with a CSV extension
                    sink(con)
                    cat("Filters\n")
                    cat(paste0("Region filter: ", selected_region))
                    cat("\n\n")
                    for (dfIdx in 1:length(df_list)) {
                        if (dfIdx != 1) {
                            cat("\n")
                        }

                        cat(paste0(names(df_list[dfIdx]), "\n"))

                        dfData <- df_list[[dfIdx]] %>%
                            select(-c(Label, Remainder)) %>%
                            as.data.frame()
                        # Reorder rows using the 'Names' column in order of:
                        # "Available", "In progress", "Not available", "No data"
                        dfData$Names <- factor(dfData$Names, levels = c("Available", "In progress", "Not available", "No data"))
                        dfData <- dfData[order(dfData$Names), ]

                        write.table(dfData, col.names = TRUE, row.names = FALSE, sep = ",")
                    }

                    # Close the sink
                    sink()
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    return(sprintf("%s_%s.png", download_title, selected_region))
                },
                content = function(con) {
                    df_list <- list(
                        "National Coordination Centre (NCC)" = ncc_data(),
                        "National Reference Laboratory (NRL)" = nrl_data(),
                        "External Quality Assurance (EQA) of NRL" = eqa_nrl_data(),
                        "EQA of all laboratories reporting AST to GLASS" = eqa_glass_labs_data(),
                        "International standards for AST" = asts_data()
                    )

                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]

                    legendsCategory <- c("#339900" = "Available", "#FF9900" = "In progress", "#CC0000" = "Not available", "#000033" = "No data")

                    legendsElement <- generateHorizontalLegends(legendsCategory)

                    g_getImageDownloader(generate_dl_graph_circo(df_list),
                        plotTitle = download_title,
                        isPlotly = FALSE,
                        file = con,
                        height = 1100,
                        width = 800,
                        filters = list("Region" = selected_region),
                        legend = legendsElement
                    )
                }
            )


            # Server end ----------------------------------------------------------------------------------

            all_ind_data <- list(
                "ncc" = ncc_data,
                "nrl" = nrl_data,
                "eqa_nrl" = eqa_nrl_data,
                "eqa_glass_labs" = eqa_glass_labs_data,
                "asts" = asts_data
            )

            return(reactive({
                list("legend" = amr_implementation_ind_legends())
            }))
        }
    )
}
