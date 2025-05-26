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


# UI module component
global_coverage_infsys_ui <- function(id) {
    ns <- NS(id)

    div(
        id = "plot-gc-infsys", class = "map-container", style = "padding-bottom: 100px",
        div(class = "section-head", "Global maps of testing coverage by infectious syndrome"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                "Bacteriologically confirmed infections with antibiotic susceptibility test results reported to GLASS-AMR per one million population, for infectious syndromes under surveillance."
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
        # Map filters
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
                div(
                    class = "me-5",
                    selectizeInput(ns("year-select"),
                        label = "Year",
                        choices = rev(g_yearRange),
                        selected = max(g_yearRange)
                    )
                ),
                div(
                    selectizeInput(ns("infsys-select"),
                        label = "Infectious syndrome",
                        choices = g_specimen_lookup,
                        selected = g_specimen_lookup[1]
                    )
                )
            )
        ),
        uiOutput(ns("global_coverage_infsys_map")) %>% g_Spinner(),
        # Table filter
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
                div(
                    class = "me-5",
                    selectizeInput(ns("region-select"),
                        label = "Region",
                        choices = g_glassRegions,
                    )
                )
            )
        ),
        div(
            class = "map-table",
            DT::DTOutput(ns("global_coverage_infsys_table"))
        ),
        uiOutput(ns("global_coverage_infsys_footnote"))
    )
}



# server module component
global_coverage_infsys_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns



            # Reactives -----------------------------------------------------------------------------------


            global_coverage_infsys_data <- reactive({
                req(input[["year-select"]])

                year <- input[["year-select"]]

                xm_get_global_coverage_infsys_data(year) |>
                    xm_process_global_coverage_infsys_data()
            })


            filtered_global_coverage_infsys_data <- reactive({
                req(input[["infsys-select"]])
                req(global_coverage_infsys_data())

                infsys <- input[["infsys-select"]]

                global_coverage_infsys_data() |>
                    xm_filter_global_coverage_infsys_data(infsys)
            })


            global_coverage_map <- reactive({
                req(filtered_global_coverage_infsys_data())

                filtered_data <- filtered_global_coverage_infsys_data()
                map <- create_global_coverage_infsys_map(filtered_data)

                return(map)
            })

            global_coverage_legend <- reactive({
                req(filtered_global_coverage_infsys_data())

                filtered_data <- filtered_global_coverage_infsys_data()
                legend <- getWhoLegends(filtered_data)

                return(legend)
            })


            filtered_global_coverage_infsys_table_data <- reactive({
                req(filtered_global_coverage_infsys_data())
                req(input[["region-select"]])

                region <- input[["region-select"]]

                # reshape the global coverage data into the required format for the table
                table_data <- filtered_global_coverage_infsys_data() |>
                    xm_process_global_coverage_infsys_table(region)

                return(table_data)
            })


            # UI Elements ---------------------------------------------------------------------------------


            output[["global_coverage_infsys_map"]] <- renderUI({
                req(global_coverage_map())
                req(global_coverage_legend())

                map <- global_coverage_map()
                legend <- global_coverage_legend()

                # create UI for map and legends using filtered data
                tagList(
                    div(
                        class = "d-flex map-area",
                        renderPlot(map, height = 600)
                    ),
                    div(
                        class = "d-flex justify-content-center flex-column align-items-center pb-5",
                        div(
                            class = "pb-3",
                            span(class = "map-legend-title", "BCIs with AST per million population")
                        ),
                        div(
                            class = "d-flex",
                            legend
                        )
                    )
                )
            })


            output[["global_coverage_infsys_table"]] <- DT::renderDataTable({
                req(filtered_global_coverage_infsys_table_data())

                table_data <- filtered_global_coverage_infsys_table_data()

                if ("Kosovo" %in% table_data$CountryTerritoryArea) {
                    table_data <- table_data |>
                        mutate(
                            CountryTerritoryArea = ifelse(CountryTerritoryArea == "Kosovo", "Kosovo<sup>a</sup>", CountryTerritoryArea)
                        )
                }

                datatable(table_data,
                    options = list(
                        pageLength = 10,
                        columnDefs = list(list(className = "dt-left", targets = 0:5)),
                        dom = "tp",
                        rowCallback = JS("
                                function(row, data) {
                                    for(var i=1; i<data.length; i++){
                                        if(parseInt(data[i]).toString().length > 4) {
                                            formattedNumber = parseFloat(data[i]).toLocaleString().replace(/,/g,' ',)
                                            $('td:eq('+i+')', row).html(formattedNumber)
                                        }
                                    }
                                }
                          ")
                    ),
                    escape = FALSE,
                    selection = "none",
                    rownames = FALSE,
                    container = global_coverage_table_header()
                ) %>%
                    formatRound(columns = c("BCIsPerMillion", "IsolsPerMillion", "ASTResult"), digits = 1, mark = "")
            })

            output[["global_coverage_infsys_footnote"]] <- renderUI({
                req(filtered_global_coverage_infsys_table_data())

                table_data <- filtered_global_coverage_infsys_table_data()

                if ("Kosovo" %in% table_data$CountryTerritoryArea) {
                    HTML("<sup>a</sup>All references to Kosovo should be understood to be in the context of the United Nations Security Council resolution 1244 [1999]. Data from Kosovo are not shown on the map.")
                } else {
                    div()
                }
            })


            # Download handlers ---------------------------------------------------------------------------


            download_title <- "Global maps of testing coverage by infectious syndrome"

            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    selectedYear <- input[["year-select"]]
                    selectedSyndrome <- input[["infsys-select"]]

                    return(sprintf("%s_%s-%s.csv", download_title, selectedYear, selectedSyndrome))
                },
                content = function(con) {
                    selectedYear <- input[["year-select"]]
                    selectedSyndrome <- input[["infsys-select"]]

                    dlData <- filtered_global_coverage_infsys_table_data()

                    filters <- list(
                        "Year" = selectedYear,
                        "Infection syndrome" = names(g_specimen_lookup[g_specimen_lookup == selectedSyndrome])
                    )

                    data_dl_helper(con, dlData, filters = filters)
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    return(sprintf(
                        "%s_%s-%s.png",
                        download_title,
                        input[["year-select"]],
                        input[["infsys-select"]]
                    ))
                },
                content = function(con) {
                    selectedYear <- input[["year-select"]]
                    selectedSyndrome <- input[["infsys-select"]]

                    map <- global_coverage_map()
                    legend <- global_coverage_legend()

                    filters <- list(
                        "Year" = selectedYear,
                        "Infection syndrome" = names(g_specimen_lookup[g_specimen_lookup == selectedSyndrome])
                    )

                    g_whomapImageDownloader(map, legend, plotTitle = download_title, filters = filters, con, width = 1000, height = 600)
                }
            )


            return(list(
                "map" = filtered_global_coverage_infsys_data,
                "table" = filtered_global_coverage_infsys_table_data
            ))
        }
    )
}
