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


global_coverage_pathogen_antibiotic_ui <- function(id) {
    ns <- NS(id)


    div(
        id = "plot-gc-pathogen-anti", class = "map-container", style = "padding-bottom: 100px",
        div(class = "section-head", "Global maps of testing coverage by bacterial pathogen and antibiotic group"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                "Bacteriologically confirmed infections with antibiotic susceptibility test results reported to GLASS-AMR per one million population, for selected infection type, bacterial pathogen, and antibiotic group combinations under surveillance."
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
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
                div(
                    class = "me-5",
                    selectizeInput(ns("year-select"),
                        label = "Year",
                        choices = rev(g_yearRange),
                        selected = max(g_yearRange) - 1
                    )
                ),
                div(
                    class = "me-5",
                    selectizeInput(ns("infsys-select"),
                        label = "Infection type",
                        choices = g_specimen_lookup,
                        selected = g_specimen_lookup[1]
                    )
                ),
                div(
                    class = "me-5 pathogen-input",
                    selectizeInput(ns("pathogen-select"),
                        label = "Bacterial pathogen",
                        choices = NULL
                    )
                ),
                div(
                    selectizeInput(ns("antibiotic-select"),
                        label = "Antibiotic group",
                        choices = NULL,
                        options = list(placeholder = "Please select", onInitialize = I('function() { this.setValue(""); }'))
                    )
                ),
                tags$script("Shiny.setInputValue('filtersChanged', Math.random());")
            ),
            uiOutput(ns("amr_global_coverage_pathogen_antibiotic_map")) |> g_Spinner()
        ),
        # UI elements related to map data table
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
                div(
                    class = "me-5",
                    selectizeInput(ns("region-select"),
                        label = "Region",
                        choices = g_glassRegions,
                        selected = g_glassRegions[1]
                    )
                )
            ),
            div(
                class = "map-table",
                DT::DTOutput(ns("amr_global_coverage_pathogen_antibiotic_table"))
            ),
            uiOutput(ns("amr_global_coverage_pathogen_antibiotic_footnote"))
        )
    )
}



global_coverage_pathogen_antibiotic_server <- function(id) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns


        # Reactives -----------------------------------------------------------------------------------


        global_coverage_pathogen_antibiotic_data <- reactive({
            req(input[["year-select"]])
            req(input[["infsys-select"]])
            req(input[["pathogen-select"]])
            req(input[["antibiotic-select"]])

            year <- input[["year-select"]]
            infsys <- input[["infsys-select"]]
            pathogen <- input[["pathogen-select"]]
            antibiotic <- input[["antibiotic-select"]]

            xm_get_global_coverage_pathogen_antibiotic_data(year, infsys, pathogen, antibiotic) |>
                xm_process_global_coverage_pathogen_antibiotic_data()
        })


        global_coverage_pathogen_antibiotic_map <- reactive({
            req(global_coverage_pathogen_antibiotic_data())

            data <- global_coverage_pathogen_antibiotic_data()

            map <- create_global_coverage_pathogen_antibiotic_map(data)

            return(map)
        })


        global_coverage_pathogen_antibiotic_legend <- reactive({
            xm_get_global_coverage_pathogen_antibiotic_report_legend()
        })


        global_coverage_pathogen_antibiotic_table_data <- reactive({
            req(global_coverage_pathogen_antibiotic_data())
            req(input[["region-select"]])

            data <- global_coverage_pathogen_antibiotic_data() |>
                xm_process_global_coverage_pathogen_antibiotic_table(input[["region-select"]])

            return(data)
        })


        global_coverage_pathogen_antibiotic_choices <- reactive({
            req(input[["year-select"]])
            req(input[["infsys-select"]])

            xm_get_global_coverage_pathogen_antibiotic_choices(input[["year-select"]], input[["infsys-select"]])
        })


        # UI Elements ---------------------------------------------------------------------------------


        output[["amr_global_coverage_pathogen_antibiotic_map"]] <- renderUI({
            req(global_coverage_pathogen_antibiotic_data())

            map <- global_coverage_pathogen_antibiotic_map()
            legend <- global_coverage_pathogen_antibiotic_legend()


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
                ),
                tags$script(sprintf(
                    '
                    var id = "%s";
                    setTimeout(function () {
                        Shiny.setInputValue(id, %d)
                    }, 5000)
                    ',
                    ns("reset_input"),
                    max(g_yearRange)
                ))
            )
        })


        output[["amr_global_coverage_pathogen_antibiotic_table"]] <- renderDataTable({
            req(global_coverage_pathogen_antibiotic_table_data())

            table_data <- global_coverage_pathogen_antibiotic_table_data()

            if ("Kosovo" %in% table_data$CountryTerritoryArea) {
                table_data <- table_data %>% mutate(
                    CountryTerritoryArea = ifelse(CountryTerritoryArea == "Kosovo", "Kosovo<sup>a</sup>", CountryTerritoryArea)
                )
            }

            table_sketch <- get_global_coverage_pathogen_antibiotic_table_sketch(input[["pathogen-select"]], input[["antibiotic-select"]])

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
                container = table_sketch
            ) %>% formatRound(columns = c("BCIsPerMillion", "IsolsPerMillion", "ASTResult"), digits = 1, mark = "")
        })


        output[["amr_global_coverage_pathogen_antibiotic_footnote"]] <- renderUI({
            req(global_coverage_pathogen_antibiotic_table_data())

            table_data <- global_coverage_pathogen_antibiotic_table_data()

            if ("Kosovo" %in% table_data$CountryTerritoryArea) {
                HTML("<sup>a</sup>All references to Kosovo should be understood to be in the context of the United Nations Security Council resolution 1244 [1999]. Data from Kosovo are not shown on the map.")
            } else {
                div()
            }
        })



        # Observe events ------------------------------------------------------------------------------


        observeEvent(list(input[["infsys-select"]], input[["filtersChanged"]]), {
            req(
                input[["year-select"]],
                input[["infsys-select"]]
            )

            pathogen_choices <- global_coverage_pathogen_antibiotic_choices() |>
                dplyr::filter(InfSys == input[["infsys-select"]]) |>
                dplyr::pull("Pathogen") |>
                unique() |>
                sort()


            updateSelectizeInput(session,
                inputId = "pathogen-select", choices = pathogen_choices,
                selected = pathogen_choices[1],
                option = list(
                    render = I(g_renderPathogenSelectize)
                )
            )
        })

        observeEvent(input[["pathogen-select"]], {
            req(
                input[["year-select"]],
                input[["infsys-select"]],
                input[["pathogen-select"]]
            )

            antibiotic_choices <- global_coverage_pathogen_antibiotic_choices() |>
                dplyr::filter(Pathogen == input[["pathogen-select"]]) |>
                dplyr::pull("Antibiotic") |>
                unique() |>
                sort()

            updateSelectizeInput(session,
                inputId = "antibiotic-select",
                choices = antibiotic_choices, selected = antibiotic_choices[1]
            )
        })



        download_title <- "Global maps of testing coverage by bacterial pathogen and antibiotic group"

        output[["dl-data"]] <- downloadHandler(
            filename = function() {
                return(sprintf(
                    "%s_%s-%s.csv",
                    download_title,
                    input[["year-select"]],
                    input[["infsys-select"]]
                ))
            },
            content = function(con) {
                # Need to convert the antibiotic group name to the short form used in the data in an edge case
                selected_antibiotic <- input[["antibiotic-select"]]
                if (selected_antibiotic == "Third-generation cephalosporins") {
                    selected_antibiotic <- "3GCs"
                }

                column_rename <- c(
                    "BCIsPerMillion",
                    "TotalPathogenIsolates",
                    "IsolsPerMillion",
                    "TotalSpecimenIsolatesWithAST",
                    "ASTResult"
                )

                column_new_names <- c(
                    sprintf("Total %s BCIs per million population", input[["pathogen-select"]]),
                    sprintf("Absolute number of %s BCIs", input[["pathogen-select"]]),
                    sprintf("Total %s BCIs with AST (%s) per million population", input[["pathogen-select"]], selected_antibiotic),
                    sprintf("Absolute number of %s BCIs with AST (%s)", input[["pathogen-select"]], selected_antibiotic),
                    sprintf("%% of %s BCIs with AST", input[["pathogen-select"]])
                )

                names(column_rename) <- column_new_names

                dl_data <- global_coverage_pathogen_antibiotic_data() |>
                    xm_process_global_coverage_pathogen_antibiotic_table(input[["region-select"]]) |>
                    dplyr::rename(all_of(column_rename))

                filters <- list(
                    "Year" = input[["year-select"]],
                    "Region" = names(g_glassRegions)[g_glassRegions == input[["region-select"]]],
                    "Infection type" = names(g_specimen_lookup)[g_specimen_lookup == input[["infsys-select"]]],
                    "Bacterial pathogen" = input[["pathogen-select"]],
                    "Antibiotic group" = selected_antibiotic
                )
                data_dl_helper(con, dl_data, filters = filters)
            }
        )

        output[["dl-img"]] <- downloadHandler(
            filename = function() {
                return(sprintf("%s.png", download_title))
            },
            content = function(con) {
                fig <- global_coverage_pathogen_antibiotic_map()
                legend <- global_coverage_pathogen_antibiotic_legend()

                selected_antibiotic <- input[["antibiotic-select"]]
                if (selected_antibiotic == "Third-generation cephalosporins") {
                    selected_antibiotic <- "3GCs"
                }

                filters <- list(
                    "Year" = input[["year-select"]],
                    "Region" = names(g_glassRegions)[g_glassRegions == input[["region-select"]]],
                    "Infection type" = names(g_specimen_lookup)[g_specimen_lookup == input[["infsys-select"]]],
                    "Bacterial pathogen" = input[["pathogen-select"]],
                    "Antibiotic group" = selected_antibiotic
                )

                g_whomapImageDownloader(fig, legend, con, plotTitle = download_title, filters = filters, width = 1000, height = 600)
            }
        )

        first_setup <- TRUE
        observe({
            if (!first_setup) {
                return()
            }
            updateSelectizeInput(session, "year-select", selected = input$reset_input)
            first_setup <- FALSE
        }) %>% bindEvent(input$reset_input)

        return(reactive({
            list("legend" = global_coverage_pathogen_antibiotic_legend())
        }))
    })
}
