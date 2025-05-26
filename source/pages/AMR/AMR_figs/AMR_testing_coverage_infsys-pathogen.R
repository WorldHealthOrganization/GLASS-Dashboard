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


testing_coverage_infsys_pathogen_ui <- function(id) {
    ns <- NS(id)

    div(
        id = "plot-tc-infsys-pathogen", class = "map-container",
        div(class = "section-head", "Testing coverage by infectious syndrome and bacterial pathogen"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                tags$p(
                    "Progress in reporting of bacteriologically confirmed infections and their antibiotic susceptibility test results to GLASS-AMR, for infectious syndrome and bacterial pathogen combinations under surveillance."
                ),
                tags$p(
                    "IQR: Interquartile range"
                )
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
                    selectizeInput(ns("infsys-select"),
                        label = "Infectious syndrome",
                        choices = g_specimen_lookup,
                        selected = g_specimen_lookup[1]
                    )
                ),
                div(
                    selectizeInput(ns("region-select"),
                        label = "Region",
                        choices = g_glassRegions,
                        selected = g_glassRegions[1]
                    )
                )
            )
        ),
        uiOutput(ns("testing_coverage_infsys_pathogen_charts")) %>% g_Spinner()
    )
}



testing_coverage_infsys_pathogen_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns

            # Reactives -----------------------------------------------------------------------------------


            testing_coverage_infsys_pathogen_data <- reactive({
                req(input[["infsys-select"]], input[["region-select"]])

                selected_infsys <- input[["infsys-select"]]
                selected_region <- input[["region-select"]]

                data <- xm_get_testing_coverage_infsys_pathogen_data(selected_infsys, selected_region)
            }) |>
                bindCache(input[["infsys-select"]], input[["region-select"]])



            testing_coverage_infsys_pathogen_region_data <- reactive({
                req(testing_coverage_infsys_pathogen_data())

                testing_coverage_infsys_pathogen_data() |>
                    xm_process_testing_coverage_infsys_pathogen_data(grouping = "region")
            })

            testing_coverage_infsys_pathogen_country_data <- reactive({
                req(testing_coverage_infsys_pathogen_data())

                testing_coverage_infsys_pathogen_data() |>
                    xm_process_testing_coverage_infsys_pathogen_data(grouping = "country")
            })


            testing_coverage_infsys_pathogen_all_charts <- reactive({
                req(testing_coverage_infsys_pathogen_region_data())
                req(testing_coverage_infsys_pathogen_country_data())

                selectedSyndrome <- input[["infsys-select"]]
                selectedRegion <- input[["region-select"]]

                testing_coverage_infsys_pathogen_chart(testing_coverage_infsys_pathogen_region_data(),
                    testing_coverage_infsys_pathogen_country_data(),
                    selectedRegion, selectedSyndrome,
                    windowWidth = screenDims$windowWidth,
                    yearRange = g_yearRange
                )
            })


            # Individual column outputs -------------------------------------------------------------------


            # render each column of category based on reactive assign ID-col-X
            output[["testing_coverage_infsys_pathogen-col-1"]] <- renderPlotly({
                req(testing_coverage_infsys_pathogen_all_charts())
                testing_coverage_infsys_pathogen_all_charts()[[1]]
            })

            output[["testing_coverage_infsys_pathogen-col-2"]] <- renderPlotly({
                req(testing_coverage_infsys_pathogen_all_charts())
                testing_coverage_infsys_pathogen_all_charts()[[2]]
            })

            output[["testing_coverage_infsys_pathogen-col-3"]] <- renderPlotly({
                req(testing_coverage_infsys_pathogen_all_charts())
                testing_coverage_infsys_pathogen_all_charts()[[3]]
            })

            output[["testing_coverage_infsys_pathogen-col-4"]] <- renderPlotly({
                req(testing_coverage_infsys_pathogen_all_charts())
                testing_coverage_infsys_pathogen_all_charts()[[4]]
            })


            # Parent element for all charts in grid -------------------------------------------------------


            output[["testing_coverage_infsys_pathogen_charts"]] <- renderUI({
                req(testing_coverage_infsys_pathogen_all_charts())

                # pass in the ID based on the output ID above minus col-X, this method would return UI Element
                getBCIsPanelPlot(ns, "testing_coverage_infsys_pathogen")
            })


            # Download handlers ---------------------------------------------------------------------------


            download_title <- "Testing coverage by infectious syndrome and bacterial pathogen"

            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    specimen <- input[["infsys-select"]]
                    return(sprintf(
                        "%s_%s-%s.csv",
                        download_title,
                        specimen,
                        selected_region
                    ))
                },
                content = function(con) {
                    available_pathogens <- sort(unique(testing_coverage_infsys_pathogen_region_data()$PathogenName))
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    specimen <- input[["infsys-select"]]


                    # Iterate over the pathogens and format regional data for each, joining the dataframes together
                    # For this group, we need to rename and keep only the whole numbers
                    cta_data <- lapply(available_pathogens, function(cur_pathogen) {
                        format_testing_coverage_infsys_pathogen_data(testing_coverage_infsys_pathogen_region_data(),
                            pathogen = cur_pathogen, mapping = "R_CTA"
                        )
                    }) %>%
                        dplyr::bind_rows() %>%
                        dplyr::mutate(Specimen = specimen) %>%
                        select(Year, Specimen, PathogenName,
                            "CTAs with Reported BCIs" = Total,
                            "CTAs with Reported BCIs with AST >= 80 BCIs" = WithAST
                        )


                    # For this group, we need to rename and keep only the whole numbers
                    bci_data <- lapply(available_pathogens, function(cur_pathogen) {
                        format_testing_coverage_infsys_pathogen_data(testing_coverage_infsys_pathogen_region_data(),
                            pathogen = cur_pathogen, mapping = "R_BCI"
                        )
                    }) %>%
                        dplyr::bind_rows() %>%
                        dplyr::mutate(Specimen = specimen) %>%
                        select(Year, Specimen, PathogenName,
                            "Total BCIs" = Total,
                            "Total BCIs with AST" = WithAST
                        )

                    iqr_data <- lapply(available_pathogens, function(cur_pathogen) {
                        format_testing_coverage_infsys_pathogen_data(testing_coverage_infsys_pathogen_region_data(),
                            pathogen = cur_pathogen, mapping = "R_IQR"
                        )
                    }) %>%
                        dplyr::bind_rows() %>%
                        dplyr::mutate(Specimen = specimen) %>%
                        select(
                            Year, Specimen, PathogenName,
                            Min, Q1, Median, Q3, Max
                        )


                    # Merge the dataframes together into a single dataframe
                    dl_data <- cta_data %>%
                        merge(bci_data, by = c("Year", "Specimen", "PathogenName")) %>%
                        merge(iqr_data, by = c("Year", "Specimen", "PathogenName")) %>%
                        arrange(PathogenName)

                    filters <- list(
                        "Infection syndrome" = names(g_specimen_lookup[g_specimen_lookup == specimen]),
                        "Region" = selected_region
                    )

                    data_dl_helper(con, dl_data, filters = filters)
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    specimen <- input[["infsys-select"]]

                    return(sprintf(
                        "%s_%s-%s.png",
                        download_title,
                        specimen,
                        selected_region
                    ))
                },
                content = function(con) {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    specimen <- input[["infsys-select"]]

                    fig <- testing_coverage_infsys_pathogen_chart(testing_coverage_infsys_pathogen_region_data(),
                        testing_coverage_infsys_pathogen_country_data(),
                        selected_region,
                        specimen,
                        windowWidth = screenDims$windowWidth,
                        download = TRUE,
                        file = con,
                        dlTitle = download_title,
                        yearRange = g_yearRange
                    )
                }
            )
        }
    )
}
