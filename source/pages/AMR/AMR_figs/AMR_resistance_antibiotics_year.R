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
resistance_antibiotics_year_ui <- function(id) {
    ns <- NS(id)

    div(
        id = "plot-resistance-antibiotics-year", class = "map-container", style = "padding-bottom: 25px;", # margin-bottom: 250px;",
        div(class = "section-head", "Resistance to antibiotics in the selected calendar year"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                "Percentage resistance to antibiotics under surveillance in all countries, territories, and areas (CTAs) reporting \u2265 10 bacteriologically confirmed infections (BCIs) with antibiotic susceptibility test (AST) results, compared to in CTAs where the reported number per million population was above the 75th percentile. Percentage resistance is measured by the median (interquartile range) of the  percentages reported by individual CTAs. Median resistance considering CTAs above the 75th percentile is only shown if \u2265 4 CTAs reported \u2265 10 BCIs with AST in the selected year."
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
        # Filter section
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
                div(
                    class = "me-5",
                    selectizeInput(ns("year-select"),
                        label = "Year",
                        choices = max(g_yearRange):2020
                    )
                ),
                div(
                    class = "me-5",
                    selectizeInput(ns("region-select"),
                        label = "Region",
                        choices = g_glassRegions
                    )
                ),
                div(
                    class = "me-5",
                    selectizeInput(ns("infsys-select"),
                        label = "Infectious syndrome",
                        choices = append(g_specimen_lookup, c("SDG Indicator: Bloodstream" = "SDG"), after = 1)
                    )
                ),
                div(
                    class = "me-5 pathogen-input",
                    selectizeInput(ns("pathogen-select"),
                        label = "Bacterial pathogen",
                        choices = NULL
                    )
                )
            )
        ),
        uiOutput(ns("resistance_antibiotics_charts_wrapper")) |> g_Spinner()
    )
}


# server module component
resistance_antibiotics_year_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns


            # Fixed variables -----------------------------------------------------------------------------


            sdg_pathogen_choices <- c("Escherichia coli", "Staphylococcus aureus")
            sdg_pathogen_ab_mapping <- list(
                "Escherichia coli" = c("Third generation cephalosporins resistance"),
                "Staphylococcus aureus" = c("Methicillin resistance")
            )

            # Reactives ----------------------------------------------------------------------------------


            resistance_antibiotics_year_data <- reactive({
                req(input[["year-select"]])
                req(input[["region-select"]])
                req(input[["infsys-select"]])
                req(input[["pathogen-select"]])

                year <- input[["year-select"]]
                region <- input[["region-select"]]
                infsys <- input[["infsys-select"]]
                pathogen <- input[["pathogen-select"]]

                # SDG Indicator is handled downstream, so we need a workaround to actually retrieve data here
                if (infsys == "SDG") {
                    infsys <- "BLOOD"
                }

                return(xm_get_resistance_antibiotics_year_data(year, region, infsys, pathogen))
            })


            resistance_antibiotics_year_region_data <- reactive({
                req(resistance_antibiotics_year_data())

                region_data <- resistance_antibiotics_year_data() |>
                    xm_process_resistance_antibiotics_year_data(grouping = "region")
            })


            resistance_antibiotics_year_country_data <- reactive({
                req(resistance_antibiotics_year_data())

                region_data <- resistance_antibiotics_year_data() |>
                    xm_process_resistance_antibiotics_year_data(grouping = "country")
            })

            resistance_antibiotics_year_pathogen_choices <- reactive({
                year <- input[["year-select"]]
                region <- input[["region-select"]]
                infsys <- input[["infsys-select"]]

                # Hard coded edge cases for SDG Pathogen choices
                if (infsys == "SDG") {
                    return(sdg_pathogen_choices)
                }

                xm_get_resistance_antibiotics_choices(year, region, infsys)
            })


            # Input controls ------------------------------------------------------------------------------


            # listen to the input and update other related filter
            observeEvent(input[["infsys-select"]],
                {
                    req(resistance_antibiotics_year_pathogen_choices())

                    choices <- resistance_antibiotics_year_pathogen_choices()
                    selectedSpecimen <- input[["infsys-select"]]

                    if (selectedSpecimen == "BLOOD") {
                        choices <- choices[choices != "Staphylococcus aureus"]
                    }

                    updateSelectizeInput(session,
                        inputId = "pathogen-select",
                        choices = choices,
                        selected = choices[1],
                        option = list(render = I(g_renderPathogenSelectize))
                    )
                },
                ignoreInit = FALSE,
                ignoreNULL = TRUE,
                priority = 1
            )

            output[["resistance_antibiotics_charts"]] <- renderPlotly({
                req(resistance_antibiotics_year_region_data())
                req(resistance_antibiotics_year_country_data())

                resistance_antibiotics_box_plots(
                    region_data = resistance_antibiotics_year_region_data(),
                    country_data = resistance_antibiotics_year_country_data(),
                    sdg_pathogen_ab_mapping = sdg_pathogen_ab_mapping,
                    selectedRegion = input[["region-select"]],
                    selectedSpecimen = input[["infsys-select"]],
                    selectedPathogen = input[["pathogen-select"]]
                )
            })


            output[["resistance_antibiotics_charts_wrapper"]] <- renderUI({
                validate(need(
                    nrow(resistance_antibiotics_year_region_data()) > 0 &&
                        nrow(resistance_antibiotics_year_country_data()) > 0,
                    "No data available for the selected filters"
                ), errorClass = "no-data-plot")

                div(
                    class = "d-flex flex-wrap",
                    plotlyOutput(ns("resistance_antibiotics_charts"), height = "100%")
                )
            })


            # Download handlers ---------------------------------------------------------------------------


            download_title <- "Resistance to antibiotics in "
            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    region_name <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    infsys_name <- names(g_specimen_lookup_with_sdg)[g_specimen_lookup_with_sdg == input[["infsys-select"]]]

                    return(sprintf(
                        "%s%s_%s-%s.csv",
                        download_title,
                        input[["year-select"]],
                        region_name,
                        infsys_name
                    ))
                },
                content = function(con) {
                    # Create display variables for data download
                    region_name <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    infsys_name <- names(g_specimen_lookup_with_sdg)[g_specimen_lookup_with_sdg == input[["infsys-select"]]]
                    infsys_value <- infsys_name

                    if (infsys_name == "SDG") {
                        infsys_value <- "BLOOD"
                    }
                    selected_pathogen <- input[["pathogen-select"]]


                    # Edge case for missing data
                    if (nrow(resistance_antibiotics_year_region_data()) == 0 &&
                        nrow(resistance_antibiotics_year_country_data()) == 0) {
                        sink(con)
                        cat("Filters\n")
                        cat(paste0("Region filter: ", region_name, "\n"))
                        cat(paste0("Infection syndrome filter: ", infsys_value, "\n"))
                        cat(paste0("Bacterial pathogen filter: ", selected_pathogen))

                        cat("\n\n")

                        cat("No data available for the selected filters")
                        return(sink())
                    }

                    # In this case, we have data to download

                    # Get unformatted region / country data for transformation below
                    region_data <- resistance_antibiotics_year_region_data()

                    # Extract BCI / AST data for region and country
                    bci_withast_data <- format_resistance_antibiotics_year_region_data(region_data, type = "BCI")
                    cta_above75_data <- format_resistance_antibiotics_year_region_data(region_data, type = "AST")

                    # Extract country data (pre-formatted due to extra requirements for Region name etc)
                    country_data <- format_resistance_antibiotics_year_country_dl_data(resistance_antibiotics_year_country_data())

                    # If this is SDG, filter down to AntibioticName from sdg_pathogen_ab_mapping
                    if (input[["infsys-select"]] == "SDG") {
                        bci_withast_data <- bci_withast_data %>%
                            dplyr::filter(AntibioticName %in% sdg_pathogen_ab_mapping[[selected_pathogen]])
                        cta_above75_data <- cta_above75_data %>%
                            dplyr::filter(AntibioticName %in% sdg_pathogen_ab_mapping[[selected_pathogen]])
                        country_data <- country_data %>%
                            dplyr::filter(AntibioticName %in% sdg_pathogen_ab_mapping[[selected_pathogen]])
                    }

                    # Add Specimen column to first column of data
                    bci_withast_data <- cbind("Specimen" = infsys_value, bci_withast_data)
                    cta_above75_data <- cbind("Specimen" = infsys_value, cta_above75_data)
                    country_data <- cbind("Specimen" = infsys_value, country_data)

                    # Re-order data frames to match expected names / order of output
                    bci_withast_data <- bci_withast_data %>%
                        dplyr::select(Specimen, PathogenName, AntibioticName,
                            Min, Q1, Median, Q3, Max,
                            CTAsCount = CTA_Total, TotalBCIsWithAST = BCI_Total
                        )
                    cta_above75_data <- cta_above75_data %>%
                        dplyr::select(Specimen, PathogenName, AntibioticName,
                            Min, Q1, Median, Q3, Max,
                            CTAsCount = CTA_Total, TotalBCIsWithAST = BCI_Total
                        )



                    # Start a sink file with a CSV extension
                    sink(con)
                    cat("Filters\n")
                    cat(paste0("Region filter: ", region_name, "\n"))
                    cat(paste0("Infection syndrome filter: ", infsys_value, "\n"))
                    cat(paste0("Bacterial pathogen filter: ", selected_pathogen))
                    cat("\n\n")


                    cat("Summary values with at least 10 BCIs with AST results\n")
                    write.table(bci_withast_data, row.names = FALSE, sep = ",")

                    cat("\n\n")
                    cat("Summary values that consider CTAs with testing coverage above the 75th percentile\n")
                    write.table(cta_above75_data, row.names = FALSE, sep = ",")

                    cat("\n\n")
                    cat("Data for boxplots\n")
                    write.table(country_data, row.names = FALSE, sep = ",")

                    sink()
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    region_name <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    infsys_name <- names(g_specimen_lookup_with_sdg)[g_specimen_lookup_with_sdg == input[["infsys-select"]]]

                    return(sprintf(
                        "%s%s_%s-%s.png",
                        download_title,
                        input[["year-select"]],
                        region_name,
                        infsys_name
                    ))
                },
                content = function(file) {
                    region_name <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    selected_specimen <- input[["infsys-select"]]

                    if (nrow(resistance_antibiotics_year_region_data()) == 0 &&
                        nrow(resistance_antibiotics_year_country_data()) == 0) {
                        filters <- list(
                            "Region" = region_name,
                            "Infection syndrome" = names(g_specimen_lookup_with_sdg)[g_specimen_lookup_with_sdg == selected_specimen],
                            "Bacterial pathogen" = input[["pathogen-select"]]
                        )

                        g_getImageDownloader(createNotAvailablePlot(ml = 0, mr = 15, mt = 0),
                            file,
                            plotTitle = download_title, filters = filters, height = 400, width = 1280
                        )
                    } else {
                        resistance_antibiotics_box_plots(
                            region_data = resistance_antibiotics_year_region_data(),
                            country_data = resistance_antibiotics_year_country_data(),
                            sdg_pathogen_ab_mapping = sdg_pathogen_ab_mapping,
                            selectedRegion = region_name,
                            selectedSpecimen = input[["infsys-select"]],
                            selectedPathogen = input[["pathogen-select"]],
                            download = TRUE,
                            file = file,
                            dlTitle = download_title
                        )
                    }
                }
            )
        }
    )
}
