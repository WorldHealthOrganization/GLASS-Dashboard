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


# ui module component
ts_resistance_antibiotics_ui <- function(id) {
    ns <- NS(id)

    div(
        id = "plot-ts-resistance-antibiotics", class = "map-container",
        div(class = "section-head", "Time series of resistance to antibiotics"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                tags$p(
                    "Percentage resistance to antibiotics is shown only for countries, territories, and areas (CTAs) that report \u2265 10 bacteriologically confirmed infections (BCIs) with antimicrobial susceptibility test (AST) results for at least 70% of the calendar years in the time series."
                ),
                tags$p(
                    "Percentage resistance is summarized by the median and interquartile range of individual CTA observations over time if data were available from \u2265 5 CTAs."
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
        # Filters (options are reactively generated based on available data)
        tagList(
            div(
                class = "amr-filter d-flex flex-wrap",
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
                        label = "Infection type",
                        choices = append(g_specimen_lookup, c("SDG Indicator: Bloodstream" = "SDG"), after = 1)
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
                    class = "me-5",
                    selectizeInput(ns("antibiotic-select"),
                        label = "Antibiotic",
                        choices = NULL
                    )
                )
            )
        ),
        uiOutput(ns("ts_resistance_antibiotics_section")) |> g_Spinner()
    )
}

# server module component
ts_resistance_antibiotics_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns


            # Fixed variables -----------------------------------------------------------------------------


            sdg_pathogen_choices <- c("Escherichia coli", "Staphylococcus aureus")
            sdg_pathogen_ab_mapping <- list(
                "Escherichia coli" = c("Third-generation cephalosporins"),
                "Staphylococcus aureus" = c("Methicillin resistance")
            )


            # Reactives -----------------------------------------------------------------------------------


            ts_resistance_antibiotics_data <- reactive({
                req(input[["region-select"]])
                req(input[["infsys-select"]])
                req(input[["pathogen-select"]])
                req(input[["antibiotic-select"]])

                region <- input[["region-select"]]
                infsys <- input[["infsys-select"]]
                pathogen <- input[["pathogen-select"]]
                antibiotic <- input[["antibiotic-select"]]

                # SDG Indicator is handled downstream, so we need a workaround to actually retrieve data here
                if (infsys == "SDG") {
                    infsys <- "BLOOD"
                }

                xm_get_ts_resistance_antibiotics_data(region, infsys, pathogen, antibiotic)
            })

            ts_resistance_antibiotics_choices <- reactive({
                req(input[["region-select"]])

                region <- input[["region-select"]]
                xm_get_ts_resistance_antibiotics_choices(region)
            })


            ts_resistance_antibiotics_report_data <- reactive({
                req(ts_resistance_antibiotics_choices())

                pathogens <- ts_resistance_antibiotics_choices() |>
                    dplyr::pull(Pathogen) |>
                    unique()

                antibiotics <- ts_resistance_antibiotics_choices() |>
                    dplyr::pull(Antibiotic) |>
                    unique()
            })


            # reactiveValues to hold the current previous selections, this exist so the filter won't reset everytime they select the related parents filter
            selected_ts_resistance_values <- reactiveValues(infsys = NULL, pathogen = NULL, antibiotic = NULL)


            # UI Elements ---------------------------------------------------------------------------------

            # render left panel, which shows the BCIs and CTAs count
            output[["amr_ts_resistance_antibiotics_info"]] <- renderUI({
                req(nrow(ts_resistance_antibiotics_data()) > 0)

                summary_data <- ts_resistance_antibiotics_data() |>
                    xm_process_ts_resistance_antibiotics_data(type = "IQR")

                CTAVal <- unique(summary_data$NumCTAs)
                BCIVal <- unique(summary_data$TotalBCIsWithAST)

                BCIVal <- ifelse(
                    nchar(BCIVal) > 4,
                    format(BCIVal, big.mark = " "),
                    BCIVal
                )

                tagList(
                    div(
                        class = "ts-resistance-antibiotics-info",
                        div(
                            div(
                                tags$b("CTAs: "),
                                CTAVal
                            ),
                            div(
                                tags$b("BCIs: "),
                                BCIVal
                            )
                        )
                    )
                )
            })

            # render center panel which contains CTA line chart
            output[["amr_ts_resistance_antibiotics_ctas_plot"]] <- renderUI({
                hasData <- TRUE

                cta_data <- ts_resistance_antibiotics_data() |>
                    xm_process_ts_resistance_antibiotics_data(type = "CTA")

                if (nrow(cta_data) > 0) {
                    ctaPlot <- getCTAResistPercentagePlot(cta_data) |>
                        plotly::config(displayModeBar = FALSE) %>%
                        onRender(jsCode = js_func_cta_resist_percentage_plot)
                } else {
                    hasData <- FALSE
                }


                div(
                    class = "ts-resistance-antibiotics-plot-container",
                    div(
                        class = "ts-resistance-antibiotics-title-container",
                        div(
                            class = paste("ts-resistance-antibiotics-title", ifelse(!hasData, "no-data", "")),
                            "Countries, territories and areas (CTAs)"
                        )
                    ),
                    if (hasData) {
                        div(
                            id = "ts-resistance-antibiotics-plotly-container",
                            renderPlotly(ctaPlot)
                        )
                    } else {
                        div(
                            class = "no-data-plot",
                            "Not available for selected filters"
                        )
                    }
                )
            })

            # render interquartile line chart
            output[["amr_ts_resistance_antibiotics_iqr_plot"]] <- renderUI({
                req(ts_resistance_antibiotics_data())

                iqr_data <- ts_resistance_antibiotics_data() |>
                    xm_process_ts_resistance_antibiotics_data(type = "IQR")

                hasData <- TRUE
                if (max(iqr_data$NumCTAs) >= 5) {
                    iqrPlot <- getIQRResistPlot(iqr_data) |>
                        plotly::config(displayModeBar = FALSE)
                } else {
                    hasData <- FALSE
                }

                div(
                    class = "ts-resistance-antibiotics-plot-container",
                    div(
                        class = "ts-resistance-antibiotics-title-container",
                        div(
                            class = paste("ts-resistance-antibiotics-title", ifelse(!hasData, "no-data", "")),
                            "Median (IQR)"
                        )
                    ),
                    if (hasData) {
                        div(
                            renderPlotly(iqrPlot)
                        )
                    } else {
                        div(
                            class = "no-data-plot",
                            "Not available for selected filters"
                        )
                    }
                )
            })

            # calling all 3 renderUI above
            output[["ts_resistance_antibiotics_section"]] <- renderUI({
                tagList(
                    div(
                        class = "d-flex flex-wrap ts-resistance-antibiotics-plots-container",
                        div(
                            class = "col-2",
                            uiOutput(ns("amr_ts_resistance_antibiotics_info"), class = "h-100")
                        ),
                        div(
                            class = "col-5",
                            uiOutput(ns("amr_ts_resistance_antibiotics_ctas_plot"))
                        ),
                        div(
                            class = "col-5",
                            uiOutput(ns("amr_ts_resistance_antibiotics_iqr_plot"))
                        )
                    )
                )
            })


            # Observers -----------------------------------------------------------------------------------


            # listen to the infection type input and update available pathogen values
            observeEvent(input[["infsys-select"]],
                {
                    req(
                        input[["region-select"]],
                        input[["infsys-select"]]
                    )

                    if (input[["infsys-select"]] == "SDG") {
                        choices <- sdg_pathogen_choices
                    } else {
                        choices <- ts_resistance_antibiotics_choices() |>
                            dplyr::filter(InfSys == input[["infsys-select"]]) |>
                            dplyr::pull(Pathogen) |>
                            unique()
                    }

                    # if the previous selected value is still available, then use it, otherwise use the first value
                    if (!is.null(selected_ts_resistance_values$pathogen) &&
                        selected_ts_resistance_values$pathogen %in% choices) {
                        selected <- selected_ts_resistance_values$pathogen
                    } else {
                        selected <- choices[1]
                    }

                    # resetting values to trigger changes on children filter
                    runjs(paste0('Shiny.setInputValue("', ns("pathogen-select"), '", null, {priority: "event"});'))
                    updateSelectizeInput(
                        session,
                        inputId = "pathogen-select",
                        choices = choices,
                        selected = selected,
                        option = list(render = I(g_renderPathogenSelectize))
                    )
                },
                ignoreInit = FALSE,
                ignoreNULL = TRUE
            )

            # listen to the pathogen input and update available antibiotic values
            observeEvent(input[["pathogen-select"]],
                {
                    req(
                        input[["region-select"]],
                        input[["infsys-select"]],
                        input[["pathogen-select"]]
                    )

                    if (input[["infsys-select"]] == "SDG") {
                        choices <- sdg_pathogen_ab_mapping[[input[["pathogen-select"]]]]
                    } else {
                        choices <- ts_resistance_antibiotics_choices() |>
                            dplyr::filter(InfSys == input[["infsys-select"]]) |>
                            dplyr::filter(Pathogen == input[["pathogen-select"]]) |>
                            dplyr::pull(Antibiotic) |>
                            unique()
                    }



                    # if the previous selected value is still available, then use it, otherwise use the first value
                    if (!is.null(selected_ts_resistance_values$antibiotic) &&
                        selected_ts_resistance_values$antibiotic %in% choices) {
                        selected <- selected_ts_resistance_values$antibiotic
                    } else {
                        selected <- choices[1]
                    }

                    # resetting values to trigger changes on children filter
                    runjs(paste0('Shiny.setInputValue("', ns("antibiotic-select"), '", null, {priority: "event"});'))
                    updateSelectizeInput(session,
                        inputId = "antibiotic-select",
                        choices = choices, selected = selected
                    )
                },
                ignoreInit = TRUE,
                ignoreNULL = TRUE
            )

            # listen to the input and update other related filter
            observeEvent(input[["antibiotic-select"]],
                {
                    req(input[["antibiotic-select"]])

                    # update current selection to the reactiveValues
                    selected_ts_resistance_values$antibiotic <- input[["antibiotic-select"]]
                },
                ignoreInit = TRUE,
                ignoreNULL = TRUE
            )


            # Download handlers ---------------------------------------------------------------------------


            download_title <- sprintf(
                "Time series of resistance to antibiotics (%s-%s)",
                min(ts_resistance_year_range),
                max(ts_resistance_year_range)
            )

            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    return(sprintf(
                        "%s_%s-%s.csv",
                        download_title,
                        names(g_glassRegions)[g_glassRegions == input[["region-select"]]],
                        input[["infsys-select"]]
                    ))
                },
                content = function(con) {
                    selectedRegion <- input[["region-select"]]
                    selectedSpecimen <- input[["infsys-select"]]
                    selectedAntibiotic <- input[["antibiotic-select"]]
                    selectedPathogen <- input[["pathogen-select"]]

                    if (selectedSpecimen == "SDG") {
                        specimen_value <- "BLOOD"
                    } else {
                        specimen_value <- selectedSpecimen
                    }


                    # Retrieve region level data for time series (IQR)
                    iqr_data <- ts_resistance_antibiotics_data() |>
                        xm_process_ts_resistance_antibiotics_data(type = "IQR") |>
                        dplyr::mutate(
                            Specimen = specimen_value,
                            PathogenName = selectedPathogen,
                            AbTargets = selectedAntibiotic
                        ) |>
                        dplyr::select(
                            Year, Specimen, PathogenName, AbTargets,
                            Min, Q1, Median, Q3, Max
                        )


                    # Retrieve country level data for line plots
                    country_data <- ts_resistance_antibiotics_data()

                    # Join with region mapping to get the WHO Region Name
                    region_mapping <- g_region_mapping |>
                        dplyr::mutate(GEO_CODE_M49 = as.numeric(GEO_CODE_M49))

                    country_data <- country_data |>
                        xm_process_ts_resistance_antibiotics_data(type = "CTA") |>
                        dplyr::mutate(
                            Specimen = specimen_value,
                            PathogenName = selectedPathogen,
                            AbTargets = selectedAntibiotic
                        ) |>
                        dplyr::left_join(region_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49")) |>
                        dplyr::mutate(WHORegionName = sapply(GROUP_CODE, function(x) names(g_glassRegions)[g_glassRegions == x])) |>
                        dplyr::select(
                            Iso3 = DIM_GEO_CODE_ISO3, CountryTerritoryArea,
                            WHORegionName, Year, Specimen, PathogenName, AbTargets,
                            TotalSpecimenIsolates, InterpretableAST, Resistant, PercentResistant
                        )


                    sink(con)
                    cat("Filters\n")
                    cat(paste0("Region filter: ", names(g_glassRegions)[g_glassRegions == selectedRegion], "\n"))
                    cat(paste0("Infection type filter: ", names(g_specimen_lookup_with_sdg[g_specimen_lookup_with_sdg == selectedSpecimen]), "\n"))
                    cat(paste0("Bacterial pathogen filter: ", selectedPathogen, "\n"))
                    cat(paste0("Antibiotic filter: ", selectedAntibiotic))
                    cat("\n\n")
                    cat("Data for time series\n")
                    write.table(iqr_data, row.names = FALSE, sep = ",")

                    cat("\n\n")

                    cat("Data for line plots for individual CTAs\n")
                    write.table(country_data, row.names = FALSE, sep = ",")

                    sink()
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    return(sprintf(
                        "%s_%s-%s.png",
                        download_title,
                        names(g_glassRegions)[
                            g_glassRegions == input[["region-select"]]
                        ],
                        input[["infsys-select"]]
                    ))
                },
                content = function(con) {
                    selectedRegion <- input[["region-select"]]
                    selectedSpecimen <- input[["infsys-select"]]
                    selectedAntibiotic <- input[["antibiotic-select"]]
                    selectedPathogen <- input[["pathogen-select"]]

                    # -- annotation plot --
                    summary_data <- ts_resistance_antibiotics_data() |>
                        xm_process_ts_resistance_antibiotics_data(type = "IQR")

                    CTAVal <- unique(summary_data$NumCTAs)
                    BCIVal <- unique(summary_data$TotalBCIsWithAST)
                    BCIVal <- ifelse(
                        nchar(BCIVal) > 4,
                        format(BCIVal, big.mark = " "),
                        BCIVal
                    )

                    annotationPlot <- getAnnotationPlot(
                        CTAVal,
                        BCIVal,
                        totalPlotCount = 1
                    )
                    # --------------

                    # -- cta plot --
                    if (nrow(ts_resistance_antibiotics_data()) > 0) {
                        cta_data <- ts_resistance_antibiotics_data() |>
                            xm_process_ts_resistance_antibiotics_data(
                                type = "CTA"
                            )

                        ctaPlot <- getCTAResistPercentagePlot(
                            cta_data,
                            download = TRUE
                        ) |>
                            plotly::config(displayModeBar = FALSE) %>%
                            onRender(
                                jsCode = js_func_cta_resist_percentage_plot
                            )
                    } else {
                        ctaPlot <- createNotAvailablePlot(
                            text = "<b>Not available for<br>selected filters</b>"
                        ) %>%
                            addTSResistanceAntiColumnTitle(
                                title = "Countries, territories and areas (CTAs)"
                            )
                    }
                    # --------------

                    # -- iqr plot --
                    iqr_data <- ts_resistance_antibiotics_data() |>
                        xm_process_ts_resistance_antibiotics_data(type = "IQR")

                    if (max(iqr_data$NumCTAs) >= 5) {
                        iqrPlot <- getIQRResistPlot(iqr_data) |>
                            plotly::config(displayModeBar = FALSE)
                    } else {
                        iqrPlot <- createNotAvailablePlot(
                            text = "<b>Not available for<br>selected filters</b>"
                        ) %>%
                            addTSResistanceAntiColumnTitle(
                                title = "Median (IQR)"
                            )
                    }
                    # --------------

                    panelSubplot <- subplot(
                        annotationPlot,
                        ctaPlot,
                        iqrPlot,
                        nrows = 1,
                        titleX = TRUE,
                        titleY = TRUE,
                        margin = c(0.045, 0.045, 0, 0),
                        widths = c(0.25, 0.395, 0.355),
                        which_layout = 2
                    ) %>%
                        layout(
                            showlegend = FALSE,
                            autosize = TRUE,
                            margin = list(t = 60)
                        )

                    filters <- list(
                        "Region" = selectedRegion,
                        "Infection type" = names(g_specimen_lookup_with_sdg[
                            g_specimen_lookup_with_sdg == selectedSpecimen
                        ]),
                        "Bacterial pathogen" = setPathogenNameItalic(
                            selectedPathogen
                        ),
                        "Antibiotic" = selectedAntibiotic
                    )

                    g_getImageDownloader(
                        panelSubplot,
                        con,
                        plotTitle = download_title,
                        height = 400,
                        width = 1200,
                        filters = filters,
                        marginBottom = 30
                    )
                }
            )

            all_ts_resistance_antibiotics_data <- list(
                "choices" = ts_resistance_antibiotics_choices(),
                "data" = ts_resistance_antibiotics_report_data()
            )

            return(all_ts_resistance_antibiotics_data)
        }
    )
}
