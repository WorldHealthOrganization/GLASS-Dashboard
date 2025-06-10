#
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
#
#

get_base_data <- function() {
    DATA_AWR <- data_AMU %>%
        filter(am_groups %like% "Antibacterials") %>%
        mutate(ATC5 = case_when(
            ATC5 == "J01AA08" & ROA == "O" ~ "J01AA08_O",
            ATC5 == "J01AA08" & ROA == "P" ~ "J01AA08_P",
            ATC5 == "J01XX01" & ROA == "O" ~ "J01XX01_O",
            ATC5 == "J01XX01" & ROA == "P" ~ "J01XX01_P",
            TRUE ~ ATC5
        )) %>%
        mutate(ATC5 = as.character(ATC5)) %>%
        left_join(atc_aware, by = c("ATC5")) %>%
        group_by(COUNTRY, AWR, YEAR) %>%
        dplyr::summarise(DDD = sum(DDD), DID = sum(DID)) %>%
        ungroup() %>%
        group_by(COUNTRY, YEAR) %>%
        dplyr::mutate(TOTAL_DDD = sum(DDD)) %>%
        mutate(PROP = 100 * DDD / TOTAL_DDD) %>%
        ungroup() %>%
        select(COUNTRY, AWR, DID, DDD, PROP, YEAR) %>%
        mutate(AWR_NAME = case_when(
            AWR == "A" ~ "Access",
            AWR == "W" ~ "Watch",
            AWR == "R" ~ "Reserve",
            TRUE ~ "Not classified/Not recommended"
        )) %>%
        replace_na(list(AWR = "N", AWR_NAME = "Not classified/Not recommended")) %>%
        mutate(COLOR = case_when(
            AWR == "A" ~ "#53AF32",
            AWR == "W" ~ "#FFCC00",
            AWR == "R" ~ "#E30614",
            AWR == "N" ~ "#9A9A9A"
        ))

    # set order of stacked bar chart
    DATA_AWR$AWR_NAME <- factor(DATA_AWR$AWR_NAME, levels = c("Access", "Watch", "Reserve", "Not classified/Not recommended"))

    return(DATA_AWR)
}

amu_use_by_aware_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/aware/usage_plot.R")
    source("source/pages/AMU/AMU_figs/AMU_aware_proportion.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        base_data <- get_base_data()

        reactive_vals <- amu_filter_reactive_values(input)
        filtered_data <- reactive({
            base_data %>%
                filter(YEAR == input$year_select) %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                left_join(reactive_vals$fn_titles(), by = c("COUNTRY")) %>%
                mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))
        })

        output$filters_bar <- renderUI({
            generateFilterBar(ns, has_switch = FALSE)
        })

        # ------------ Proportion of volume ------------

        aware_proportion_data <- reactive({
            amu_aware_proportion_data(filtered_data())
        })

        output[["proportion_volume-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                filtered_data(),
                "Fig. 1. Proportion of the volume of antibiotics",
                input$year_select
            )

            tags$span(figure_title)
        })

        output[["proportion_volume-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))

            amu_aware_proportion_plot(aware_proportion_data())
        })

        # Download data
        output[["proportion_volume-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                # Generate fn, filters and csv export
                amc_data_dl_helper(con, aware_proportion_data(), input)
            }
        )

        # Download image
        output[["proportion_volume-dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- amu_aware_proportion_plot(aware_proportion_data(), isDownload = TRUE)

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                graph_height <- 120 * nrow(aware_proportion_data())

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by AWaRe classification",
                    filters = filters, width = 1500, height = graph_height, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )

        # ------------ Distribution plot ------------

        distribution_plot_server("distribution_plot", reactive_vals, filtered_data, "AWR_NAME")

        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                filtered_data(),
                "Fig. 2. Distribution of antibiotic use by AWaRe classification",
                input$year_select
            )

            tags$span(figure_title)
        })

        output[["distribution_plot-footnotes"]] <- renderUI({
            div(
                class = "amc-plot-footer",
                fn_plot_html(reactive_vals$fn_text(), display_mode = "OneLine")
            )
        })

        # Download data
        output[["distribution_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_d_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- filtered_data()
                dat <- fig_dat %>%
                    left_join(reactive_vals$fn_titles(), by = c("COUNTRY", "YEAR")) %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, AWR_NAME, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, input, reactive_vals$fn_text())
            }
        )

        # Download image
        output[["distribution_plot-dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_d_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                value_col <- ifelse(input[["distribution_plot-use_did"]], "DID", "PROP")

                fig <- create_distribution_plot(
                    filtered_data(),
                    "AWR_NAME",
                    value_col = value_col
                )

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select,
                    "Income" = input$income_select
                )

                graph_height <- max(300, (100 * length(unique(filtered_data()$AWR_NAME))) + 100)

                includes_uk <- "GBR" %in% usage_data()$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Distribution of use of antibiotics by AWaRe classification",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = c(), isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )

        # ------------ AWaRe classification ------------

        awareClasses <- c("Access" = "A", "Watch" = "W", "Reserve" = "R", "Not classified/Not recommended" = "N")

        usage_data <- reactive({
            aware_usage_plot_data(filtered_data(), sort = input[["usage_plot-sort_select"]], sortByDID = input[["usage_plot-use_did"]])
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                filtered_data(),
                "Fig. 3. Antibiotic use by AWaRe classification",
                input$year_select
            )

            tags$span(figure_title)
        })

        output[["usage_plot-legend"]] <- renderUI({
            req(reactive_vals$inputsReady())

            legendCategory <- c("#53AF32" = "Access", "#FFCC00" = "Watch", "#E30614" = "Reserve", "#9A9A9A" = "Not classified/Not recommended")
            showDIDPlot <- input[["usage_plot-use_did"]]

            line_70_legend <- NULL
            if (!showDIDPlot) {
                line_70_legend <- tagList(
                    div(
                        class = "d-flex justify-items-center",
                        div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 solid; padding-right: 5px; height: 50%; width: 15px;"),
                        div(class = "simple-legend-text", "70% Access target")
                    )
                )
            }

            generateHorizontalLegends(legendCategory, "AWaRe categories", additionalTextStyle = "white-space: normal;", legendWrap = TRUE, additionalElements = line_70_legend)
        })

        output[["usage_plot-footnotes"]] <- renderUI({
            req(reactive_vals$inputsReady())

            div(
                class = "amc-plot-footer",
                fn_plot_html(reactive_vals$fn_text())
            )
        })

        output[["usage_plot-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))

            showDIDPlot <- input[["usage_plot-use_did"]]
            aware_usage_plot(usage_data(), blankFN, showDIDPlot = showDIDPlot)
        })

        # Download data
        output[["usage_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- usage_data()
                dat <- fig_dat %>%
                    left_join(reactive_vals$fn_titles(), by = c("COUNTRY", "YEAR")) %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, AWR_NAME, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, input, reactive_vals$fn_text())
            }
        )

        # Download image
        output[["usage_plot-dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- aware_usage_plot(usage_data(), blankFN, input[["usage_plot-use_did"]], hasLegend = FALSE, isDownload = TRUE)

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                legendCategory <- c(
                    "#53AF32" = "Access",
                    "#FFCC00" = "Watch",
                    "#E30614" = "Reserve",
                    "#9A9A9A" = "Not classified/Not recommended"
                )
                line_70_legend <- NULL
                if (!input[["usage_plot-use_did"]]) {
                    line_70_legend <- tagList(
                        div(
                            class = "d-flex justify-items-center",
                            div(class = "simple-legend-indicator", style = "border-bottom: 2px #818383 solid; padding-right: 5px; height: 50%; width: 15px;"),
                            div(class = "simple-legend-text", "70% Access target")
                        )
                    )
                }

                legendElements <- tagList(
                    generateHorizontalLegends(legendCategory, "AWaRe categories", additionalElements = line_70_legend)
                )

                graph_height <- 30 * length(unique(usage_data()$CountryTerritoryArea)) + 160

                includes_uk <- "GBR" %in% usage_data()$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by AWaRe classification",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )


        # ------------ Time series ------------

        awareClassSelect <- selectInput(
            ns("ts_filter_select"),
            "AWaRe class",
            awareClasses,
            selected = "A"
        )
        output[["time_series-filters_bar"]] <- renderUI({
            generateTimeSeriesFilterBar(ns, awareClassSelect)
        })


        # Need to evaluate greedily to force the plot to re-render
        showDIDReactiveVal <- reactiveVal(FALSE)
        observeEvent(input$ts_display_switch, {
            showDIDReactiveVal(input$ts_display_switch)
        })

        filtered_ts_data <- reactive({
            req(!is.na(input$ts_filter_select))
            base_data %>%
                filter(AWR == input$ts_filter_select)
        })

        bg_colors <- c(
            "A" = "#EDF9E9",
            "W" = "#FFF8E5",
            "R" = "#FEE4E6",
            "N" = "#F5F5F5"
        )

        bg_color <- reactive({
            bg_colors[[input$ts_filter_select]]
        })

        ts_server <- AMU_time_series_plot_server("time_series", filtered_ts_data, "AWR_NAME", showDIDReactiveVal, bg_color = bg_color)

        output[["time_series-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe_time-series_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- ts_server$time_series_data() %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea, YEAR, Comparability,
                        "footnotes" = fn_l, AWR_NAME, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY), !is.na(YEAR)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                selectedCTAs <- unique(dat$CountryTerritoryArea)
                selectedCTAs <- selectedCTAs[!is.na(selectedCTAs)]

                filters <- list(
                    "AWaRe class" = names(which(input$ts_filter_select == awareClasses)),
                    "CTAs" = selectedCTAs
                )

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, footnote_text = ts_server$reactive_vals$fn_text(), filters_override = filters, isTimeSeries = TRUE)
            }
        )

        output[["time_series-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_time-series_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- ts_server$fig()

                filters <- list(
                    "AWaRe class" = names(which(input$ts_filter_select == awareClasses))
                )

                legendElements <- tagList(
                    generateHorizontalLegends(ts_server$legendCategories(), "Country, Territory, Area")
                )

                graph_height <- 350

                footnote <- ts_server$reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust_ts(names(ts_server$legendCategories()))

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by AWaRe classification",
                    filters = filters, width = 1200, height = graph_height, fn = footnote, isTimeSeries = TRUE, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )
    })
}
