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

amu_use_by_atc3_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/atc3/usage_plot.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        antibiotics <- data_AMU %>%
            select(ATC5, am_groups) %>%
            filter(am_groups %like% "Antibacterials") %>%
            mutate(ATC3 = substr(ATC5, 1, 4)) %>%
            left_join(atc_classification, by = c("ATC3" = "CODE")) %>%
            arrange(ATC3)

        atc_df <- antibiotics %>%
            select(ATC3, ATC_NAME) %>%
            distinct()
        atc_codes <- as.character(atc_df$ATC3)
        names(atc_codes) <- atc_df$ATC_NAME

        sort_options <- c("Alphabetical", atc_codes)

        observe({
            updateSelectInput(
                session,
                "usage_plot-sort_select",
                choices = sort_options,
            )
        })

        output$filters_bar <- renderUI({
            generateFilterBar(ns)
        })
        reactive_vals <- amu_filter_reactive_values(input)

        legendCategory <- c(
            "#EE30A7" = "Intestinal antiinfectives (A07AA)",
            "#A6418E" = "Tetracyclines (J01A)",
            "#FFD700" = "Amphenicols (J01B)",
            "#7CBDC1" = "Beta-lactam antibacterials, penicillins (J01C)",
            "#007295" = "Other beta-lactam antibacterials (J01D)",
            "#BED898" = "Sulfonamides and trimethoprim (J01E)",
            "#00AC8B" = "Macrolides, lincosamides and streptogramins (J01F)",
            "#F0E68C" = "Aminoglycoside antibacterials (J01G)",
            "#F08080" = "Quinolone antibacterials (J01M)",
            "#B8860B" = "Combinations of antibacterials (J01R)",
            "#D2B48C" = "Other antibacterials (J01X)",
            "#650D0E" = "Agents against amoebiasis and other protozoal diseases (P01A)"
        )

        base_data <- reactive({
            DATA_ATC3 <- reactive_vals$data_filtered() %>%
                inner_join(reactive_vals$DS()) %>%
                ungroup() %>%
                filter(am_groups %like% "Antibacterials") %>%
                mutate(ATC3 = substr(ATC5, 1, 4)) %>%
                group_by(COUNTRY, YEAR) %>%
                dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR, ATC3, TOTAL_DID) %>%
                dplyr::summarise(DID = sum(DID)) %>%
                ungroup() %>%
                mutate(PROP = (100 * DID) / TOTAL_DID) %>%
                left_join(atc_classification, by = c("ATC3" = "CODE")) %>%
                select(-c(NAME, LEVEL)) %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                left_join(atc_colors, by = c("ATC3" = "ATC")) %>%
                left_join(reactive_vals$fn_titles(), by = c("COUNTRY")) %>%
                mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, ""))) %>%
                select(COUNTRY, ATC3, DID, ATC_NAME, CountryTerritoryArea, CountryTerritoryAreaLabel, WHORegionName, COLOR, PROP)

            DATA_ATC3
        })


        distribution_plot_server("distribution_plot", reactive_vals, base_data, "ATC_NAME", sort_col = "ATC3")
        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())
            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 1. Distribution of antibiotic use by subgroup (ATC3)",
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
                return(paste0("data-amu_atc3", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- base_data()
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ATC3, ATC_NAME, DID, "Percentage (%)" = PROP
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
                return(paste0("plot-amu_atc3-distribution_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                value_col <- ifelse(input[["distribution_plot-use_did"]], "DID", "PROP")
                sort_col <- if (input[["distribution_plot-sort_select"]] == "Median") "Median" else "ATC3"

                fig <- create_distribution_plot(
                    base_data(),
                    "ATC_NAME",
                    value_col = value_col,
                    sort_col = sort_col
                )

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select,
                    "Income" = input$income_select
                )

                graph_height <- max(300, (100 * length(unique(base_data()$ATC3))) + 100)

                includes_uk <- "GBR" %in% base_data()$data$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Distribution of use of antibiotics by pharmacological subgroups (ATC3)",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = c(), isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )


        usage_plot_data <- reactive({
            sort <- input[["usage_plot-sort_select"]]
            showDIDPlot <- input[["usage_plot-use_did"]]
            fig_data <- atc3_usage_plot_data(base_data, sort = sort, sortByDID = showDIDPlot)
            list("data" = fig_data, colors = names(legendCategory))
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 2. Antibiotic use by subgroup (ATC3)",
                input$year_select
            )

            tags$span(figure_title)
        })

        output[["usage_plot-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))
            showDIDPlot <- input[["usage_plot-use_did"]]

            atc3_usage_plot(usage_plot_data(), blankFN, showDIDPlot)
        })


        output[["usage_plot-legend"]] <- renderUI({
            generateHorizontalLegends(legendCategory, "Pharmacological subgroups", additionalTextStyle = "white-space: normal;", extraClass = "legend-full-width")
        })

        output[["usage_plot-footnotes"]] <- renderUI({
            div(
                class = "amc-plot-footer",
                fn_plot_html(reactive_vals$fn_text())
            )
        })

        # Download data
        output[["usage_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_pharmacological-subgroup_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- usage_plot_data()$data
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ATC3, ATC_NAME, DID, "Percentage (%)" = PROP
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
                return(paste0("plot-amu_pharmacological-subgroup_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- atc3_usage_plot(usage_plot_data(), blankFN, input[["usage_plot-use_did"]], hasLegend = FALSE, isDownload = TRUE)

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                legendElements <- generateHorizontalLegends(legendCategory, "Pharmacological subgroups", legendWrap = TRUE)

                graph_height <- 30 * length(unique((usage_plot_data()$data)$CountryTerritoryArea)) + 160

                includes_uk <- "GBR" %in% usage_plot_data()$data$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by pharmacological subgroups (ATC3)",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )

        atc3ClassSelect <- selectInput(
            ns("ts_filter_select"),
            "ATC3 class",
            atc_codes,
            selected = "A07A"
        )
        output[["time_series-filters_bar"]] <- renderUI({
            generateTimeSeriesFilterBar(ns, atc3ClassSelect)
        })

        time_series_data <- reactive({
            req(!is.na(input$ts_filter_select))

            data_AMU %>%
                filter(am_groups %like% "Antibacterials") %>%
                mutate(ATC3 = substr(ATC5, 1, 4)) %>%
                group_by(COUNTRY, YEAR) %>%
                dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR, ATC3, TOTAL_DID) %>%
                dplyr::summarise(DID = sum(DID)) %>%
                ungroup() %>%
                mutate(PROP = (100 * DID) / TOTAL_DID) %>%
                left_join(atc_classification, by = c("ATC3" = "CODE")) %>%
                filter(ATC3 == input$ts_filter_select) %>%
                select(-c(NAME, LEVEL))
        })

        # Need to evaluate greedily to force the plot to re-render
        showDIDReactiveVal <- reactiveVal(FALSE)
        observeEvent(input$ts_display_switch, {
            showDIDReactiveVal(input$ts_display_switch)
        })

        bg_colors <- c(
            "A07A" = "#FDEAF6",
            "J01A" = "#F7EBF4",
            "J01B" = "#FFFBE5",
            "J01C" = "#F2F8F9",
            "J01D" = "#DBF7FF",
            "J01E" = "#F8FBF5",
            "J01F" = "#DDFFF9",
            "J01G" = "#FDFCF3",
            "J01M" = "#FDF2F2",
            "J01R" = "#FDF5E1",
            "J01X" = "#FAF7F3",
            "P01A" = "#FADCDC"
        )
        bg_color <- reactive({
            bg_colors[[input$ts_filter_select]]
        })

        ts_server <- AMU_time_series_plot_server("time_series", time_series_data, "ATC3", showDIDReactiveVal, bg_color = bg_color)

        output[["time_series-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_atc3-classification_time-series_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- ts_server$time_series_data() %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea, YEAR, Comparability,
                        "footnotes" = fn_l, ATC3, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY), !is.na(YEAR)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                selectedCTAs <- unique(dat$CountryTerritoryArea)
                selectedCTAs <- selectedCTAs[!is.na(selectedCTAs)]

                filters <- list(
                    "ATC3 class" = names(which(input$ts_filter_select == atc_codes)),
                    "CTAs" = selectedCTAs
                )

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, footnote_text = ts_server$fn_info()$footnote_text, filters_override = filters, isTimeSeries = TRUE)
            }
        )

        output[["time_series-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_atc3-classification_time-series_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- ts_server$fig()

                filters <- list(
                    "ATC3 Class" = names(which(input$ts_filter_select == atc_codes))
                )

                legendElements <- tagList(
                    generateHorizontalLegends(ts_server$legendCategories(), "Country, Territory, Area")
                )

                graph_height <- 350

                footnote <- ts_server$fn_info()$footnote_text %>%
                    handle_img_uk_footnote_adjust_ts(names(ts_server$legendCategories()))

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by ATC3 class",
                    filters = filters, width = 1200, height = graph_height, fn = footnote, isTimeSeries = TRUE, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )
    })
}
