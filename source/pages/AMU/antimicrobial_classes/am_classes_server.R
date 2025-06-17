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

AMU_Antimicrobial_Classes_Server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/antimicrobial_classes/usage_plot.R")
    source("source/pages/AMU/AMU_figs/AMU_time_series_server.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        output$filters_bar <- renderUI({
            generateFilterBar(
                ns,
                has_switch = FALSE,
                additional_filter = selectInput(
                    ns("antimicrobial_select"),
                    "Antimicrobial class",
                    names(amGroupsAvailable)
                ),
                additional_filter_first = TRUE
            )
        })

        reactive_vals <- amu_filter_reactive_values(input, input$antimicrobial_select)

        antimicrobial_class_data <- reactive({
            reactive_vals$data_filtered() %>%
                filter(am_groups == amGroupsAvailable[input$antimicrobial_select])
        })

        base_data <- reactive({
            antimicrobial_class_data() %>%
                # to filter the data for the report
                inner_join(reactive_vals$DS()) %>%
                # for the dashboard you will filter based on the selected year
                arrange(desc(YEAR)) %>%
                group_by(COUNTRY, am_groups, YEAR) %>%
                dplyr::summarize(DDD = sum(DDD), DID = sum(DID)) %>%
                ungroup()
        })

        global_quartile_data <- reactive({
            if (input$region_select == "All" && input$income_select == "All") {
                return(NULL)
            }
            list(
                lower_quartile = round(quantile(base_data()$DID, 0.25), digits = 2),
                median         = round(quantile(base_data()$DID, 0.50), digits = 2),
                upper_quartile = round(quantile(base_data()$DID, 0.75), digits = 2)
            )
        })

        # Antimicrobial classes tab needs different footnote logic to other tabs
        footnote_text <- reactive({
            req(reactive_vals$inputsReady())

            footnote_data <- footnote_data_for_plot(base_data(), reactive_vals$country_filtered())
            if (nrow(footnote_data) == 0) {
                footnote_data <- blankFN
            } else {
                footnote_data <- get_footnote_text(footnote_data, onlyAntibiotic = FALSE, exclude_footnotes = c("fn_h"))
            }

            return(footnote_data)
        })

        footnote_titles <- reactive({
            sort <- input[["usage_plot-sort_select"]]
            # Handle different footnote case
            footnote_data <- footnote_data_for_plot(base_data(), reactive_vals$country_filtered())
            if (nrow(footnote_data) == 0) {
                footnote_data <- blankFNC
            } else {
                footnote_data <- get_footnote_titles(footnote_data, footnote_text())
            }

            return(footnote_data)

        })

        filtered_data <- reactive({
            req(reactive_vals$inputsReady())

            data <- base_data() %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                select(COUNTRY, am_groups, YEAR, DID, CountryTerritoryArea, WHORegionName) %>%
                left_join(footnote_titles(), by = c("COUNTRY")) %>%
                mutate(
                    CountryTerritoryAreaLabel =
                        sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, ""))
                ) %>%
                mutate(COLOR = case_when(
                    am_groups == "Antibacterials (ATC J01, A07AA, P01AB)" ~ "#4574C7",
                    am_groups == "Antimycotics and antifungals for systemic use (J02, D01B)" ~ "#EE7D31",
                    am_groups == "Antivirals for systemic use (ATC J05)" ~ "#00B050",
                    am_groups == "Drugs for the treatment of tuberculosis (ATC J04A)" ~ "#FF0000",
                    am_groups == "Antimalarials (ATC P01B)" ~ "#9467BD",
                    TRUE ~ "#FFFFFF"
                ))

            data$am_group_name <- input$antimicrobial_select

            return(data)
        })


        # ----- Distribution of use ---------

        distribution_plot_data <- reactive({
            req(reactive_vals$inputsReady())
            dist_plot_data <- filtered_data()

            if (input$region_select == "All") {
                dist_plot_data$WHORegionName <- "Global"
            }

            return(dist_plot_data)
        })

        distribution_plot_server(
            "distribution_plot",
            reactive_vals,
            distribution_plot_data,
            "WHORegionName",
            hover_text_col = "am_group_name",
            global_quartile_data = global_quartile_data
        )
        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            am_class <- input$antimicrobial_select %>%
                gsub("s$", "", .) %>% # Replace 's' at end of antimicrobial class
                tolower()
            plot_specific_title <- sprintf("Fig. 1. Distribution of total %s use expressed as DID", am_class)

            figure_title <- get_amu_plot_title(filtered_data(), plot_specific_title, input$year_select)

            tags$span(figure_title)
        })

        iqr_legend <- c("#F5F5F5" = "Global IQR")

        global_use_legend <- tagList(
            div(
                class = "d-flex justify-items-center",
                div(class = "simple-legend-indicator", style = "border-bottom: 2px #9A9A9A solid; padding-right: 5px; height: 50%; width: 15px;"),
                div(class = "simple-legend-text", "Global median use")
            )
        )

        distribution_plot_legend <- tagList(
            generateHorizontalLegends(iqr_legend, additionalTextStyle = "white-space: normal;", legendWrap = TRUE, additionalElements = global_use_legend)
        )

        output[["distribution_plot-legend"]] <- renderUI({
            req(reactive_vals$inputsReady())

            if (input$region_select == "All" && input$income_select == "All") {
                return(tagList())
            }


            tagList(
                hr(),
                distribution_plot_legend
            )
        })

        output[["distribution_plot-footnotes"]] <- renderUI({
            div(
                class = "amc-plot-footer",
                fn_plot_html(footnote_text(), display_mode = "OneLine")
            )
        })

        # Download data
        output[["distribution_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes-distribution_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                # Get base data, list of country
                fig_dat <- filtered_data()

                dat <- fig_dat %>%
                    select(CountryTerritoryArea, COUNTRY, WHORegionName, "footnotes" = fn_l, "DID_antibiotics" = DID)

                # Generate fn, filters and csv export
                amc_data_dl_helper(
                    con, dat, input, footnote_text(),
                    filters_override = purrr::compact(list(
                        "Antimicrobial class" = input$antimicrobial_select,
                        "Year" = input$year_select,
                        "Region" = input$region_select,
                        "Income" = input$income_select
                    ))
                )
            }
        )

        # Download image
        output[["distribution_plot-dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-class-d_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                global_iqr <- NULL
                if (!is.null(global_quartile_data)) {
                    global_iqr <- global_quartile_data()
                }

                fig <- create_distribution_plot(
                    distribution_plot_data(),
                    "WHORegionName",
                    value_col = "DID",
                    global_quartile_data = global_iqr
                )

                filters <- list(
                    "Antimicrobial class" = input$antimicrobial_select,
                    "Region" = input$region_select,
                    "Year" = input$year_select,
                    "Income" = input$income_select
                )

                num_categories <- length(unique(distribution_plot_data()$WHORegionName))
                graph_height <- max(160, (80 * num_categories)) + 30

                g_getImageDownloader(fig, con,
                    plotTitle = "Distribution of use by antimicrobials classes",
                    filters = filters, width = 1500, height = graph_height, fn = NULL, legend = distribution_plot_legend, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )


        # ----- Total antimicrobial use use ---------

        sort_options <- c("Alphabetical", "Total Use")
        output[["total_antibiotic_use-filters_bar"]] <- renderUI({
            generateFilterBar(ns, primary_filters = c(), has_switch = FALSE, sort_options = sort_options)
        })


        usage_plot_data <- reactive({
            req(reactive_vals$inputsReady())

            sort <- input[["usage_plot-sort_select"]]

            am_classes_usage_plot_data(filtered_data, sort = sort)
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            am_class <- input$antimicrobial_select %>%
                gsub("s$", "", .) %>% # Replace 's' at end of antimicrobial class
                tolower()

            plot_specific_title <- sprintf("Fig. 2. Total %s use expressed as DID in ", am_class)

            figure_title <- get_amu_plot_title(filtered_data(), plot_specific_title, input$year_select)

            tags$span(figure_title)
        })

        output[["usage_plot-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(!is.null(usage_plot_data()) && nrow(usage_plot_data()) > 0, "No data for selected filters"))

            am_classes_usage_plot(usage_plot_data(), blankFN, windowWidth = screenDims$windowWidth)
        })


        output[["usage_plot-footnotes"]] <- renderUI({
            req(reactive_vals$inputsReady())

            div(
                class = "amc-plot-footer",
                fn_plot_html(footnote_text(), display_mode = "OneLine")
            )
        })

        usage_median_legend <- tagList(
            div(
                class = "d-flex justify-items-center",
                div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 dashed; padding-right: 5px; height: 50%; width: 15px;"),
                div(class = "simple-legend-text", "Median use")
            )
        )

        usage_plot_legend <- tagList(
            generateHorizontalLegends(c(), additionalTextStyle = "white-space: normal;", legendWrap = TRUE, additionalElements = usage_median_legend)
        )

        output[["usage_plot-legend"]] <- renderUI({
            req(reactive_vals$inputsReady())

            medianLegend <- tagList(
                div(
                    class = "d-flex justify-items-center",
                    div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 dashed; padding-right: 5px; height: 50%; width: 15px;"),
                    div(class = "simple-legend-text", "Median use")
                )
            )

            tagList(
                hr(),
                usage_plot_legend
            )
        })


        # Download data
        output[["usage_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                # Get base data, list of country
                fig_dat <- usage_plot_data()

                dat <- fig_dat %>%
                    select(COUNTRY, CountryTerritoryAreaLabel) %>%
                    filter(!is.na(COUNTRY))

                # Merge DID from each plot
                dat <- dat %>%
                    left_join(fig_dat, by = "COUNTRY") %>%
                    mutate(
                        fn_l = ifelse(is.na(fn_l), "", fn_l)
                    ) %>%
                    select(CountryTerritoryArea, COUNTRY, WHORegionName, "footnotes" = fn_l, "DID_antibiotics" = DID)

                # Generate fn, filters and csv export
                amc_data_dl_helper(
                    con, dat, input, footnote_text(),
                    filters_override = purrr::compact(list(
                        "Antimicrobial class" = input$antimicrobial_select,
                        "Year" = input$year_select,
                        "Region" = input$region_select,
                        "Income" = input$income_select
                    ))
                )
            }
        )

        # Download image
        output[["usage_plot-dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- am_classes_usage_plot(usage_plot_data(), blankFN, hasLegend = FALSE, windowWidth = screenDims$windowWidth, isDownload = TRUE)

                filters <- list(
                    "Antimicrobial class" = input$antimicrobial_select,
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                graph_height <- 30 * length(unique(usage_plot_data()$CountryTerritoryArea)) + 180

                includes_uk <- "GBR" %in% usage_plot_data()$COUNTRY
                footnote <- footnote_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use by antimicrobials classes",
                    filters = filters, width = 2500, height = graph_height, fn = footnote, legend = usage_plot_legend, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )

        # ----- Time series --------

        amClassSelect <- selectInput(
            ns("ts_filter_select"),
            "Antimicrobial class",
            names(amGroupsAvailable)
        )

        output[["time_series-filters_bar"]] <- renderUI({
            generateTimeSeriesFilterBar(ns, amClassSelect, with_switch = FALSE)
        })

        time_series_data <- reactive({
            req(!is.na(input$ts_filter_select))

            data <- data_AMU %>%
                filter(am_groups == amGroupsAvailable[input$ts_filter_select]) %>%
                group_by(COUNTRY, am_groups, YEAR) %>%
                dplyr::summarize(DDD = sum(DDD), DID = sum(DID)) %>%
                ungroup()

            data$am_group_name <- input$ts_filter_select
            return(data)
        })

        bg_colors <- c(
            "Antibiotics" = "#ECF1F9",
            "Antifungals" = "#FEF2EA",
            "Antivirals" = "#E5F7ED",
            "Antituberculosis medicines" = "#FFE5E5",
            "Antimalarials" = "#F1FAFA"
        )
        bg_color <- reactive({
            bg_colors[[input$ts_filter_select]]
        })

        ts_server <- AMU_time_series_plot_server(
            "time_series",
            time_series_data,
            "am_group_name",
            bg_color = bg_color,
            footnote_options = list(onlyAntibiotic = FALSE, exclude_footnotes = c("fn_h", "fn_l"))
        )

        output[["time_series-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobial-classes_time-series_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- ts_server$time_series_data() %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea, YEAR, Comparability,
                        "footnotes" = fn_l, am_groups, DID
                    ) %>%
                    filter(!is.na(COUNTRY), !is.na(YEAR)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                selectedCTAs <- unique(dat$CountryTerritoryArea)
                selectedCTAs <- selectedCTAs[!is.na(selectedCTAs)]

                filters <- list(
                    "CTAs" = selectedCTAs
                )

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, footnote_text = ts_server$fn_info()$footnote_text, filters_override = filters, isTimeSeries = TRUE)
            }
        )

        output[["time_series-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobial-classes_time-series_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- ts_server$fig()

                filters <- list()

                legendElements <- tagList(
                    generateHorizontalLegends(ts_server$legendCategories(), "Country, Territory, Area")
                )

                graph_height <- 350

                footnote <- ts_server$fn_info()$footnote_text %>%
                    handle_img_uk_footnote_adjust_ts(names(ts_server$legendCategories()))

                g_getImageDownloader(fig, con,
                    plotTitle = "Antibiotic use",
                    filters = filters, width = 1200, height = graph_height, fn = footnote, isTimeSeries = TRUE, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )
    })
}
