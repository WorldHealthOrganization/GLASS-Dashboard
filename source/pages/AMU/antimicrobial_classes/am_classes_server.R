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
            if (input$region_select == "All") {
                return(NULL)
            }
            list(
                lower_quartile = round(quantile(base_data()$DID, 0.25), digits = 2),
                median         = round(quantile(base_data()$DID, 0.50), digits = 2),
                upper_quartile = round(quantile(base_data()$DID, 0.75), digits = 2)
            )
        })

        filtered_data <- reactive({
            data <- base_data() %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                select(COUNTRY, am_groups, YEAR, DID, CountryTerritoryArea, WHORegionName) %>%
                mutate(COLOR = case_when(
                    am_groups == "Antibacterials (ATC J01, A07AA, P01AB)" ~ "#4574C7",
                    am_groups == "Antimycotics and antifungals for systemic use (J02, D01B)" ~ "#EE7D31",
                    am_groups == "Antivirals for systemic use (ATC J05)" ~ "#00B050",
                    am_groups == "Drugs for the treatment of tuberculosis (ATC J04A)" ~ "#FF0000",
                    am_groups == "Antimalarials (ATC P01B)" ~ "#9467BD",
                    TRUE ~ "#FFFFFF"
                ))

            # add region as a row, so it shows on plotly
            tmpDF <- data[FALSE, ]
            regions <- unique(data$WHORegionName)
            for (RegionName in regions[!is.na(regions)]) {
                cRegionGroupDF <- data %>% filter(WHORegionName == RegionName)
                tmpDF <- rbind(tmpDF, cRegionGroupDF)
            }

            return(tmpDF)
        })

        plot_title_filter_info <- reactive({
            req(reactive_vals$inputsReady())
            get_filter_info_text(filtered_data(), input$year_select, input$income_select, input$region_select)
        })

        distribution_plot_data <- reactive({
            req(reactive_vals$inputsReady())
            dist_plot_data <- filtered_data()

            if (input$region_select == "All") {
                dist_plot_data$WHORegionName <- "Global"
            }

            return(dist_plot_data)
        })

        distribution_plot_server("distribution_plot", reactive_vals, distribution_plot_data, "WHORegionName", global_quartile_data = global_quartile_data)
        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())
            figure_title <- "Fig. 1. Distribution of antibiotic use antimicrobial class"

            tags$span(
                paste(figure_title, plot_title_filter_info())
            )
        })

        output[["distribution_plot-legend"]] <- renderUI({
            req(reactive_vals$inputsReady())

            if (input$region_select == "All") {
                return(tagList())
            }

            legendCategory <- c("#F5F5F5" = "Global IQR")

            global_use_legend <- tagList(
                div(
                    class = "d-flex justify-items-center",
                    div(class = "simple-legend-indicator", style = "border-bottom: 2px #9A9A9A solid; padding-right: 5px; height: 50%; width: 15px;"),
                    div(class = "simple-legend-text", "Global median use")
                )
            )
            generateHorizontalLegends(legendCategory, additionalTextStyle = "white-space: normal;", legendWrap = TRUE, additionalElements = global_use_legend)
        })


        # ----- Total antibiotic use ---------

        sort_options <- c("Alphabetical", "Total Use")
        output[["total_antibiotic_use-filters_bar"]] <- renderUI({
            generateFilterBar(ns, primary_filters = c(), has_switch = FALSE, sort_options = sort_options)
        })

        usage_plot_fn_text <- reactive({
            req(reactive_vals$inputsReady())

            fig2_fn_data <- footnote_data_for_plot(antimicrobial_class_data(), reactive_vals$country_filtered())
            if (nrow(fig2_fn_data) == 0) {
                fig2_fn_text <- blankFN
            } else {
                fig2_fn_text <- get_footnote_text(fig2_fn_data, onlyAntibiotic = FALSE, exclude_footnotes = c("fn_h"))
            }

            return(fig2_fn_text)
        })

        usage_plot_data <- reactive({
            req(reactive_vals$inputsReady())

            sort <- input[["usage_plot-sort_select"]]
            # Handle different footnote case
            fig2_fn_data <- footnote_data_for_plot(antimicrobial_class_data(), reactive_vals$country_filtered())
            if (nrow(fig2_fn_data) == 0) {
                usage_plot_fn_titles <- blankFNC
            } else {
                usage_plot_fn_titles <- get_footnote_titles(fig2_fn_data, usage_plot_fn_text())
            }

            am_classes_usage_plot_data(filtered_data, usage_plot_fn_titles, sort = sort)
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())
            figure_title <- "Fig. 2. Total use by antimicrobial class"

            tags$span(
                paste(figure_title, plot_title_filter_info())
            )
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
                fn_plot_html(usage_plot_fn_text())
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
                    con, dat, input, usage_plot_fn_text(),
                    filters_override = purrr::compact(list(
                        "Antimicrobial class" = input$antimicrobial_select,
                        "Year" = input$year_select,
                        "Region" = input$region_select,
                        "Income" = input$income_select,
                        "ATC4 Class" = input$atc4_select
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
                footnote <- usage_plot_fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use by antimicrobials classes",
                    filters = filters, width = 2500, height = graph_height, fn = footnote, legend = c(), isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )

        # ----- Time series --------

        time_series_data <- reactive({
            data_AMU %>%
                filter(am_groups == "Antibacterials (ATC J01, A07AA, P01AB)") %>%
                group_by(COUNTRY, am_groups, YEAR) %>%
                dplyr::summarize(DDD = sum(DDD), DID = sum(DID)) %>%
                ungroup()
        })

        ts_server <- AMU_time_series_plot_server("time_series", time_series_data, "am_groups",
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
