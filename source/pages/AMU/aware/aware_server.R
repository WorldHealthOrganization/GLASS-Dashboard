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

amu_use_by_aware_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/AMU_figs/AMU_fig5.R")
    source("source/pages/AMU/AMU_figs/AMU_aware_proportion.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        base_data <- get_base_data()
        
        reactive_vals <- amu_filter_reactive_values(input, c(input$display_switch, input$sort_select))
        filtered_data <- reactive({
          base_data %>%
            filter(YEAR == input$year_select) %>%
            inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3"))
        })
        
        output$filters_bar <- renderUI({
          generateFilterBar(ns, has_switch = FALSE)
        })

        # ------------ Proportion of volume ------------
        
        aware_proportion_data <- reactive({
          amu_aware_proportion_data(filtered_data())
        })
        
        output$amu_aware_proportion_title <- renderUI({
          req(reactive_vals$inputsReady())
          
          sprintf(
            "Fig. 1. Proportion of the volume of antibiotics reported in %s by %s CTAs in %s",
            input$year_select, 
            input$region_select, 
            ifelse(input$income_select == "All", "All income", input$income_select)
          )
        })
        
        output$amu_aware_proportion <- renderUI({
          req(reactive_vals$inputsReady())
          validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))
          
          amu_aware_proportion_plot(aware_proportion_data())
          
        })
        
        # Download data
        output[["proportion_volume-plot_amu_dl_data"]] <- downloadHandler(
          filename = function() {
            return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".csv"))
          },
          content = function(con) {
            # Generate fn, filters and csv export
            amc_data_dl_helper(con, aware_proportion_data(), input)
          }
        )

        # Download image
        output[["proportion_volume-plot_amu_dl_img"]] <- downloadHandler(
          filename = function() {
            return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".png"))
          },
          content = function(con) {
            fig <- amc_fig6_plot(aware_proportion_data(), isDownload = TRUE)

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
        
        
        # ------------ AWaRe classification ------------
        
        awareClasses <- c("Access" = "A", "Watch" = "W", "Reserve" = "R", "Not classified/Not recommended" = "N")
        sort_options <- c("Alphabetical", awareClasses)
        output[["antibiotic_useably-filters_bar"]] <- renderUI({
            generateFilterBar(ns, primary_filters = c(), sort_options = sort_options)
        })

        fig5_data <- reactive({
            amc_fig5_data(filtered_data(), sort = input$sort_select, sortByDID = input$display_switch)
        })

        fn_info <- reactive({
            get_footnote_info(fig5_data())
        })
        
        output$amc_fig5_title <- renderUI({
          req(reactive_vals$inputsReady())
          
          sprintf(
            "Antibiotic useably AWAREe classification in %s by %s CTAs in %s",
            input$year_select, 
            input$region_select, 
            ifelse(input$income_select == "All", "All income", input$income_select)
          )
        })
        
        output$amc_fig5_legend <- renderUI({
          req(reactive_vals$inputsReady())
          
          legendCategory <- c("#53AF32" = "Access", "#FFCC00" = "Watch", "#E30614" = "Reserve", "#9A9A9A" = "Not classified/Not recommended")
          showDIDPlot <- input$display_switch
          
          line_60_legend <- NULL
          if (!showDIDPlot) {
            line_60_legend <- tagList(
              div(
                class = "d-flex justify-items-center",
                div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 solid; padding-right: 5px; height: 50%; width: 15px;"),
                div(class = "simple-legend-text", "60% Access (GPW13 Target4b)")
              )
            )
          }
          
          generateHorizontalLegends(legendCategory, "AWaRe categories", additionalTextStyle = "white-space: normal;", legendWrap = TRUE, additionalElements = line_60_legend)
        })
        
        output$amc_fig5_footnotes <- renderUI({
          req(reactive_vals$inputsReady())
          
          div(
            class = "amc-plot-footer",
            fn_plot_html(fn_info()$footnote_text)
          )
        })

        output$amc_fig5 <- renderUI({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))

            showDIDPlot <- input$display_switch
            
            div(
              class = "pt-4",
              amc_fig5_plot(fig5_data(), fn_info(), blankFN, showDIDPlot = showDIDPlot)
            )
        })

        # Download data 
        output[["antibiotic_useably-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- fig5_data()
                dat <- fig_dat %>%
                    left_join(fn_info()$footnote_titles, by = c("COUNTRY", "YEAR")) %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, AWR_NAME, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, input, fn_info()$footnote_text)
            }
        )

        # Download image
        output[["antibiotic_useably-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_AWaRe-classification_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- amc_fig5_plot(fig5_data(), fn_info(), blankFN, input$display_switch, hasLegend = FALSE, isDownload = TRUE)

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
                line_60_legend <- NULL
                if (!input$display_switch) {
                    line_60_legend <- tagList(
                        div(
                            class = "d-flex justify-items-center",
                            div(class = "simple-legend-indicator", style = "border-bottom: 2px #818383 solid; padding-right: 5px; height: 50%; width: 15px;"),
                            div(class = "simple-legend-text", "60% Access (GPW13 Target4b)")
                        )
                    )
                }

                legendElements <- tagList(
                    generateHorizontalLegends(legendCategory, "AWaRe categories", additionalElements = line_60_legend)
                )

                graph_height <- 30 * length(unique(fig5_data()$CountryTerritoryArea)) + 160

                includes_uk <- "GBR" %in% fig5_data()$COUNTRY
                footnote <- fn_info()$footnote_text %>%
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
                amc_data_dl_helper(con, dat, footnote_text = ts_server$fn_info()$footnote_text, filters_override = filters, isTimeSeries = TRUE)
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

                footnote <- ts_server$fn_info()$footnote_text %>%
                    handle_img_uk_footnote_adjust_ts(names(ts_server$legendCategories()))

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by AWaRe classification",
                    filters = filters, width = 1200, height = graph_height, fn = footnote, isTimeSeries = TRUE, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )
    })
}
