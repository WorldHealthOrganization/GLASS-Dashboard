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
    source("source/pages/AMU/AMU_figs/AMU_fig2.R")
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
        
        reactive_vals <- amu_filter_reactive_values(input, c(input$sort_select, input$antimicrobial_select))
        
        antimicrobial_class_data <- reactive({
            reactive_vals$data_filtered() %>%
                filter(am_groups == amGroupsAvailable[input$antimicrobial_select])
        })
        
        # ----- Total antibiotic use ---------
        
        sort_options <- c("Alphabetical", "Total Use")
        output[["total_antibiotic_use-filters_bar"]] <- renderUI({
            generateFilterBar(ns, primary_filters = c(), has_switch = FALSE, sort_options = sort_options)
        })

        fn_text_fig2 <- reactive({
            fig2_fn_data <- footnote_data_for_plot(antimicrobial_class_data(), reactive_vals$country_filtered())
            if (nrow(fig2_fn_data) == 0) {
                fig2_fn_text <- blankFN
            } else {
                fig2_fn_text <- get_footnote_text(fig2_fn_data, onlyAntibiotic = FALSE, exclude_footnotes = c("fn_h"))
            }

            return(fig2_fn_text)
        })

        fig2_data <- reactive({
            req(length(input$year_select) != 0)

            # Handle different footnote case
            fig2_fn_data <- footnote_data_for_plot(antimicrobial_class_data(), reactive_vals$country_filtered())
            if (nrow(fig2_fn_data) == 0) {
                fig2_fn_titles <- blankFNC
            } else {
                fig2_fn_titles <- get_footnote_titles(fig2_fn_data, fn_text_fig2())
            }

            amc_fig2_data(reactive_vals$country_filtered(), antimicrobial_class_data(), fig2_fn_titles, reactive_vals$DS(), sort = input$sort_select)
        })
        
        output$amc_fig2_title <- renderUI({
          req(reactive_vals$inputsReady())
          
          sprintf(
              "Fig. 2. Total antibiotic use expressed as DDD in %s, %s CTA",
              input$year_select, 
              input$region_select
          )
        })

        output$amc_fig2_legend <- renderUI({
            req(reactive_vals$inputsReady())
          
            div(
                class = "d-flex justify-items-center",
                style = "flex: 1 0 100%;",
                div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 dashed; padding-right: 5px; height: 50%; width: 15px;"),
                div(class = "simple-legend-text", "Median use")
            )
        })
        
        output$amc_fig2_footnotes <- renderUI({
          req(reactive_vals$inputsReady())
          
          div(
              class = "amc-plot-footer",
              fn_plot_html(fn_text_fig2())
          )
        })

        output$amc_fig2 <- renderUI({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(!is.null(fig2_data()) && nrow(fig2_data()) > 0, "No data for selected filters"))

            div(
                class = "pt-4 pr-4",
                amc_fig2_plot(fig2_data(), blankFN, windowWidth = screenDims$windowWidth)
            )
        })

        # Download data
        output[["total_antibiotic_use-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                # Get base data, list of country
                fig_dat <- fig2_data()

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
                  con, dat, input, fn_text_fig2(), 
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
        output[["total_antibiotic_use-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- amc_fig2_plot(fig2_data(), blankFN, hasLegend = FALSE, windowWidth = screenDims$windowWidth, isDownload = TRUE)

                filters <- list(
                    "Antimicrobial class" = input$antimicrobial_select,
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                graph_height <- 30 * length(unique(fig2_data()$CountryTerritoryArea)) + 180

                includes_uk <- "GBR" %in% fig2_data()$COUNTRY
                footnote <- fn_text_fig2() %>%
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
