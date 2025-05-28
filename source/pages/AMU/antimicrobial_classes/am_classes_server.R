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

        sort_options <- c("Alphabetical", "Total Use")
        output$filters_bar <- renderUI({
            generateFilterBar(
              ns, 
              has_switch = FALSE, 
              sort_options = sort_options,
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

        medianLegend <- tagList(
            div(
                class = "d-flex justify-items-center",
                style = "flex: 1 0 100%;",
                div(class = "simple-legend-indicator", style = "border-bottom: 2px #313333 dashed; padding-right: 5px; height: 50%; width: 15px;"),
                div(class = "simple-legend-text", "Median use")
            )
        )

        output$amc_fig2 <- renderUI({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(!is.null(fig2_data()) && nrow(fig2_data()) > 0, "No data for selected filters"))

            tagList(
                div(
                    class = "mt-5", style = "padding-bottom: 20px;",
                    medianLegend
                ),
                amc_fig2_plot(fig2_data(), blankFN, windowWidth = screenDims$windowWidth),
                div(
                    class = "amc-plot-footer",
                    fn_plot_html(fn_text_fig2())
                )
            )
        })

        # Download data
        output$plot_amu_dl_data <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_antimicrobials-classes_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                # Get base data, list of country
                fig_dat <- fig2_data()
                base_dat <- fig_dat[[1]]

                dat <- base_dat %>%
                    select(COUNTRY, CountryTerritoryAreaLabel) %>%
                    filter(!is.na(COUNTRY))

                # Merge DID from each plot
                dat <- dat %>%
                    left_join(base_dat, by = "COUNTRY") %>%
                    mutate(
                        DID = ifelse(is.na(DID), "NR", DID),
                        fn_l = ifelse(is.na(fn_l), "", fn_l)
                    ) %>%
                    select(CountryTerritoryArea, COUNTRY, WHORegionName, "footnotes" = fn_l, "DID_antibiotics" = DID)

                dat_AAS <- fig_dat[[2]] %>%
                    mutate(DID = ifelse(is.na(DID), "NR", DID)) %>%
                    select(COUNTRY, "DID_antimycotic_antifungals" = DID)
                dat <- dat %>% left_join(dat_AAS, by = "COUNTRY")

                dat_AVS <- fig_dat[[3]] %>%
                    mutate(DID = ifelse(is.na(DID), "NR", DID)) %>%
                    select(COUNTRY, "DID_antivirals" = DID)
                dat <- dat %>% left_join(dat_AVS, by = "COUNTRY")

                dat_DTT <- fig_dat[[4]] %>%
                    mutate(DID = ifelse(is.na(DID), "NR", DID)) %>%
                    select(COUNTRY, "DID_treatment_tuberculosis" = DID)
                dat <- dat %>% left_join(dat_DTT, by = "COUNTRY")

                dat_AM <- fig_dat[[5]] %>%
                    mutate(DID = ifelse(is.na(DID), "NR", DID)) %>%
                    select(COUNTRY, "DID_antimalarials" = DID)
                dat <- dat %>% left_join(dat_AM, by = "COUNTRY")

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, input, fn_text_fig2(), extraFN = TRUE)
            }
        )

        # Download image
        output$plot_amu_dl_img <- downloadHandler(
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
                    filters = filters, width = 2500, height = graph_height, fn = footnote, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )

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
