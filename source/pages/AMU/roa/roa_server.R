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

amu_use_roa_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/roa/usage_plot.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        output$filters_bar <- renderUI({
            generateFilterBar(ns)
        })
        reactive_vals <- amu_filter_reactive_values(input)

        legendCategory <- c(
            "#89B9E1" = "Oral",
            "#869876" = "Parenteral",
            "#D37F58" = "Inhalation",
            "#DFDD79" = "Rectal"
        )

        base_data <- reactive({
            # Preparing the dataset for ggplot
            DATA_ROA <- reactive_vals$data_filtered() %>%
                # to filter the data for the report
                inner_join(reactive_vals$DS()) %>%
                # for the dashboard you will filter based on the selected year
                filter(am_groups %like% "Antibacterials") %>%
                group_by(COUNTRY, YEAR) %>%
                dplyr::mutate(TOTAL_DDD = sum(DDD)) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR, ROA, TOTAL_DDD) %>%
                dplyr::summarise(DDD = sum(DDD), DID = sum(DID)) %>%
                ungroup() %>%
                mutate(PROP = 100 * DDD / TOTAL_DDD) %>%
                select(COUNTRY, ROA, DDD, DID, PROP) %>%
                filter(ROA %in% c("O", "P", "I", "R")) %>%
                mutate(ROA_NAME = case_when(
                    ROA == "O" ~ "Oral",
                    ROA == "P" ~ "Parenteral",
                    ROA == "I" ~ "Inhalation",
                    ROA == "R" ~ "Rectal"
                )) %>%
                mutate(COLOR = case_when(
                    ROA_NAME == "Oral" ~ "#89B9E1",
                    ROA_NAME == "Parenteral" ~ "#869876",
                    ROA_NAME == "Inhalation" ~ "#D37F58",
                    ROA_NAME == "Rectal" ~ "#DFDD79"
                )) %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                select(COUNTRY, CountryTerritoryArea, ROA_NAME, COLOR, WHORegionName, PROP, DID) %>%
                left_join(reactive_vals$fn_titles(), by = c("COUNTRY")) %>%
                mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))

            DATA_ROA$ROA_NAME <- factor(DATA_ROA$ROA_NAME, levels = c("Oral", "Parenteral", "Inhalation", "Rectal"))

            return(DATA_ROA)
        })

        distribution_plot_server("distribution_plot", reactive_vals, base_data, "ROA_NAME")
        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 1. Distribution of antibiotic use by route of administration",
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
                return(paste0("plot-amu_route-of-administration-dist_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- base_data()
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ROA_NAME, DID, "Percentage (%)" = PROP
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
                return(paste0("plot-amu_route-of-administration-dist_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                value_col <- ifelse(input[["distribution_plot-use_did"]], "DID", "PROP")

                fig <- create_distribution_plot(
                    base_data(),
                    "ROA_NAME",
                    value_col = value_col
                )

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select,
                    "Income" = input$income_select
                )

                graph_height <- max(300, (100 * length(unique(base_data()$ROA_NAME))) + 100)

                includes_uk <- "GBR" %in% usage_plot_data()$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Distribution of use of antibiotics by route of administration",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = c(), isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )

        usage_plot_data <- reactive({
            roa_usage_plot_data(base_data)
        })

        output[["usage_plot-legend"]] <- renderUI({
            generateHorizontalLegends(legendCategory, "Routes of administration", additionalTextStyle = "white-space: normal;", extraClass = "legend-full-width")
        })

        output[["usage_plot-footnotes"]] <- renderUI({
            div(
                class = "amc-plot-footer",
                fn_plot_html(reactive_vals$fn_text())
            )
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 2. Antibiotic use by route of administration",
                input$year_select
            )

            tags$span(figure_title)
        })


        output[["usage_plot-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))

            showDIDPlot <- input[["usage_plot-use_did"]]
            roa_usage_plot(usage_plot_data(), blankFN, showDIDPlot)
        })

        # Download data
        output[["usage_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_route-of-administration_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- usage_plot_data()
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ROA_NAME, DID, "Percentage (%)" = PROP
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
                return(paste0("plot-amu_route-of-administration_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- roa_usage_plot(usage_plot_data(), blankFN, input[["usage_plot-use_did"]], hasLegend = FALSE, isDownload = TRUE)

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                legendCategory <- c(
                    "#89B9E1" = "Oral",
                    "#869876" = "Parenteral",
                    "#D37F58" = "Inhalation",
                    "#DFDD79" = "Rectal"
                )
                legendElements <- generateHorizontalLegends(legendCategory, "Routes of administration")

                graph_height <- 30 * length(unique(usage_plot_data()$CountryTerritoryArea)) + 160

                includes_uk <- "GBR" %in% usage_plot_data()$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by route of administration",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )
    })
}
