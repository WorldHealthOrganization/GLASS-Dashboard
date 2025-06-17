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

amu_use_by_atc4_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/atc4/usage_plot.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        all_atc4 <- data_AMU %>%
            select(ATC5, am_groups) %>%
            mutate(ATC4 = substr(ATC5, 1, 5)) %>%
            left_join(atc_classification, by = c("ATC4" = "CODE")) %>%
            distinct(ATC4, ATC_NAME, am_groups) %>%
            arrange(ATC4)

        get_ATC4_codes_for_group <- function(am_group = "Antibiotics") {
            selected_group <- amGroupsAvailable[[am_group]]
            filtered <- all_atc4 %>% filter(am_groups == selected_group)

            atc_df <- filtered %>%
                select(ATC4, ATC_NAME) %>%
                distinct()
            atc_codes <- as.character(atc_df$ATC4)
            names(atc_codes) <- atc_df$ATC_NAME

            return(atc_codes)
        }

        output$filters_bar <- renderUI({
            tagList(
                generateFilterBar(
                    ns,
                    additional_filter = list(
                        selectInput(
                            ns("antimicrobial_select"),
                            "Antimicrobial class",
                            names(amGroupsAvailable)
                        ),
                        virtualSelectInput(
                            ns("atc4_select"), "ATC4 class (max 12)",
                            choices = get_ATC4_codes_for_group(),
                            multiple = TRUE,
                            search = TRUE,
                            disableSelectAll = TRUE
                        )
                    )
                ),
                uiOutput(ns("atc4_class_list"))
            )
        })


        filtered_atc4_codes <- reactive({
            group <- input$antimicrobial_select

            if (is.null(group)) {
                group <- "Antibiotics"
            }

            return(get_ATC4_codes_for_group(group))
        })

        observe({
            updateVirtualSelect(
                "atc4_select",
                choices = filtered_atc4_codes(),
                disable = FALSE
            )
        }) %>% bindEvent(input$antimicrobial_select)

        plotColors <- c("#009ADE", "#A00452", "#8EDCE6", "#5B2C86", "#7FAA22", "#EB49B9", "#008489", "#BABABA",
                        "#00205C", "#FF681E", "#A71D8E", "#DDEFF9")

        atc4Colors <- reactiveVal(data.frame(ATC4 = character(), COLOR = character()))

        observeEvent(input$atc4_select, {
            atc4ColorMap <- as.list(atc4Colors()$COLOR)
            names(atc4ColorMap) <- atc4Colors()$ATC4
            selectedItems <- as.list(isolate(input$atc4_select))
            deselectedItems <- setdiff(names(atc4ColorMap), selectedItems)

            for (item in deselectedItems) atc4ColorMap[[item]] <- NULL
            for (item in selectedItems) {
                if (is.null(atc4ColorMap[[item]])) {
                    newColor <- Find(function(color) !(color %in% atc4ColorMap), plotColors)
                    atc4ColorMap[[item]] <- newColor
                }
            }
            atc4ColorDF <- data.frame(ATC4 = names(atc4ColorMap), COLOR = unlist(atc4ColorMap))
            atc4Colors(atc4ColorDF)

            if (length(selectedItems) >= 12) {
                updateVirtualSelect(
                    "atc4_select",
                    open = FALSE,
                    disable = TRUE,
                )
            } else {
                updateVirtualSelect(
                    "atc4_select",
                    disable = FALSE,
                )
            }
        })

        generateListItem <- function(itemIndex) {
            atc_4 <- input$atc4_select[[itemIndex]]
            selected_group <- amGroupsAvailable[[input$antimicrobial_select]]
            am_group <- all_atc4 %>% filter(am_groups == selected_group)
            atcName <- am_group$ATC_NAME[match(atc_4, am_group$ATC4)]

            buttonId <- paste0("remove_atc4_", atc_4)
            divId <- paste0("atc4-list-item-", atc_4)

            observe({
                selected <- as.list(isolate(input$atc4_select))
                selected <- selected[selected != atc_4]

                updateVirtualSelect(
                    "atc4_select",
                    selected = selected,
                )
            }) %>%
                bindEvent(input[[buttonId]], once = TRUE, ignoreInit = TRUE, ignoreNULL = TRUE)

            tagList(
                div(
                    class = "selected-item", id = divId,
                    span(atcName),
                    actionButton(ns(buttonId), "",
                        `aria-label` = paste("Remove", atcName),
                        icon = icon("xmark")
                    )
                )
            )
        }

        output$atc4_class_list <- renderUI({
            atc4Items <- lapply(seq_along(input$atc4_select), generateListItem)

            tagList(
                div(
                    class = "selected-item-list selected-item-list--horizontal",
                    atc4Items
                )
            )
        })

        selected_atc4 <- reactive(input$atc4_select)
        data_filtered <- reactive({
            req(!is.na(input$year_select))
            selected_group <- amGroupsAvailable[[input$antimicrobial_select]]

            data_AMU %>%
                filter(YEAR == input$year_select) %>%
                mutate(ATC4 = substr(ATC5, 1, 5)) %>%
                filter(am_groups == selected_group) %>%
                group_by(COUNTRY, YEAR) %>%
                mutate(OVERALL_TOTAL_DID = sum(DID)) %>%
                ungroup() %>%
                filter(ATC4 %in% input$atc4_select) %>%
                filter(OVERALL_TOTAL_DID > 0)
        })

        reactive_vals <- amu_filter_reactive_values(input, input$atc4_select, data_filtered)

        base_data <- reactive({
            DATA_ATC4 <- data_filtered() %>%
                inner_join(reactive_vals$DS()) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR) %>%
                dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR, ATC4, TOTAL_DID, OVERALL_TOTAL_DID) %>%
                dplyr::summarise(DID = sum(DID)) %>%
                ungroup() %>%
                mutate(OVERALL_PROP = (100 * DID) / OVERALL_TOTAL_DID) %>%
                mutate(PROP = (100 * DID) / TOTAL_DID) %>%
                left_join(atc_classification, by = c("ATC4" = "CODE")) %>%
                select(-c(NAME, LEVEL)) %>%
                inner_join(reactive_vals$country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
                left_join(atc4Colors(), by = "ATC4") %>%
                select(COUNTRY, ATC4, DID, ATC_NAME, CountryTerritoryArea, WHORegionName, COLOR, PROP, OVERALL_PROP) %>%
                left_join(reactive_vals$fn_titles(), by = c("COUNTRY")) %>%
                mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))

            DATA_ATC4$am_group_name <- input$antimicrobial_select

            return(DATA_ATC4)
        })



        distribution_plot_server("distribution_plot", reactive_vals, base_data, "ATC_NAME", sort_col = "ATC4", prop_column_name = "OVERALL_PROP")
        output[["distribution_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 1. Distribution of antibiotic use by subgroup (ATC4)",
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
                return(paste0("plot-amu_atc4-subgroup_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- base_data()
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ATC4, ATC_NAME, DID, "Percentage (%)" = OVERALL_PROP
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
                return(paste0("plot-amu_atc4-distribution_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                value_col <- ifelse(input[["distribution_plot-use_did"]], "DID", "OVERALL_PROP")
                sort_col <- if (input[["distribution_plot-sort_select"]] == "Median") "Median" else "ATC4"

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

                graph_height <- max(160, (80 * length(unique(base_data()$ATC4)))) + 30

                g_getImageDownloader(fig, con,
                    plotTitle = "Distribution of use of antibiotics by pharmacological subgroups (ATC4)",
                    filters = filters, width = 1500, height = graph_height, fn = NULL, legend = c(), isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 30
                )
            }
        )


        usage_plot_data <- reactive({
            atc4_usage_plot_data(base_data, sort = input[["usage_plot-sort_select"]], did = input[["usage_plot-use_did"]])
        })

        output[["usage_plot-title"]] <- renderUI({
            req(reactive_vals$inputsReady())

            figure_title <- get_amu_plot_title(
                base_data(),
                "Fig. 2. Antibiotic use by subgroup (ATC4)",
                input$year_select
            )

            tags$span(figure_title)
        })

        output[["usage_plot-plot"]] <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(reactive_vals$isData(), "No data for selected filters"))

            showDIDPlot <- input[["usage_plot-use_did"]]

            atc4_usage_plot(usage_plot_data(), blankFN, showDIDPlot)
        })

        output[["usage_plot-legend"]] <- renderUI({
            legendDF <- usage_plot_data()$data %>% distinct(ATC_NAME, COLOR)
            legendCategory <- legendDF$ATC_NAME
            names(legendCategory) <- legendDF$COLOR

            tagList(
                hr(),
                generateHorizontalLegends(legendCategory, "Pharmacological subgroups", additionalTextStyle = "white-space: normal;", extraClass = "legend-full-width")
            )
        })

        output[["usage_plot-footnotes"]] <- renderUI({
            div(
                class = "amc-plot-footer",
                fn_plot_html(reactive_vals$fn_text(), display_mode = "OneLine")
            )
        })

        # Download data
        output[["usage_plot-dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_atc4-subgroup_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                fig_dat <- usage_plot_data()$data
                dat <- fig_dat %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea,
                        "footnotes" = fn_l, ATC4, ATC_NAME, DID, "Percentage (%)" = OVERALL_PROP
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
                return(paste0("plot-amu_atc4-subgroup_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- atc4_usage_plot(usage_plot_data(), blankFN, input[["usage_plot-use_did"]], hasLegend = FALSE, isDownload = TRUE)

                filters <- list(
                    "Region" = input$region_select,
                    "Year" = input$year_select
                )

                legendDF <- usage_plot_data()$data %>% distinct(ATC_NAME, COLOR)
                legendCategory <- legendDF$ATC_NAME
                names(legendCategory) <- legendDF$COLOR

                legendElements <- generateHorizontalLegends(legendCategory, "Pharmacological subgroups", legendWrap = TRUE)

                graph_height <- 30 * length(unique((usage_plot_data()$data)$CountryTerritoryArea)) + 160

                includes_uk <- "GBR" %in% usage_plot_data()$data$COUNTRY
                footnote <- reactive_vals$fn_text() %>%
                    handle_img_uk_footnote_adjust(includes_uk)

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by pharmacological subgroups (ATC4)",
                    filters = filters, width = 1500, height = graph_height, fn = footnote, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 50
                )
            }
        )


        amGroupSelect <- selectInput(
            ns("ts_antimicrobial_select"),
            "Antimicrobial class",
            names(amGroupsAvailable)
        )

        ts_filtered_atc4_codes <- reactive({
            group <- input$ts_antimicrobial_select

            if (is.null(group)) {
                group <- "Antibiotics"
            }

            return(get_ATC4_codes_for_group(group))
        })

        atc4ClassSelect <- selectInput(
            ns("ts_filter_select"),
            "ATC4 class",
            ts_filtered_atc4_codes()
        )

        observe({
            updateSelectInput(session, "ts_filter_select", choices = ts_filtered_atc4_codes())
        }) %>% bindEvent(input$ts_antimicrobial_select)


        output[["time_series-filters_bar"]] <- renderUI({
            generateTimeSeriesFilterBar(
                ns,
                tagList(
                    amGroupSelect,
                    atc4ClassSelect
                )
            )
        })

        time_series_data <- reactive({
            req(!is.na(input$ts_antimicrobial_select))
            req(!is.na(input$ts_filter_select))

            group <- input$ts_antimicrobial_select
            selected_group <- amGroupsAvailable[[group]]

            dat <- data_AMU %>%
                filter(am_groups == selected_group) %>%
                mutate(ATC4 = substr(ATC5, 1, 5)) %>%
                group_by(COUNTRY, YEAR) %>%
                dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                ungroup() %>%
                group_by(COUNTRY, YEAR, ATC4, TOTAL_DID) %>%
                dplyr::summarise(DID = sum(DID)) %>%
                ungroup() %>%
                mutate(PROP = (100 * DID) / TOTAL_DID) %>%
                left_join(atc_classification, by = c("ATC4" = "CODE")) %>%
                filter(ATC4 == input$ts_filter_select) %>%
                select(-c(NAME, LEVEL))
        })

        # Need to evaluate greedily to force the plot to re-render
        showDIDReactiveVal <- reactiveVal(FALSE)
        observeEvent(input$ts_display_switch, {
            showDIDReactiveVal(input$ts_display_switch)
        })

        ts_server <- AMU_time_series_plot_server("time_series", time_series_data, "ATC4", showDIDReactiveVal)

        output[["time_series-plot_amu_dl_data"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_atc4-classification_time-series_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- ts_server$time_series_data() %>%
                    select(
                        WHORegionName, COUNTRY, CountryTerritoryArea, YEAR, Comparability,
                        "footnotes" = fn_l, ATC4, DID, "Percentage (%)" = PROP
                    ) %>%
                    filter(!is.na(COUNTRY), !is.na(YEAR)) %>%
                    mutate(footnotes = ifelse(is.na(footnotes), "", footnotes))


                selectedCTAs <- unique(dat$CountryTerritoryArea)
                selectedCTAs <- selectedCTAs[!is.na(selectedCTAs)]

                filters <- list(
                    "ATC4 class" = names(which(input$ts_filter_select == ts_filtered_atc4_codes())),
                    "CTAs" = selectedCTAs
                )

                # Generate fn, filters and csv export
                amc_data_dl_helper(con, dat, footnote_text = ts_server$fn_info()$footnote_text, filters_override = filters, isTimeSeries = TRUE)
            }
        )

        output[["time_series-plot_amu_dl_img"]] <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_atc4-classification_time-series_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- ts_server$fig()

                filters <- list(
                    "ATC4 Class" = names(which(input$ts_filter_select == ts_filtered_atc4_codes()))
                )

                legendElements <- tagList(
                    generateHorizontalLegends(ts_server$legendCategories(), "Country, Territory, Area")
                )

                graph_height <- 350

                footnote <- ts_server$fn_info()$footnote_text %>%
                    handle_img_uk_footnote_adjust_ts(names(ts_server$legendCategories()))

                g_getImageDownloader(fig, con,
                    plotTitle = "Use of antibiotics by ATC4 Class",
                    filters = filters, width = 1200, height = graph_height, fn = footnote, isTimeSeries = TRUE, legend = legendElements, isBiggerText = TRUE, AmcFooter = TRUE, widthPadding = 90
                )
            }
        )
    })
}
