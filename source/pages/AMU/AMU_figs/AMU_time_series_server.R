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


#'# AMU_time_series_plot_server
#'
#' Module to create a time series plot for AMU data.
#'
#' @param id The module ID.
#' @param filtered_data A reactive value containing data filtered for the plot.
#' @param name_column The column in `filtered_data` which is used as the descriptor/identifier for data points. Used in hover text.
#' @param showDIDReactiveVal A reactive value indicating whether to show DID data. If false, the plot will show PROP data instead.
#' @param bg_color A reactive value for the background color of the plot.
#' @param footnote_options A list of options for footnotes, including:
#'  `onlyAntibiotic` (logical, whether to include only antibiotic footnotes) and
#'  `exclude_footnotes` (a character vector of footnotes to exclude).
#'
AMU_time_series_plot_server <- function(
    id,
    filtered_data,
    name_column,
    showDIDReactiveVal = NULL,
    bg_color = NULL,
    footnote_options = list(
        onlyAntibiotic = TRUE,
        exclude_footnotes = c("fn_l")
    )
) {
    source("source/util/amu_utils.R")
    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        TICK_FONTSIZE <- P_TICK_FONTSIZE
        AXES_TITLE_FONTSIZE <- P_AXES_TITLE_FONTSIZE

        lineColors <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd")

        # ---- CTA select and display ----
        countries <- data_AMU %>%
            select(COUNTRY) %>%
            distinct() %>%
            left_join(EI_Countrydta, join_by(COUNTRY == Iso3)) %>%
            mutate(cta_sort_format = gsub("^o", "O", CountryTerritoryArea)) %>% # Handle 'occupied Palestinian territory...'
            arrange(cta_sort_format)

        countryVals <- countries$COUNTRY
        names(countryVals) <- countries$CountryTerritoryArea

        updateVirtualSelect(
            "cta_select",
            choices = countryVals,
        )

        observeEvent(input$cta_select, {
            selectedItems <- as.list(isolate(input$cta_select))
            if (length(selectedItems) >= 5) {
                updateVirtualSelect(
                    "cta_select",
                    open = FALSE,
                    disable = TRUE,
                )
            } else {
                updateVirtualSelect(
                    "cta_select",
                    disable = FALSE,
                )
            }
        })

        generateCtaItem <- Vectorize(function(ctaCode, ctaLabel, ctaColor) {
            buttonId <- paste0("remove_cta_", ctaCode)
            divId <- paste0("cta-list-item-", ctaCode)

            observe({
                selected <- as.list(isolate(input$cta_select))
                selected <- selected[selected != ctaCode]

                updateVirtualSelect(
                    "cta_select",
                    selected = selected,
                )
            }) %>%
                bindEvent(input[[buttonId]], once = TRUE, ignoreInit = TRUE, ignoreNULL = TRUE)

            tagList(
                div(
                    class = "selected-item", id = divId,
                    div(class = "cta-list-item_color-legend", style = sprintf("background: %s;", ctaColor)),
                    span(HTML(ctaLabel)),
                    actionButton(ns(buttonId), "",
                        `aria-label` = paste("Remove", ctaLabel),
                        icon = icon("xmark")
                    )
                )
            )
        })

        output$cta_list <- renderUI({
            tagList(
                div(
                    class = "selected-item-list",
                    ctaItems()
                )
            )
        })

        # ------------ Figure ------------

        generateFootnoteItem <- function(year, footnote_titles) {
            relevant_fn <- footnote_titles %>% filter(YEAR == year)
            tagList(
                div(
                    class = "footnotes-by-year",
                    HTML(sprintf("<strong>%s</strong><br>", year)),
                    HTML(paste(relevant_fn$fnText, collapse = "<br>"))
                )
            )
        }

        output$footnote_section <- renderUI({
            tagList(
                if (!is.null(fn_info()) && nrow(fn_info()$footnote_text) > 0) {
                    hr()
                },
                div(
                    class = "time-series-footnote-section",
                    footnoteItems()
                )
            )
        })

        fn_info <- reactiveVal()
        time_series_data <- reactiveVal()
        ctaItems <- reactiveVal()
        footnoteItems <- reactiveVal()
        colorway <- reactiveVal(c())
        legendCategories <- reactiveVal(c())

        observe({
            tmpDF <- filtered_data() %>%
                filter(COUNTRY %in% input$cta_select) %>%
                left_join(EI_Countrydta, by = c("COUNTRY" = "Iso3")) %>%
                left_join(select(amu_summary, COUNTRY, YEAR, Comparability), by = join_by(COUNTRY, YEAR)) %>%
                append_hover_text_to_data(name_column, without_PROP = is.null(showDIDReactiveVal))

            # Insert near-empty row to force gap between non-comparible years
            nonCompIndeces <- sort(which(tmpDF$Comparability == "N"), decreasing = TRUE)
            for (ind in nonCompIndeces) {
                tmpDF <- add_row(
                    tmpDF,
                    COUNTRY = tmpDF$COUNTRY[[ind]],
                    CountryTerritoryArea = tmpDF$CountryTerritoryArea[[ind]],
                    .before = ind
                )
            }
            tmpDF$YEAR <- as.numeric(tmpDF$YEAR)

            fn_info(get_footnote_info(tmpDF, group_years = TRUE, onlyAntibiotic = footnote_options$onlyAntibiotic, exclude_footnotes = footnote_options$exclude_footnotes))
            time_series_data(
                tmpDF %>% left_join(fn_info()$footnote_titles, by = c("COUNTRY", "YEAR"))
            )

            footnoteItems(
                lapply(
                    sort(unique(fn_info()$footnote_text$YEAR), decreasing = TRUE),
                    generateFootnoteItem,
                    fn_info()$footnote_text
                )
            )

            # ------ CTA Legend labels and colors ------
            appendFnSupToCTA <- Vectorize(function(ctaCode, ctaName) {
                if (is.na(ctaCode) || is.na(ctaName)) {
                    return(ctaName)
                }
                footnotesForCTA <- fn_info()$footnote_titles %>% filter(COUNTRY == ctaCode)
                footnoteSup <- paste(unique(footnotesForCTA$fn_l), collapse = ",")
                sprintf("%s<sup>%s</sup>", ctaName, footnoteSup)
            })
            selected_cta_data <- countries %>%
                filter(COUNTRY %in% input$cta_select) %>%
                arrange(COUNTRY, levels = input$cta_select)

            selected_ctas <- selected_cta_data$COUNTRY
            names(selected_ctas) <- selected_cta_data$CountryTerritoryArea

            ctaDF <- data.frame(COUNTRY = selected_ctas, CountryTerritoryArea = names(selected_ctas)) %>%
                mutate(CountryTerritoryAreaLabel = appendFnSupToCTA(COUNTRY, CountryTerritoryArea))
            ctaDF$color <- lineColors[seq_len(nrow(ctaDF))]
            ctaItems(generateCtaItem(ctaDF$COUNTRY, ctaDF$CountryTerritoryAreaLabel, ctaDF$color))

            # get the corresponding line colors in order of selection
            legend_ctas <- ctaDF$CountryTerritoryAreaLabel
            names(legend_ctas) <- ctaDF$color
            legendCategories(legend_ctas)

            # filter out colors belonging to countries with no data for selected filter
            usedColors <- names(legendCategories()[which(ctaDF$COUNTRY %in% time_series_data()$COUNTRY)])
            colorway(usedColors)
        }) %>% bindEvent(input$cta_select, filtered_data(), ignoreInit = TRUE, ignoreNULL = TRUE)

        hasData <- reactive({
            !is.null(input$cta_select) && nrow(time_series_data()) != 0
        })

        showDIDPlot <- reactive({
            is.null(showDIDReactiveVal) || showDIDReactiveVal()
        })

        plotly_fig <- reactive({
            time_series_data() %>%
                plot_ly(
                    x = ~YEAR,
                    y = if (showDIDPlot()) ~DID else ~PROP,
                    type = "scatter",
                    mode = "lines+markers",
                    name = ~COUNTRY,
                    connectgaps = FALSE,
                    showlegend = FALSE, # legend generated dynamically
                    autosize = TRUE,
                    height = 350,
                    hoverinfo = ~hovertext,
                    hovertemplate = ~hovertext,
                    hoverlabel = list(
                        bgcolor = "white",
                        color = "black",
                        font = list(
                            family = P_FONT_FAMILY,
                            size = TICK_FONTSIZE - 2
                        )
                    )
                ) %>%
                layout(
                    yaxis = list(
                        title = if (showDIDPlot()) "DDD/1000 inh./day" else "Percentage (%)",
                        fixedrange = TRUE,
                        rangemode = "tozero",
                        mirror = TRUE,
                        ticks = "outside",
                        showline = TRUE,
                        ticklen = 0,
                        tickfont = list(
                            size = TICK_FONTSIZE,
                            family = P_FONT_FAMILY
                        )
                    ),
                    xaxis = list(
                        title = list(
                            text = "Year",
                            font = list(
                                size = AXES_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            ),
                            standoff = 15
                        ),
                        tickmode = "array",
                        fixedrange = TRUE,
                        autorange = FALSE,
                        range = range(2015.75, 2023.25), # TODO get this from data
                        tick0 = 2016,
                        dtick = 1,
                        mirror = TRUE,
                        ticks = "outside",
                        showline = TRUE,
                        ticklen = 0,
                        tickfont = list(
                            size = TICK_FONTSIZE,
                            family = P_FONT_FAMILY
                        )
                    ),
                    annotations = list(
                        text = getFootnoteAnnotations(blankFN),
                        yref = "paper",
                        x = 0,
                        y = 400,
                        showarrow = FALSE,
                        xanchor = "left",
                        yanchor = "top",
                        align = "left",
                        font = list(
                            family = P_FONT_FAMILY,
                            size = TICK_FONTSIZE
                        )
                    ),
                    colorway = colorway(),
                    plot_bgcolor = if (is.null(bg_color)) "#FFFFFF" else bg_color()
                ) %>%
                config(displayModeBar = FALSE)
        })

        output$plot <- renderPlotly({
            validate(errorClass = "no-data-plot", need(hasData(), "No data for selected filters"))
            fig <- plotly_fig()
        })

        return(
            list(
                time_series_data = time_series_data,
                fn_info = fn_info,
                fig = plotly_fig,
                legendCategories = legendCategories
            )
        )
    })
}
