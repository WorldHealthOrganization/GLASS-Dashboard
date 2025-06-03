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

aware_usage_plot_data <- function(filtered_data, sort = "Alphabetical", sortByDID = FALSE) {
    filtered_data <- filtered_data %>%
        append_hover_text_to_data("AWR_NAME")

    all_ctas <- filtered_data %>%
        select(CountryTerritoryArea) %>%
        distinct()
    frameToSort <- filtered_data %>%
        select(AWR, DID, PROP, CountryTerritoryArea) %>%
        {
            if (sort != "Alphabetical") filter(., AWR == sort) else .
        } %>%
        right_join(all_ctas) %>%
        mutate(cta_formatted = gsub("^o", "O", CountryTerritoryArea)) %>%
        replace_na(list(DID = 0, PROP = 0))

    sortColumn <- {
        if (sort == "Alphabetical") {
            "cta_formatted"
        } else if (sortByDID) {
            "DID"
        } else {
            "PROP"
        }
    }

    reverseOrder <- sort != "Alphabetical"

    # set order of Y axis country
    cta_order <-
        frameToSort$CountryTerritoryArea[order(frameToSort[[sortColumn]])] %>%
        unique() %>%
        {
            if (reverseOrder) rev(.) else .
        }

    filtered_data$CountryTerritoryArea <- factor(filtered_data$CountryTerritoryArea, levels = cta_order)
    filtered_data <- filtered_data %>% arrange(CountryTerritoryArea)

    return(filtered_data)
}

aware_usage_plot <- function(tmpDF, fn_info, fn, showDIDPlot = FALSE, hasLegend = FALSE, isDownload = FALSE, isPDF = FALSE) {
    tmpDF <- tmpDF %>%
        left_join(fn_info$footnote_titles, by = c("COUNTRY", "YEAR")) %>%
        mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))

    TICK_FONTSIZE <- case_when(
        isDownload ~ P_DL_TICK_FONTSIZE,
        isPDF ~ P_PDF_TICK_FONTSIZE,
        TRUE ~ P_TICK_FONTSIZE
    )
    AXES_TITLE_FONTSIZE <- case_when(
        isDownload ~ P_DL_AXES_TITLE_FONTSIZE,
        isPDF ~ P_PDF_AXES_TITLE_FONTSIZE,
        TRUE ~ P_AXES_TITLE_FONTSIZE
    )

    legendPadding <- ifelse(hasLegend, 120, 0)
    fn_loc <- -2.2 / length(unique(tmpDF$CountryTerritoryArea))

    graph_height <- 30 * (length(unique(tmpDF$CountryTerritoryArea)) + nrow(fn) + 2) + legendPadding

    if (isPDF | isDownload) {
        # Preserve CTA Ordering
        all_ctas <- tmpDF %>% arrange(CountryTerritoryAreaLabel)
        cta_order <- levels(all_ctas$CountryTerritoryAreaLabel)

        tmpDF <- mutate(tmpDF,
            CountryTerritoryAreaLabel = gsub("^United Kingdom of Great Britain and Northern Ireland", "The United Kingdom", CountryTerritoryAreaLabel)
        )
        cta_order <- gsub("^United Kingdom of Great Britain and Northern Ireland", "The United Kingdom", cta_order)

        tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = cta_order)

        if (isPDF) {
            graph_height <- graph_height * (4 / 7)
        }
    }

    if (showDIDPlot) {
        maxDID <- tmpDF %>%
            group_by(COUNTRY) %>%
            summarise(totalDID = sum(DID)) %>%
            ungroup() %>%
            select(totalDID) %>%
            max()

        upperBounds <- getUpperBounds(maxDID, 20) %>% max(60)
        x_axis_text <- "DDD/1000 inh./day"
        x_axis_tickvals <- seq(0, upperBounds, by = getGraphtick(upperBounds))
        x_axis_gridcolor <- ifelse(x_axis_tickvals %% 10 == 0 & x_axis_tickvals != 20, "grey", "transparent")
    } else {
        upperBounds <- 100
        x_axis_text <- "Percentage (%)"
        x_axis_tickvals <- seq(0, 100, by = 10)
        x_axis_gridcolor <- ifelse(x_axis_tickvals %% 20 == 0, "grey", "transparent")
    }

    # Reverse order, as bars are plotted bottom-up
    tmpDF <- tmpDF %>% arrange(desc(CountryTerritoryArea))

    fig <- plot_ly(tmpDF,
        x = if (showDIDPlot) ~DID else ~PROP,
        y = ~CountryTerritoryAreaLabel,
        color = ~AWR_NAME,
        colors = c("#53AF32", "#FFCC00", "#E30614", "#9A9A9A"),
        type = "bar",
        orientation = "h",
        height = graph_height,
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
        add_trace( # empty trace to force second xaxis to render
            xaxis = "x2"
        ) %>%
        layout(
            barmode = "stack",
            shapes = list(
                list(
                    type = rect,
                    yref = "paper",
                    x0 = 0,
                    x1 = upperBounds,
                    y0 = 0,
                    y1 = 1,
                    line = list(
                        color = "#313333",
                        width = 1
                    ),
                    layer = "below"
                ),
                if (!showDIDPlot) {
                    list(
                        type = "line",
                        y0 = 0,
                        y1 = 1,
                        yref = "paper",
                        x0 = 70,
                        x1 = 70,
                        line = list(
                            color = "black",
                            width = 2
                        ),
                        layer = "below"
                    )
                }
            ),
            yaxis = list(
                title = "",
                fixedrange = TRUE,
                categoryorder = "array",
                categoryarray = ~CountryTerritoryArea,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            ),
            xaxis = list(
                title = list(
                    text = x_axis_text,
                    font = list(
                        size = AXES_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    standoff = 15
                ),
                tickmode = "array",
                tickvals = x_axis_tickvals,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = TRUE,
                showgrid = FALSE
            ),
            # Seperate xaxis for gridlines to prevent 70% line from being obscured
            xaxis2 = list(
                overlaying = "x",
                zeroline = FALSE,
                showticklabels = FALSE,
                fixedrange = TRUE,
                tickvals = if (showDIDPlot) x_axis_tickvals else x_axis_tickvals[-8], # Remove 70% line
                tickmode = "array",
                showgrid = TRUE,
                gridcolor = x_axis_gridcolor,
                gridwidth = 1
            ),
            margin = list(
                pad = 10,
                t = legendPadding,
                b = nrow(fn) * 40
            ),
            showlegend = hasLegend,
            legend = list(
                orientation = "h",
                xanchor = "left",
                yanchor = "bottom",
                x = 0,
                y = 1.02,
                traceorder = "normal",
                title = list(
                    text = "    <b>AWaRe categories</b>",
                    font = list(
                        family = P_FONT_FAMILY
                    ),
                    side = "top"
                )
            ),
            annotations = list(
                text = getFootnoteAnnotations(fn),
                yref = "paper",
                x = 0,
                y = fn_loc,
                showarrow = FALSE,
                xanchor = "left",
                yanchor = "top",
                align = "left",
                font = list(
                    family = P_FONT_FAMILY,
                    size = TICK_FONTSIZE
                )
            ),
            bargap = 0.35
        ) %>%
        config(
            displayModeBar = FALSE
        )

    return(fig)
}
