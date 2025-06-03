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

roa_usage_plot_data <- function(Countrydta, dat, fn_c, DS) {
    # Preparing the dataset for ggplot
    DATA_ROA <- dat %>%
        # to filter the data for the report
        inner_join(DS) %>%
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
        mutate(ROA_NAME = case_when(
            ROA == "O" ~ "Oral",
            ROA == "P" ~ "Parenteral",
            ROA == "I" ~ "Inhalation",
            ROA == "R" ~ "Rectal"
        )) %>%
        left_join(Countrydta, by = c("COUNTRY" = "Iso3")) %>%
        select(COUNTRY, CountryTerritoryArea, ROA_NAME, WHORegionName, PROP, DID)

    # create row for Region to be included on plotly
    tmpDF <- DATA_ROA[FALSE, ]
    regions <- unique(DATA_ROA$WHORegionName)
    for (RegionName in regions[!is.na(regions)]) {
        cRegionGroupDF <- DATA_ROA %>% filter(WHORegionName == RegionName)
        tmpDF <- rbind(tmpDF, cRegionGroupDF)
    }

    # adding horizontal space inbetween legend, by adding spaces to data directly
    tmpDF <- tmpDF %>% mutate(ROA_NAME = ifelse(ROA_NAME == "Rectal", ROA_NAME, addHorizontalSpacing(ROA_NAME)))
    # set order of stacked bar chart
    tmpDF$ROA_NAME <- factor(tmpDF$ROA_NAME, levels = c(addHorizontalSpacing(c("Oral", "Parenteral", "Inhalation")), "Rectal"))

    # attach footnote letter to the country
    tmpDF <- tmpDF %>%
        left_join(fn_c, by = c("COUNTRY")) %>%
        mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))

    # set order of Y axis country
    cta_order <- unique(tmpDF$CountryTerritoryAreaLabel)
    names(cta_order) <- gsub("^o", "O", cta_order) # Handle 'occupied Palestinian territory...' case
    cta_order <- cta_order[sort(names(cta_order), decreasing = TRUE)]

    tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = cta_order)

    tmpDF <- tmpDF %>%
        mutate(hovertext = getHoverTemplate(
            CountryTerritoryArea,
            paste0(
                trimws(ROA_NAME), ": ", format(round(PROP, 2), nsmall = 2), "% of antibiotics use<br>",
                "(", format(round(DID, 2), nsmall = 2), " DDD/1000 inh./day)"
            )
        ))
    return(tmpDF)
}

roa_usage_plot <- function(tmpDF, fn, showDIDPlot = FALSE, hasLegend = FALSE, isDownload = FALSE, isPDF = FALSE) {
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


    fig <- plot_ly(tmpDF,
        x = if (showDIDPlot) ~DID else ~PROP,
        y = ~CountryTerritoryAreaLabel,
        color = ~ROA_NAME,
        colors = c("#89B9E1", "#869876", "#D37F58", "#DFDD79"),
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
        layout(
            barmode = "stack",
            # border around plot
            shapes = list(
                list(
                    type = rect,
                    yref = "paper",
                    x0 = 0,
                    x1 = upperBounds,
                    y0 = 0,
                    y1 = 1,
                    line = list(
                        color = "#818383",
                        width = 1
                    ),
                    layer = "below"
                )
            ),
            yaxis = list(
                title = "",
                fixedrange = TRUE,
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
                gridcolor = x_axis_gridcolor,
                fixedrange = TRUE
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
                    text = "    <b>Route of administration</b>",
                    font = list(
                        family = P_FONT_FAMILY
                    ),
                    side = "top"
                )
            ),
            # create footnote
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
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            ),
            bargap = 0.35
        ) %>%
        config(
            displayModeBar = FALSE
        )

    return(fig)
}
