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

amc_fig3_data <- function(Countrydta, dat, sort, sortByDID = FALSE, fn_c, DS) {
    # Preparing the dataset for ggplot
    DATA_ATC3 <- dat %>%
        inner_join(DS) %>%
        ungroup() %>%
        filter(am_groups %like% "Antibacterials") %>%
        mutate(ATC3 = substr(ATC5, 1, 4)) %>%
        group_by(COUNTRY, YEAR) %>%
        dplyr::mutate(TOTAL_DID = sum(DID)) %>%
        ungroup() %>%
        group_by(COUNTRY, YEAR, ATC3, TOTAL_DID) %>%
        dplyr::summarise(DID = sum(DID)) %>%
        ungroup() %>%
        mutate(PROP = (100 * DID) / TOTAL_DID) %>%
        left_join(atc_classification, by = c("ATC3" = "CODE")) %>%
        select(-c(NAME, LEVEL)) %>%
        left_join(Countrydta, by = c("COUNTRY" = "Iso3"))

    baseDF <- DATA_ATC3 %>%
        left_join(atc_colors, by = c("ATC3" = "ATC")) %>%
        select(COUNTRY, ATC3, DID, ATC_NAME, CountryTerritoryArea, WHORegionName, COLOR, PROP)

    # add region row to be plotted in plotly as well
    tmpDF <- baseDF[FALSE, ]
    regions <- unique(baseDF$WHORegionName)
    for (RegionName in regions[!is.na(regions)]) {
        cRegionGroupDF <- baseDF %>% filter(WHORegionName == RegionName)
        tmpDF <- rbind(tmpDF, cRegionGroupDF)
    }

    # attach footnote letter to the country
    tmpDF <- tmpDF %>%
        left_join(fn_c, by = c("COUNTRY")) %>%
        mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))


    all_ctas <- tmpDF %>%
        select(CountryTerritoryAreaLabel) %>%
        distinct()
    frameToSort <- tmpDF %>%
        select(ATC3, DID, PROP, CountryTerritoryAreaLabel) %>%
        {
            if (sort != "Alphabetical") filter(., ATC3 == sort) else .
        } %>%
        right_join(all_ctas) %>%
        mutate(cta_formatted = gsub("^o", "O", CountryTerritoryAreaLabel)) %>%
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

    reverseOrder <- sort == "Alphabetical"
    cta_order <-
        frameToSort$CountryTerritoryAreaLabel[order(frameToSort[[sortColumn]])] %>%
        unique() %>%
        {
            if (reverseOrder) rev(.) else .
        }

    tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = cta_order)

    # create order for label
    labelOrder <- baseDF[!duplicated(baseDF$ATC3), ] %>%
        arrange(ATC3) %>%
        select(ATC_NAME) %>%
        unlist()

    # set stacked barplot order
    tmpDF$ATC_NAME <- factor(tmpDF$ATC_NAME, levels = labelOrder)

    # create grouping for legend so it appears as 2 column
    tmpDF <- tmpDF %>% mutate(ATC_Legend_Group = ifelse(match(ATC_NAME, labelOrder) <= (length(labelOrder) / 2), "group1", "group2"))

    return(tmpDF)
}

amc_fig3_plot <- function(dat, fn, showDIDPlot = FALSE, hasLegend = FALSE, isDownload = FALSE, isPDF = FALSE) {
    tmpDF <- dat$data
    colorOrder <- dat$colors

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

    graph_height <- 30 * (length(unique(tmpDF$CountryTerritoryArea)) + nrow(fn)) + 10 * length(unique(tmpDF$COLOR)) + legendPadding

    tmpDF <- tmpDF %>%
        mutate(hovertext = getHoverTemplate(
            CountryTerritoryArea,
            paste0(
                ATC_NAME, ": ", format(round(DID, 2), nsmall = 2), " DDD/1000 inh./day<br>",
                "(", format(round(PROP, 2), nsmall = 2), "% of antibiotics use)"
            )
        ))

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
        color = ~ATC_NAME,
        colors = colorOrder,
        type = "bar",
        orientation = "h",
        height = graph_height,
        legendgroup = ~ATC_Legend_Group, # set grouped legend
        name = ~ATC_NAME,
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
            # set border around plots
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
                range = c(0, upperBounds),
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
                b = nrow(fn) * 40,
                r = ifelse((isPDF | isDownload), 0, 60)
            ),
            showlegend = hasLegend,
            legend = list(
                orientation = "h",
                xanchor = "center",
                yanchor = "bottom",
                x = 0.38,
                y = 1.02,
                traceorder = "normal",
                tracegroupgap = 40,
                title = list(
                    text = "    <b>Pharmacological subgroups</b>",
                    font = list(
                        family = P_FONT_FAMILY
                    ),
                    side = "top"
                ),
                itemclick = FALSE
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
