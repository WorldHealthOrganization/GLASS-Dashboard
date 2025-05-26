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

penicillinsTable <- function(Countrydta, dat, fn_c) {
    ({
        DATA_AWR <- dat %>%
            mutate(ATC4 = substr(ATC5, 1, 5)) %>%
            filter(ATC4 == "J01CE" | ATC4 == "J01CF" | ATC4 == "J01CA" | ATC4 == "J01CR") %>%
            group_by(COUNTRY, ATC4, YEAR) %>%
            dplyr::summarise(DDD = sum(DDD), DID = sum(DID)) %>%
            ungroup() %>%
            group_by(COUNTRY, YEAR) %>%
            dplyr::mutate(TOTAL_DDD = sum(DDD)) %>%
            ungroup() %>%
            dplyr::mutate(PROP = 100 * DDD / TOTAL_DDD) %>%
            left_join(atc_classification, by = c("ATC4" = "CODE")) %>%
            select(COUNTRY, ATC4, ATC_NAME, DID, DDD, PROP, YEAR) %>%
            left_join(Countrydta, by = c("COUNTRY" = "Iso3"))

        DATA_AWR$ATC4 <- factor(DATA_AWR$ATC4, levels = c("J01CA", "J01CE", "J01CF", "J01CR"))

        tmpDF <- DATA_AWR[FALSE, ]
        regions <- unique(DATA_AWR$WHORegionName)
        for (RegionName in regions[!is.na(regions)]) {
            cRegionGroupDF <- DATA_AWR %>% filter(WHORegionName == RegionName)
            tmpDF <- rbind(tmpDF, cRegionGroupDF)
        }

        # attach footnote letter to the country
        tmpDF <- tmpDF %>%
            left_join(fn_c, by = c("COUNTRY")) %>%
            mutate(CountryTerritoryAreaLabel = sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, "")))

        # set order of Y axis country
        countryOrder <- rev(unique(
            tmpDF$CountryTerritoryAreaLabel[order(tmpDF$CountryTerritoryAreaLabel)]
        ))
        tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = countryOrder)

        tmpDF <- tmpDF %>%
            mutate(hovertext = hoverPropDIDformat(CountryTerritoryArea, YEAR, ATC_NAME, PROP, "penicillins", DID))

        return(tmpDF)
    })
}

penicillinsPlot <- function(tmpDF, fn, showDIDPlot = FALSE, hasLegend = FALSE, isDownload = FALSE, isPDF = FALSE) {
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
        tmpDF <- tmpDF %>%
            mutate(
                CountryTerritoryAreaLabel = ifelse(COUNTRY == "GBR",
                    sprintf("The United Kingdom<sup>%s</sup>", ifelse(!is.na(fn_l), fn_l, "")),
                    sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, ""))
                )
            )

        countryOrder <- tmpDF$CountryTerritoryAreaLabel[order(tmpDF$CountryTerritoryAreaLabel)] %>%
            unique() %>%
            rev()

        tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = countryOrder)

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

        upperBounds <- getUpperBounds(maxDID, 20) %>% max(20)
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
        color = ~ATC4,
        colors = c("#528B8B", "#97FFFF", "#79CDCD", "#2F4F4F"),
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
                    text = "    <b>Penicillins subgroups</b>",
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
