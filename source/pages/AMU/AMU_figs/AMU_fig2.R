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

# create title = am_groups pairing for plots, the order here will also be used order the panel
amGroupsAvailable <- c(
    "<b>Antibacterials for systemic use</b>" = "Antibacterials (ATC J01, A07AA, P01AB)",
    "<b>Antimycotics and antifungals<br>for systemic use</b>" = "Antimycotics and antifungals for systemic use (J02, D01B)",
    "<b>Antivirals for systemic use</b>" = "Antivirals for systemic use (ATC J05)",
    "<b>Drugs for the treatment<br>of tuberculosis</b>" = "Drugs for the treatment of tuberculosis (ATC J04A)",
    "<b>Antimalarials</b>" = "Antimalarials (ATC P01B)"
)

amc_fig2_data <- function(Countrydta, dat, fn_c, DS, sort = "Alphabetical") {
    data <- dat %>%
        # to filter the data for the report
        inner_join(DS) %>%
        # for the dashboard you will filter based on the selected year
        arrange(desc(YEAR)) %>%
        group_by(COUNTRY, am_groups, YEAR) %>%
        dplyr::summarize(DDD = sum(DDD), DID = sum(DID)) %>%
        ungroup() %>%
        left_join(Countrydta, by = c("COUNTRY" = "Iso3")) %>%
        select(COUNTRY, am_groups, YEAR, DID)

    AMGroupsData <- list()

    for (cAMGroupsIdx in 1:length(amGroupsAvailable)) {
        cAMGroups <- amGroupsAvailable[cAMGroupsIdx]

        # get all data that are in the current iteration of groups
        baseDF <- data %>% filter(am_groups == cAMGroups)

        # fill the countries that doesnt submit anything with NA
        baseDF <- baseDF %>% complete(
            COUNTRY = unique(data$COUNTRY),
            am_groups = cAMGroups,
            fill = list(
                DID = NA
            )
        )

        # get country information
        baseDF <- baseDF %>%
            left_join(Countrydta, by = c("COUNTRY" = "Iso3")) %>%
            select(COUNTRY, am_groups, DID, CountryTerritoryArea, WHORegionName)

        # add region as a row, so it shows on plotly
        tmpDF <- baseDF[FALSE, ]
        regions <- unique(baseDF$WHORegionName)
        for (RegionName in regions[!is.na(regions)]) {
            cRegionGroupDF <- baseDF %>% filter(WHORegionName == RegionName)
            tmpDF <- rbind(tmpDF, cRegionGroupDF)
        }

        # attach footnote letter to the country
        tmpDF <- tmpDF %>%
            left_join(fn_c, by = c("COUNTRY")) %>%
            mutate(
                CountryTerritoryAreaLabel =
                    sprintf("%s<sup>%s</sup>", CountryTerritoryArea, ifelse(!is.na(fn_l), fn_l, ""))
            )

        tmpDF <- tmpDF %>% mutate(hovertext = getHoverTemplate(CountryTerritoryArea, paste0(am_groups, ": ", format(round(DID, 2), nsmall = 2), " DDD/1000 inh./day")))

        AMGroupsData[[cAMGroupsIdx]] <- tmpDF
    }

    all_ctas <- unique(tmpDF$CountryTerritoryAreaLabel)
    cta_order <- all_ctas

    if (sort == "Alphabetical") {
        names(cta_order) <- gsub("^o", "O", all_ctas) # Handle 'occupied Palestinian territory...' case
        cta_order <- cta_order[sort(names(cta_order), decreasing = TRUE)]
    } else if (sort == "Total Use") {
        cta_order <- all_ctas[order(AMGroupsData[[1]]$DID)]
    }

    for (dataIndex in seq_along(AMGroupsData)) {
        AMGroupsData[[dataIndex]]$CountryTerritoryAreaLabel <- factor(AMGroupsData[[dataIndex]]$CountryTerritoryAreaLabel, levels = cta_order)
    }

    return(AMGroupsData)
}

amc_fig2_plot <- function(AMGroupsData, fn, hasLegend = FALSE, windowWidth = NULL, isDownload = FALSE, isPDF = FALSE) {
    req(windowWidth)
    AMGroupsPlots <- list()

    plot_colors <- c("#4574C7", "#EE7D31", "#00B050", "#FF0000", "#9467BD")
    bg_colors <- c("#ECF1F9", "#FEF2EA", "#E5F7ED", "#FFE5E5", "#F1FAFA")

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
    TICK_FONTSIZE_X <- ifelse(isPDF, yes = P_PDF_TICK_XAXIS_SMALL, no = TICK_FONTSIZE)

    bottom_margin <- (nrow(fn) * 40) + ifelse(isPDF, yes = 20, no = 100)
    if (isDownload) {
        bottom_margin <- bottom_margin + 20
    }

    maxValFirstGraph <- max(AMGroupsData[[1]]$DID)
    upperBoundsFirstGraph <- getUpperBounds(maxValFirstGraph, 20)

    if (upperBoundsFirstGraph <= 60) {
        upperBoundsFirstGraph <- 60
    }

    totalDenominator <- 0

    for (cAMGroupsIdx in 1:length(AMGroupsData)) {
        tmpDF <- AMGroupsData[[cAMGroupsIdx]]
        medianDID <- round(median(tmpDF$DID, na.rm = TRUE), digits = 2)
        medianHoverText <- getHoverTemplate(
            "Median use",
            paste0(format(medianDID, nsmall = 2), " DDD/1000 inh./day")
        )

        if (isPDF | isDownload) {
            # Preserve CTA Ordering
            all_ctas <- tmpDF %>% arrange(CountryTerritoryAreaLabel)
            cta_order <- levels(all_ctas$CountryTerritoryAreaLabel)

            tmpDF <- mutate(tmpDF,
                CountryTerritoryAreaLabel = gsub("^United Kingdom of Great Britain and Northern Ireland", "The United Kingdom", CountryTerritoryAreaLabel)
            )
            cta_order <- gsub("^United Kingdom of Great Britain and Northern Ireland", "The United Kingdom", cta_order)

            tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = cta_order)
        }

        tmpDF$DID[is.na(tmpDF$DID)] <- -1

        cAMGroupsTitle <- names(amGroupsAvailable[cAMGroupsIdx])
        cAMGroups <- amGroupsAvailable[cAMGroupsIdx]

        maxBounds <- ifelse(cAMGroupsIdx == 1, upperBoundsFirstGraph, 20)
        tickFreq <- ifelse(cAMGroupsIdx == 1, getGraphtick(upperBoundsFirstGraph), 5)
        showVline <- ifelse(cAMGroupsIdx == 1, "lightgrey", "transparent")


        totalDenominator <- totalDenominator + maxBounds

        legendPadding <- ifelse(hasLegend, 120, 0)
        xAxisTitle_loc <- -1.75 / length(unique(tmpDF$CountryTerritoryArea))
        fn_loc <- -2.2 / length(unique(tmpDF$CountryTerritoryArea))

        num_rows <- length(unique(tmpDF$CountryTerritoryAreaLabel))

        graph_height <- 30 * (num_rows + nrow(fn) + 2) + 100 + legendPadding

        if (isPDF) {
            graph_height <- graph_height * (4 / 7)
        }

        x_tick_angle <- ifelse(isPDF, 90, 0)

        # The median line needs to be a trace in order to have hover text.
        # However, there are issues with using a discrete y-axis (for the CTAs),
        # and a continuous y-axis (for a scatter graph with lines for median).
        # Converting the CTAs to use a continuous y-axis works nicely.
        cPlot <- plot_ly(tmpDF,
            x = ~DID,
            y = ~ as.numeric(factor(CountryTerritoryAreaLabel)),
            color = I(plot_colors[cAMGroupsIdx]),
            type = "bar",
            orientation = "h",
            name = cAMGroupsTitle,
            showlegend = hasLegend,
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
            # Horrible hack to get hover on median line working well
            # For some reason, plotly requires the y axis to be same dimension for all traces
            # In order to fix hover behaviour when a low-value median line overlaps low-value bars,
            # plot each 'point' of the median line in between each CTA bar.
            # Then need a second trace to fill the rest of the y-axis.
            add_trace(
                y = seq(0.5, num_rows - 0.5, length = num_rows),
                x = medianDID,
                name = "median use",
                type = "scatter",
                mode = "lines",
                line = list(
                    color = "black",
                    dash = "dash",
                    width = 1
                ),
                zorder = 0,
                hovertemplate = medianHoverText
            ) %>%
            add_trace(
                y = c(num_rows - 0.5, num_rows + 0.4, seq(num_rows + 0.4, num_rows + 0.5, length = num_rows - 2)),
                x = medianDID,
                name = "median use",
                type = "scatter",
                mode = "lines",
                line = list(
                    color = "black",
                    dash = "2px,8px,8px,8px", # seamless merging of the two dashed lines (arbitrary numbers, just seems to work)
                    width = 1
                ),
                zorder = 0,
                hovertemplate = medianHoverText
            )

        if (nrow(tmpDF) != 0) {
            if (windowWidth > 1400) {
                nr_offset <- 0.5
            } else {
                nr_offset <- 1
            }

            cPlot <- cPlot %>%
                # Create NR label
                add_annotations(
                    data = tmpDF,
                    xref = "paper",
                    xanchor = "left",
                    x = 0.01,
                    y = ~ as.numeric(factor(CountryTerritoryAreaLabel)),
                    text = ifelse(tmpDF$DID == -1, "NR", ""),
                    showarrow = FALSE,
                    font = list(
                        family = P_FONT_FAMILY,
                        size = TICK_FONTSIZE
                    )
                )
        }

        cPlot <- cPlot %>%
            layout(
                yaxis = list(
                    title = "",
                    range = c(0.5, num_rows + 0.5),
                    hoverdistance = 8,
                    tickfont = list(
                        size = TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    ticktext = ~ sort(tmpDF$CountryTerritoryAreaLabel),
                    tickvals = seq_along(tmpDF$CountryTerritoryAreaLabel),
                    fixedrange = TRUE
                ),
                xaxis = list(
                    tickmode = "array",
                    range = c(0, maxBounds),
                    tickvals = seq(0, maxBounds, by = tickFreq),
                    tickfont = list(
                        size = TICK_FONTSIZE_X,
                        family = P_FONT_FAMILY
                    ),
                    gridcolor = showVline,
                    fixedrange = TRUE,
                    tickangle = x_tick_angle
                ),
                margin = list(
                    pad = 10,
                    t = legendPadding,
                    b = bottom_margin
                ),
                uniformtext = list(minsize = 14, mode = "overflow"),
                showlegend = FALSE,
                bargap = 0.35
            ) %>%
            config(
                displayModeBar = FALSE
            )

        if (cAMGroupsIdx == 1) {
            # Large (first) sub plot layout adjustments
            cPlot <- cPlot %>% layout(
                shapes = list(
                    list(
                        type = rect,
                        yref = "paper",
                        x0 = -1,
                        x1 = maxBounds,
                        y0 = 0,
                        y1 = 1,
                        line = list(
                            color = "#818383",
                            width = 1
                        ),
                        fillcolor = bg_colors[cAMGroupsIdx],
                        layer = "below"
                    )
                )
            )
        } else {
            # Smaller sub plots layout adjustments
            cPlot <- cPlot %>% layout(
                # set border
                shapes = list(
                    list(
                        type = rect,
                        yref = "paper",
                        x0 = -1,
                        x1 = maxBounds,
                        y0 = 0,
                        y1 = 1,
                        fillcolor = bg_colors[cAMGroupsIdx],
                        layer = "below"
                    ),
                    list(
                        type = line,
                        yref = "paper",
                        x0 = -1,
                        x1 = maxBounds,
                        y0 = 0,
                        y1 = 0,
                        line = list(
                            color = "#818383",
                            width = 1
                        ),
                        layer = "below"
                    ),
                    list(
                        type = line,
                        yref = "paper",
                        x0 = -1,
                        x1 = maxBounds,
                        y0 = 1,
                        y1 = 1,
                        line = list(
                            color = "#818383",
                            width = 1
                        ),
                        layer = "below"
                    )
                )
            )
        }

        AMGroupsPlots[[cAMGroups]] <- cPlot
    }

    totalDenominator <- totalDenominator / 20
    individualNominator <- 1 + (totalDenominator * 0.01)
    firstGraphNominator <- totalDenominator - (individualNominator * 4)
    fig <- subplot(AMGroupsPlots, shareY = TRUE, margin = c(0.01), widths = c(
        firstGraphNominator / totalDenominator,
        individualNominator / totalDenominator,
        individualNominator / totalDenominator,
        individualNominator / totalDenominator,
        individualNominator / totalDenominator
    )) %>%
        layout(
            # add xaxis title
            annotations = list(
                text = sprintf("DDD/1000 inh./day"),
                xref = "x2 domain",
                yref = "paper",
                x = 0.5,
                y = xAxisTitle_loc,
                showarrow = FALSE,
                xanchor = "center",
                yanchor = "top",
                align = "center",
                font = list(
                    family = P_FONT_FAMILY,
                    size = AXES_TITLE_FONTSIZE
                )
            ),
            showlegend = hasLegend,
            uniformtext = list(minsize = 14, mode = "overflow"),
            legend = list(
                orientation = "h",
                xanchor = "center",
                yanchor = "bottom",
                x = 0.47,
                y = 1.02,
                tracegroupgap = 40,
                title = list(
                    text = "    <b>Antimicrobial classes</b>",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = TICK_FONTSIZE
                    ),
                    side = "top"
                ),
                font = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                itemclick = FALSE
            )
        )

    if (!isDownload) {
        fig <- fig %>%
            # add footnote
            add_annotations(
                text = paste0(getFootnoteAnnotations(fn), ifelse(isPDF, "", "NR: Not reported")),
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
            )
    }

    return(fig)
}
