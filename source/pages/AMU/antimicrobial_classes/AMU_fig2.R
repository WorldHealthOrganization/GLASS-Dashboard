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

    # fill the countries that doesnt submit anything with NA
    baseDF <- data %>% complete(
        COUNTRY = unique(data$COUNTRY),
        am_groups = unique(data$am_groups),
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

    all_ctas <- unique(tmpDF$CountryTerritoryAreaLabel)
    cta_order <- all_ctas

    if (sort == "Alphabetical") {
        names(cta_order) <- gsub("^o", "O", all_ctas) # Handle 'occupied Palestinian territory...' case
        cta_order <- cta_order[sort(names(cta_order), decreasing = TRUE)]
    } else if (sort == "Total Use") {
        cta_order <- all_ctas[order(tmpDF$DID)]
    }

    tmpDF$CountryTerritoryAreaLabel <- factor(tmpDF$CountryTerritoryAreaLabel, levels = cta_order)

    return(tmpDF)
}

amc_fig2_plot <- function(AMGroupsData, fn, hasLegend = FALSE, windowWidth = NULL, isDownload = FALSE, isPDF = FALSE) {
    req(windowWidth)

    plot_colors <- c(
        "Antibiotics" = "#4574C7", 
        "Antifungals" = "#EE7D31", 
        "Antivirals" = "#00B050", 
        "Antituberculosis medicines" = "#FF0000", 
        "Antimalarials" = "#9467BD"
    )
    
    bg_colors <- c(
        "Antibiotics" = "#ECF1F9", 
        "Antifungals" = "#FEF2EA", 
        "Antivirals" = "#E5F7ED", 
        "Antituberculosis medicines" = "#FFE5E5", 
        "Antimalarials" = "#F1FAFA"
    )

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

    maxValFirstGraph <- max(AMGroupsData$DID)
    upperBoundsFirstGraph <- getUpperBounds(maxValFirstGraph, 20)

    if (upperBoundsFirstGraph <= 60) {
        upperBoundsFirstGraph <- 60
    }

    tmpDF <- AMGroupsData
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
    
    am_group <- unique(tmpDF$am_groups)
    
    bar_color <- plot_colors[which(amGroupsAvailable == am_group)]
    bg_color <- bg_colors[which(amGroupsAvailable == am_group)]
    
    maxBounds <- ifelse(amGroupsAvailable["Antibiotics"] == am_group, upperBoundsFirstGraph, 20)
    tickFreq <- ifelse(amGroupsAvailable["Antibiotics"] == am_group, getGraphtick(upperBoundsFirstGraph), 5)
    showVline <- ifelse(amGroupsAvailable["Antibiotics"] == am_group, "lightgrey", "transparent")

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
    fig <- plot_ly(
        tmpDF,
        x = ~DID,
        y = ~ as.numeric(factor(CountryTerritoryAreaLabel)),
        marker = list(color = bar_color),
        type = "bar",
        orientation = "h",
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
                fillcolor = bg_color,
                layer = "below"
              )
            ),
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
            uniformtext = list(minsize = 14, mode = "overflow"),
            showlegend = FALSE,
            bargap = 0.35
        ) %>%
        config(
            displayModeBar = FALSE
        )
    
    if (num_rows > 1) {
        fig <- fig %>%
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
              marker = list(color = "transparent"),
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
              marker = list(color = "transparent"),
              zorder = 0,
              hovertemplate = medianHoverText
            )
    } else {
        fig <- fig %>%
            add_trace(
              y = c(0, 1.5),
              x = medianDID,
              name = "median use",
              type = "scatter",
              mode = "lines",
              line = list(
                color = "black",
                dash = "dash",
                width = 1
              ),
              marker = list(color = "transparent"),
              zorder = 0,
              hovertemplate = medianHoverText
            )
    }

    if (!isDownload) {
        fig <- fig %>%
            # add footnote
            add_annotations(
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
            )
    }

    return(fig)
}
