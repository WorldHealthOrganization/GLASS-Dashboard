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



# Render utility ------------------------------------------------------------------------------


g_renderPathogenSelectize <- "{
                                        item: function(item, escape) {
                                            if(item.label.endsWith('spp.')) {
                                                return '<div>' + item.label.replace(/(.+) spp.?/, '<i>$1</i> spp.') + '</div>';
                                            } else {
                                                return '<div><i>' + item.label + '</i></div>';
                                            }
                                        },
                                        option: function(item, escape) {
                                            if(item.label.endsWith('spp.')) {
                                                return '<div>' + item.label.replace(/(.+) spp.?/, '<i>$1</i> spp.') + '</div>';
                                            } else {
                                                return '<div><i>' + item.label + '</i></div>';
                                            }
                                        }
                                    }"



# Plots -----------------------------------------------------------------------


P_LINE1_WIDTH <- 3
P_LINE2_WIDTH <- 1.5
P_HEIGHT <- 215
P_LABEL_TILT <- -90
P_OUTLINE_COLOR <- "rgb(0,32,92)"


# Suggest to avoid using directly, use formatBigNumber_V instead
formatBigNumber <- function(num, treatZeroAsNA = FALSE) {
    if (length(num) == 0) {
        return("-")
    }

    num <- as.numeric(num)

    if (is.na(num) || (treatZeroAsNA && num == 0)) {
        return("-")
    }

    if (nchar(round(num)) <= 4) {
        return(num)
    }

    return(format(num, big.mark = " "))
}

formatBigNumber_V <- Vectorize(formatBigNumber)

formatDecimalAsText <- function(num, dp = 2) {
    format(round(num, dp), nsmall = dp)
}

formatDecimalAsTextLessThan <- function(num, dp = 2) {
  lapply(num, function(x) {
    if (x <= 0) {
      return("0")
    } else if (dp == 2 && x < 0.005) {
      return("<0.00")
    } else if (dp == 1 && x < 0.05) {
      return("<0.0")
    }
    return(format(round(x, dp), nsmall = dp))
  })
}

showXAxisTitle <- function(fig, download = FALSE, print = FALSE) {
    AXES_TITLE_FONTSIZE <- P_AXES_TITLE_FONTSIZE
    if (download) {
        AXES_TITLE_FONTSIZE <- P_DL_AXES_TITLE_FONTSIZE
    }
    if (print) {
        AXES_TITLE_FONTSIZE <- 10
    }
    fig <- fig %>% layout(
        xaxis = list(
            title = list(
                text = "Year",
                font = list(
                    size = AXES_TITLE_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                standoff = 20
            )
        )
    )

    return(fig)
}

addTitles <- function(figsPlots, graphTitle, plotNrow = 1, print = FALSE) {
    if (print) {
        P_GRAPH_TITLE_FONTSIZE <- 12
    }
    for (i in 1:length(graphTitle)) {
        titleText <- graphTitle[i]
        yDomain <- paste0("y", plotNrow, " domain")
        textWidthVal <- ifelse(print, 137, 250)

        figsPlots[[i]] <- figsPlots[[i]] %>%
            add_annotations(
                text = sprintf("%s", titleText),
                xref = "paper",
                yref = yDomain,
                showarrow = FALSE,
                x = 0.5,
                y = 0.3,
                width = textWidthVal,
                align = "center",
                font = list(
                    size = P_GRAPH_TITLE_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                xanchor = "center",
                yanchor = "bottom"
            )
    }

    return(figsPlots)
}

getHoverTemplate <- function(title, content) {
    return(
        paste0("<b>", title, "</b><br>", content, "<extra></extra>")
    )
}

hoverDIDformat <- function(country, year, groupname, did) {
    getHoverTemplate(
        paste0(country, ", ", year),
        paste0(groupname, ": ", formatDecimalAsText(did), " DDD/1000 inh./day")
    )
}

hoverDIDPropformat <- function(country, year, groupname, did, prop, consumptiontype = "antibiotics") {
    getHoverTemplate(
        paste0(country, ", ", year),
        paste0(groupname, ": ", formatDecimalAsText(did), " DDD/1000 inh./day (", formatDecimalAsText(prop), "% of ", consumptiontype, " use)")
    )
}

hoverPropDIDformat <- function(country, year, groupname, prop, consumptiontype, did) {
    getHoverTemplate(
        paste0(country, ", ", year),
        paste0(
            groupname, ": ",
            if_else(consumptiontype %in% c("antibacterials", "antibiotics"), "", "<br>"),
            formatDecimalAsText(prop), "% of ", consumptiontype, " use (",
            formatDecimalAsText(did), " DDD/1000 inh./day)"
        )
    )
}

# Method to create lineplot for Fig 5,7,8
createLinePlot <- function(df,
                           xAxis,
                           yAxis1,
                           yAxis2,
                           yAxis1HoverText = "",
                           yAxis2HoverText = "",
                           line1Label,
                           line1Color = "rgb(0,32,92)",
                           line2Label,
                           line2Color = "rgb(242,104,41)",
                           plotTitle = "",
                           minBounds = 0,
                           maxBounds,
                           plotCount,
                           showXTitle = FALSE,
                           showXLabel = FALSE,
                           standOffs = 0,
                           showLegend = FALSE,
                           legendGroup = "group1",
                           download = FALSE,
                           print = FALSE,
                           isPDF = FALSE) {
    TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    legendSize <- ifelse(print, 10, 12)
    if (print) {
        AXES_TITLE_FONTSIZE <- 10
        TICK_FONTSIZE <- 10
    }

    if (isPDF) {
        AXES_TITLE_FONTSIZE <- 9
        TICK_FONTSIZE <- 9
    }

    tmpDF <- df %>% mutate(xAxis = as.numeric(xAxis))
    nTickY <- maxBounds / 5
    maxBoundsWithOffset <- maxBounds * 1.05

    legendOffset <- case_when(
        plotCount == 1 ~ 0.75,
        plotCount == 2 ~ 0.845,
        plotCount == 3 ~ 0.88,
        plotCount == 4 ~ 0.9,
        plotCount == 5 ~ 0.915,
        plotCount == 6 ~ 0.9275,
        plotCount == 7 ~ 0.935,
        plotCount == 8 ~ 0.945,
        plotCount == 9 ~ 955,
        plotCount == 10 ~ 0.9077,
        plotCount == 11 ~ 0.9150,
        plotCount == 12 ~ 0.9210,
        plotCount == 13 ~ 0.9265,
        TRUE ~ 0
    )

    if (plotCount > 13) {
        overflow <- plotCount - 13
        overflowAdd <- (overflow * 0.0050)
        overflowDec <- (overflow * 0.0005)
        if (overflowAdd > overflowDec) {
            legendOffset <- overflowAdd + 0.9265 - overflowDec
        } else {
            legendOffset <- 0
        }
    }

    offset <- ifelse(plotCount == 1, 30, 0)
    fixedRange <- ifelse(print, T, F)

    fig <- plot_ly(tmpDF,
        x = xAxis,
        y = yAxis1,
        type = "scatter",
        mode = "lines",
        name = line1Label,
        showlegend = showLegend,
        legendgroup = legendGroup,
        line = list(color = line1Color, width = P_LINE1_WIDTH),
        height = (P_HEIGHT * plotCount) + (100 * 2) + 65 + offset,
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(xAxis, yAxis1HoverText)
    ) %>%
        add_trace(
            y = yAxis2,
            name = line2Label,
            showlegend = showLegend,
            legendgroup = legendGroup,
            line = list(color = line2Color, width = P_LINE2_WIDTH),
            hovertemplate = getHoverTemplate(xAxis, yAxis2HoverText),
            hoverlabel = list(
                bgcolor = "white", color = "black",
                font = list(
                    family = P_FONT_FAMILY,
                    size = TICK_FONTSIZE - 2
                )
            )
        ) %>%
        layout(
            legend = list(
                yanchor = "bottom",
                x = -0.005,
                y = legendOffset,
                orientation = "h",
                font = list(
                    size = legendSize,
                    family = P_FONT_FAMILY
                ),
                traceorder = "normal+grouped"
            ),
            shapes = list(
                list(
                    type = rect,
                    xref = "paper",
                    yref = "paper",
                    x0 = 0,
                    x1 = 1,
                    y0 = 0,
                    y1 = 1,
                    fillcolor = ifelse(isPDF, "rgba(0, 0, 0, 0)", g_quaternaryColour),
                    line = list(
                        color = "transparent"
                    ),
                    layer = "below"
                )
            ),
            margin = list(
                pad = 5
            ),
            yaxis = list(
                side = "right",
                range = c(minBounds, maxBoundsWithOffset),
                tickmode = "array",
                tickvals = seq(0, maxBounds, by = nTickY),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = fixedRange
            ),
            xaxis = list(
                showticklabels = showXLabel,
                range = c(min(tmpDF$xAxis) - 0.375, max(tmpDF$xAxis) + 0.375),
                tickvals = seq(min(tmpDF$xAxis), max(tmpDF$xAxis)),
                tickangle = P_LABEL_TILT,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = fixedRange
            )
        ) %>%
        add_annotations(
            text = sprintf("%s", plotTitle),
            xref = "paper",
            yref = "paper",
            showarrow = FALSE,
            width = 200,
            align = "center",
            xanchor = "right",
            yanchor = "middle",
            x = -0.03 - standOffs,
            y = 0.5,
            textangle = -90,
            font = list(
                size = AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            )
        )

    if (isPDF) {
        fig <- fig %>% layout(legend = list(bgcolor = "rgba(0,0,0,0)"))
    }

    if (showXTitle) {
        fig <- showXAxisTitle(fig, download)
    }

    return(fig)
}

# Method to create a marker plot Fig 5,7,8
createMarkerPlot <- function(df,
                             xAxis,
                             yAxis,
                             hoverTitle = "",
                             hoverText = "",
                             minBounds = 0,
                             maxBounds,
                             plotCount,
                             showXTitle = FALSE,
                             showXLabel = FALSE,
                             plotTitle = "",
                             download = FALSE,
                             print = FALSE,
                             isPDF = FALSE) {
    TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    if (print) {
        AXES_TITLE_FONTSIZE <- 10
        TICK_FONTSIZE <- 10
    }
    nTickY <- maxBounds / 5
    maxBoundsWithOffset <- maxBounds * 1.05

    offset <- ifelse(plotCount == 1, 30, 0)

    fixedRange <- ifelse(print, T, F)

    marker_list <- list(
        color = g_primaryColour,
        line = list(
            color = P_OUTLINE_COLOR,
            width = 0.5
        )
    )

    if (isPDF) {
        marker_list <- list(
            color = g_primaryColour,
            size = 2,
            line = list(
                color = P_OUTLINE_COLOR,
                width = 1
            )
        )

        plot_height <- (P_HEIGHT * plotCount) / 4 + 100 + 65 + offset
    } else {
        plot_height <- (P_HEIGHT * plotCount) + (100 * 2) + 65 + offset
    }



    fig <- plot_ly(
        data = df,
        x = xAxis,
        y = yAxis,
        type = "scatter",
        mode = "markers",
        showlegend = FALSE,
        marker = marker_list,
        height = plot_height,
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(hoverTitle, hoverText)
    ) %>%
        layout(
            shapes = list(
                list(
                    type = rect,
                    xref = "paper",
                    yref = "paper",
                    x0 = 0,
                    x1 = 1,
                    y0 = 0,
                    y1 = 1,
                    fillcolor = ifelse(isPDF, "rgba(0, 0, 0, 0)", g_quaternaryColour),
                    line = list(
                        color = "transparent"
                    ),
                    layer = "below"
                )
            ),
            margin = list(
                pad = 5
            ),
            yaxis = list(
                title = "",
                range = c(minBounds, maxBoundsWithOffset),
                side = "right",
                tickmode = "array",
                tickvals = seq(0, maxBounds, by = nTickY),
                fixedrange = fixedRange,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            ),
            xaxis = list(
                showticklabels = showXLabel,
                tickangle = P_LABEL_TILT,
                tickmode = "array",
                tickvals = seq(min(df$Year), max(df$Year)),
                fixedrange = fixedRange,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )
        ) %>%
        add_annotations(
            text = sprintf("%s", plotTitle),
            xref = "paper",
            yref = "paper",
            showarrow = FALSE,
            width = 200,
            align = "center",
            xanchor = "right",
            yanchor = "middle",
            x = -0.03,
            y = 0.5,
            textangle = -90,
            font = list(
                size = AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            )
        )

    if (showXTitle) {
        fig <- showXAxisTitle(fig, download)
    }

    return(fig)
}

# Method to create interquartileLineChart
createInterquartileLinePlot <- function(df,
                                        xAxis,
                                        minYBounds = 0,
                                        maxYBounds,
                                        plotCount = 0,
                                        showXTitle = FALSE,
                                        showXLabel = FALSE,
                                        offsetX = 0.25,
                                        ticksuffix = "",
                                        tickSide = "right",
                                        plotTitle = "",
                                        yAxisTitle = "",
                                        isPercentileData = FALSE,
                                        download = FALSE,
                                        print = FALSE,
                                        isPDF = FALSE) {
    # TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    # AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    fixedRange <- ifelse(print, T, F)
    AXES_TITLE_FONTSIZE <- P_AXES_TITLE_FONTSIZE
    TICK_FONTSIZE <- P_TICK_FONTSIZE

    if (print) {
        AXES_TITLE_FONTSIZE <- 10
        TICK_FONTSIZE <- 10
        plotHeight <- 300
    }

    if (download) {
        TICK_FONTSIZE <- P_DL_TICK_FONTSIZE
        AXES_TITLE_FONTSIZE <- P_DL_AXES_TITLE_FONTSIZE
    }

    minXBounds <- min(df$Year) - offsetX
    maxXBounds <- max(df$Year) + offsetX

    nTickY <- maxYBounds / 5
    maxBoundsWithOffset <- maxYBounds * 1.05

    plotHeight <- NULL
    if (!print) {
        if (plotCount != 0) {
            offset <- ifelse(plotCount == 1, 30, 0)
            plotHeight <- (P_HEIGHT * plotCount) + (100 * 2) + 65 + offset
        } else {
            plotHeight <- 400
        }
    } else {
        plotHeight <- 300
    }
    if (isPDF) {
        plotHeight <- 200
    }

    hoverTextTemplate <- "<b>%s</b><br>Median (IQR): %.1f (%.1f, %.1f)<br>Min-Max: %.1f -  %.1f"

    if (isPercentileData) {
        hoverTextTemplate <- "<b>%s</b><br><br>Median (IQR) %%: %.1f (%.1f, %.1f)<br>Min-Max (%%): %.1f - %.1f"
    }

    fig <- plot_ly(df,
        x = ~xAxis,
        y = ~Q1,
        type = "scatter",
        mode = "lines",
        showlegend = FALSE,
        line = list(color = "transparent"),
        name = "Q1",
        hoverinfo = "text",
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertext = ~ sprintf(
            hoverTextTemplate,
            xAxis, Median, Q1, Q3, Min, Max
        ),
        height = plotHeight
    ) %>%
        add_trace(
            y = ~Q3,
            type = "scatter",
            mode = "lines",
            showlegend = FALSE,
            fill = "tonexty",
            fillcolor = "rgb(107,175,227)",
            line = list(color = "transparent"),
            name = "Q3",
            hoverinfo = "none"
        ) %>%
        add_trace(
            y = ~Median,
            showlegend = FALSE,
            type = "scatter",
            mode = "lines",
            line = list(width = 2, color = "rgb(1,34,93)"),
            name = "Median",
            hoverinfo = "none"
        ) %>%
        layout(
            hovermode = "x",
            shapes = list(
                list(
                    type = rect,
                    xref = "paper",
                    yref = "paper",
                    x0 = 0,
                    x1 = 1,
                    y0 = 0,
                    y1 = 1,
                    fillcolor = ifelse(isPDF, "rgba(0, 0, 0, 0)", g_quaternaryColour),
                    line = list(
                        color = "transparent"
                    ),
                    layer = "below"
                )
            ),
            autosize = TRUE,
            margin = list(
                pad = 5
            ),
            xaxis = list(
                range = c(minXBounds, maxXBounds),
                tickangle = -90,
                tickmode = "array",
                tickvals = seq(min(df$Year), max(df$Year)),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = fixedRange,
                showticklabels = showXLabel
            ),
            yaxis = list(
                title = list(
                    text = yAxisTitle,
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    )
                ),
                range = c(minYBounds, maxBoundsWithOffset),
                side = tickSide,
                tickmode = "array",
                tickvals = seq(0, maxYBounds, by = nTickY),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = fixedRange,
                ticksuffix = ticksuffix
            )
        ) %>%
        add_annotations(
            text = sprintf("%s", plotTitle),
            xref = "paper",
            yref = "paper",
            showarrow = FALSE,
            width = 200,
            align = "center",
            xanchor = "right",
            yanchor = "middle",
            x = -0.03,
            y = 0.5,
            textangle = -90,
            font = list(
                size = AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            )
        )

    if (showXTitle) {
        fig <- showXAxisTitle(fig, download, print)
    } else {
        fig <- fig %>% layout(
            xaxis = list(
                title = list(
                    text = ""
                )
            )
        )
    }

    return(fig)
}

# Method to add trailing Blank Plot on the start and end, to make sure all plots are same size
addEmptyHeaderFooterPlotOnList <- function(listX) {
    listX <- append(listX, list(createBlankPlot()))
    listX <- append(listX, list(createBlankPlot()), after = 0)

    return(listX)
}

# Method to create blank plot
createBlankPlot <- function() {
    plot_ly(
        type = "scatter",
        mode = "lines"
    ) %>%
        layout(
            xaxis = list(
                visible = FALSE,
                fixedrange = TRUE
            ),
            yaxis = list(
                title = NULL,
                showticklabels = FALSE,
                visible = FALSE,
                range = c(0, 100),
                fixedrange = TRUE
            )
        )
}

# Method to create plot that shows Not available text
createNotAvailablePlot <- function(text = "<b>Not available for selected filters</b>",
                                   ml = 120, mr = 150, mt = 0, mb = 0,
                                   yTickLabel = "",
                                   showXTicklabels = FALSE,
                                   hasSmallOffset = FALSE,
                                   print = FALSE,
                                   isPDF = FALSE) {
    # show YAxisLabel if it's provided
    if (yTickLabel != "") {
        yTickVisible <- TRUE
    } else {
        yTickVisible <- FALSE
    }

    bg_fill <- ifelse(isPDF, "white", g_secondaryColour)

    if (hasSmallOffset) {
        background <- list(
            # Custom sized background
            type = rect,
            yref = "paper",
            x0 = -1,
            x1 = 101,
            y0 = 0,
            y1 = 1,
            fillcolor = bg_fill,
            line = list(
                color = "transparent"
            )
        )
    } else {
        background <- list(
            # Custom sized background
            type = rect,
            yref = "paper",
            xref = "paper",
            x0 = 0,
            x1 = 1,
            y0 = 0,
            y1 = 1,
            fillcolor = bg_fill,
            line = list(
                color = "transparent"
            )
        )
    }

    fig <- plot_ly(
        type = "scatter",
        mode = "lines",
        y = yTickLabel
    )

    if (print) {
        P_TICK_FONTSIZE <- 14
        text <- ifelse(isPDF,
            "Not available</b>\nfor selected filters",
            paste0("<b>Not available</b>", "\n", "<b>for selected filters</b>")
        )
        fig <- fig %>%
            layout(
                showlegend = FALSE,
                xaxis = list(
                    zeroline = FALSE,
                    showticklabels = showXTicklabels,
                    range = c(-5, 105),
                    tickvals = seq(0, 100, by = 20),
                    tickmode = "array",
                    tickfont = list(
                        size = P_TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    visible = showXTicklabels,
                    fixedrange = TRUE
                ),
                yaxis = list(
                    title = NULL,
                    visible = yTickVisible,
                    showticklabels = yTickVisible,
                    showgrid = FALSE,
                    fixedrange = TRUE
                ),
                margin = list(l = ml, r = mr, t = mt, b = mb, pad = 5),
                shapes = list(
                    background
                )
            ) %>%
            add_annotations(
                x = 0.5,
                y = 0.5,
                text = text,
                xref = "paper",
                yref = "paper",
                xanchor = "center",
                yanchor = "middle",
                showarrow = FALSE,
                align = "center",
                font = list(
                    size = P_TICK_FONTSIZE,
                    family = P_FONT_FAMILY,
                    color = g_primaryColour
                )
            ) %>%
            plotly::config(displayModeBar = FALSE) %>%
            style(hoverinfo = "none")
    } else {
        fig <- fig %>%
            layout(
                showlegend = FALSE,
                xaxis = list(
                    zeroline = FALSE,
                    showticklabels = showXTicklabels,
                    range = c(-5, 105),
                    tickvals = seq(0, 100, by = 20),
                    tickmode = "array",
                    tickfont = list(
                        size = P_TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    visible = showXTicklabels,
                    fixedrange = TRUE
                ),
                yaxis = list(
                    title = NULL,
                    visible = yTickVisible,
                    showticklabels = yTickVisible,
                    showgrid = FALSE,
                    fixedrange = TRUE
                ),
                margin = list(l = ml, r = mr, t = mt, b = mb, pad = 5),
                shapes = list(
                    background
                )
            ) %>%
            add_annotations(
                x = 0.5,
                y = 0.5,
                text = text,
                xref = "paper",
                yref = "paper",
                xanchor = "center",
                yanchor = "middle",
                showarrow = FALSE,
                align = "center",
                font = list(
                    size = 20,
                    family = P_FONT_FAMILY,
                    color = g_primaryColour
                )
            )
    }
}

# Method to calculate margin based on Fixed number
getPlotlyMargin <- function(plotRowCount, baseMargin = 0.24) {
    return(baseMargin / plotRowCount)
}

# Method to build RMD file, used to generate Plots Heading for HTML output
buildRmdPlotTemplate <- function(plots, g_specimen_lookup) {
    body <- sapply(1:length(plots), function(x) {
        header <- paste0("\n### ", names(g_specimen_lookup[g_specimen_lookup == g_specimen_lookup[[x]]]))
        rmarkStartTag <- "\n```{r}\n"
        parts <- paste0("plots[[", x, "]]")
        rmarkCloseTag <- "\n```\n\n"

        return(paste(header, rmarkStartTag, parts, rmarkCloseTag, sep = "\n"))
    })

    return(paste(body, sep = "\n"))
}

# Method to get quartile using quantile function
getQuantileDF <- function(df, valueColName) {
    quantileDF <- df %>%
        summarise_at(vars(valueColName), list(
            Min = min,
            Q1 = ~ quantile(., probs = 0.25),
            Median = median,
            Q3 = ~ quantile(., probs = 0.75),
            Max = max
        )) %>%
        ungroup()

    return(quantileDF)
}

getSubplotsColumns <- function(..., autoHeight = TRUE) {
    figsPlots <- lapply(list(...), function(plotX) {
        actualPlotCount <- (length(plotX) - 2)

        TotalHeight <- (P_HEIGHT * actualPlotCount) + (100 * 2) + 65
        if (actualPlotCount == 1) {
            TotalHeight <- TotalHeight - 65
        }

        marginY <- 15 / TotalHeight
        plotXMargin <- c(0.035, 0.035, marginY, marginY)

        PaddingHeightPercentage <- 100 / TotalHeight
        RemainderPercentage <- 1 - (PaddingHeightPercentage * 2)

        individualHeights <- RemainderPercentage / actualPlotCount

        heights <- c(PaddingHeightPercentage, rep(individualHeights, actualPlotCount), PaddingHeightPercentage)

        figX <- subplot(as.vector(plotX),
            margin = plotXMargin, nrows = length(plotX), shareX = FALSE, titleY = TRUE, titleX = TRUE,
            heights = heights,
            which_layout = 2
        ) %>%
            plotly::config(displayModeBar = FALSE)

        return(figX)
    })

    graphTitle <- c(
        "Countries, territories<br>and areas (CTAs)",
        "Bacteriologically confirmed<br>infections (BCIs)",
        "Median (IQR) BCIs with AST<br>per million population",
        "BCIs with AST per<br>million population<br>for each individual CTA"
    )

    figsPlots <- addTitles(figsPlots, graphTitle)
}

# Method to combine subplot
getSubplotsBySpecimen <- function(..., plotNrow = 2, print = FALSE, isPDF = FALSE, pdfAdditionalPadding = FALSE) {
    print <- ifelse(print, T, F)
    P_AXES_TITLE_FONTSIZE <- ifelse(print, 10, P_AXES_TITLE_FONTSIZE)
    height <- ifelse(isPDF, P_HEIGHT / 5, P_HEIGHT)
    height_padding <- ifelse(isPDF, 50, ((100 * 2) + 65))

    figsPlots <- lapply(list(...), function(plotX) {
        actualPlotCount <- (length(plotX) - 2)

        TotalHeight <- (height * actualPlotCount) + height_padding
        if (actualPlotCount == 1) {
            TotalHeight <- TotalHeight - 65
        }

        marginY <- ifelse(isPDF, 1.5, 15) / TotalHeight
        plotXMargin <- c(0.035, 0.035, marginY, marginY)

        PaddingHeightPercentage <- ifelse(isPDF, 0.1, 100 / TotalHeight)
        RemainderPercentage <- 1 - (PaddingHeightPercentage * 2)

        individualHeights <- RemainderPercentage / actualPlotCount

        heights <- c(PaddingHeightPercentage, rep(individualHeights, actualPlotCount), PaddingHeightPercentage)
        figX <- subplot(as.vector(plotX), margin = plotXMargin, nrows = length(plotX), shareX = FALSE, titleY = TRUE, heights = heights)

        if (isPDF) {
            plot_height <- case_when(
                actualPlotCount == 1 ~ 200,
                actualPlotCount == 2 ~ 350,
                TRUE ~ (actualPlotCount * 120) + 100
            )

            figX <- figX %>%
                layout(height = plot_height)
        }

        return(figX)
    })


    figsPlots[[length(figsPlots)]] <- figsPlots[[length(figsPlots)]]

    xValNumer <- ifelse(print, 1.35, 1.275)
    yvalYear <- ifelse(print, 0.9, 0.5)

    graphTitle <- c(
        "Countries, territories<br>and areas (CTAs)",
        "Bacteriologically confirmed<br>infections (BCIs)",
        "Median (IQR) BCIs with AST<br>per million population",
        "BCIs with AST per<br>million population<br>for each individual CTA"
    )

    if (!print) {
        figsPlots <- addTitles(figsPlots, graphTitle, plotNrow)
    } else {
        figsPlots <- figsPlots
    }

    figsPlots[[length(figsPlots)]] <- figsPlots[[length(figsPlots)]] %>%
        add_annotations(
            text = "Number",
            xref = "paper",
            yref = "paper",
            showarrow = FALSE,
            x = xValNumer,
            y = 0.5,
            width = 200,
            align = "center",
            xanchor = "center",
            textangle = 90,
            font = list(
                size = P_AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            )
        )

    fig <- subplot(as.vector(figsPlots),
        margin = c(0.035, 0.035, 0, 0), titleY = TRUE,
        widths = c(0.235, 0.265, 0.265, 0.235)
    ) %>%
        add_annotations(
            text = "Year",
            xref = "paper",
            yref = "y1 domain",
            showarrow = FALSE,
            width = 200,
            align = "center",
            xanchor = "center",
            x = 0.5,
            y = yvalYear,
            font = list(
                size = P_AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)


    if (print) {
        return(
            div(
                class = "plotSec", # page-break",
                div(
                    class = "plotTitle",
                    style = ifelse(pdfAdditionalPadding, "padding-bottom: 40px;", "margin-top: -15px;"),
                    div(
                        class = "column",
                        "Countries, territories and areas (CTAs)"
                    ),
                    div(
                        class = "column",
                        "Bacteriologically confirmed infections (BCIs)"
                    ),
                    div(
                        class = "column",
                        "Median (IQR) BCIs with AST per million population"
                    ),
                    div(
                        class = "column",
                        "BCIs with AST permillion population for each individual CTA"
                    )
                ),
                # if this is a download, we need to convert fig to an image
                div(
                    tags$img(style = "width: 100%;", src = gen_image_url(fig))
                )
            )
        )
    } else {
        fig <- fig %>%
            layout(
                showlegend = TRUE,
                legend = list(
                    tracegroupgap = 30
                )
            )
        return(fig)
    }
}


# Method to turn pathogen name into italic
setPathogenNameItalic <- function(pathogenName) {
    if (endsWith(pathogenName, "spp.")) {
        return(gsub("(.*) spp.$", "<i>\\1</i> spp.", pathogenName))
    }

    return(gsub("(.*)", "<i>\\1</i>", pathogenName))
}

setPathogenNameItalic_V <- Vectorize(setPathogenNameItalic)

# Method to calculate Max Bounds
getUpperBounds <- function(num, tick) {
    upperBounds <- ceiling(num / tick) * tick
    return(upperBounds)
}

getGraphtick <- function(num) {
    ntick <- case_when(
        (num <= 20) ~ 5,
        (num <= 60) ~ 10,
        (num <= 200) ~ 20,
        TRUE ~ 50
    )
    return(ntick)
}

# Method to get Grouping of Y
getNtick <- function(num) {
    ntick <- case_when(
        (num <= 100) ~ 50,
        (num <= 500) ~ 250,
        (num <= 1000) ~ 500,
        (num <= 10000) ~ 2500,
        (num <= 100000) ~ 25000,
        TRUE ~ 250000
    )
    return(ntick)
}

generateTSFootnoteItem <- function(year, footnote_titles) {
    relevant_fn <- footnote_titles %>% filter(YEAR == year)

    paste0(
        "<div class='footnotes-by-year'>",
        sprintf("<strong>%s</strong><br>", year),
        paste(relevant_fn$fnText, collapse = "<br>"),
        "</div>"
    )
}

getTimeSeriesFootnoteAnnotations <- function(footnoteDF) {
    footnoteItems <- lapply(
        sort(unique(footnoteDF$YEAR), decreasing = TRUE),
        generateTSFootnoteItem,
        footnoteDF
    )

    if (length(footnoteItems) <= 1) {
        footnoteText <- paste(footnoteItems, collapse = "<br>")
        return(footnoteText)
    }

    mid <- ceiling(length(footnoteItems) / 2)
    footnoteItems_left <- footnoteItems[1:mid]
    footnoteItems_right <- footnoteItems[(mid + 1):length(footnoteItems)]

    footnoteText <- paste0(
        "<div style='display: flex; justify-content: space-between;'>",
        "<div style='width: 48%;'>",
        paste(footnoteItems_left, collapse = "<br>"),
        "</div>",
        "<div style='width: 48%;'>",
        paste(footnoteItems_right, collapse = "<br>"),
        "</div>",
        "</div>"
    )

    return(footnoteText)
}


#' Formats footnotes into HTML
#'
#' @param footnoteDF Footnote dataframe
#' @param display_mode One of "OneColumn", "TwoColumns", or "OneLine".
#'
getFootnoteAnnotations <- function(footnoteDF, display_mode = "OneColumn") {
    if (display_mode == "OneLine") {
        footnoteText <- gsub(" ", "&nbsp;", footnoteDF$fnText) %>%
            paste0(collapse = "; ")
    } else if (display_mode == "TwoColumn" & nrow(footnoteDF) > 1) {
        text_list <- footnoteDF$fnText

        mid <- round(length(text_list) / 2)

        text_list_left <- text_list[1:ceiling(length(text_list) / 2)]
        text_list_right <- text_list[!(text_list %in% text_list_left)]

        footnoteText <- paste0(
            "<div style='display: flex; justify-content: space-between;'>",
            "<div style='width: 48%;'>",
            paste(text_list_left, collapse = "<br>"),
            "</div>",
            "<div style='width: 48%;'>",
            paste(text_list_right, collapse = "<br>"),
            "</div>",
            "</div>",
        )
    } else {
        footnoteText <- paste(footnoteDF$fnText, collapse = "<br>")
    }

    return(footnoteText)
}

amu_plot_layout <- function(
    id,
    title = NULL,
    subtitle = NULL,
    with_legend = FALSE,
    with_footnotes = FALSE,
    with_download_controls = TRUE,
    with_switch = TRUE,
    sort_options = NULL,
    padding_bottom = 0,
    info_button = NULL
) {
    ns <- NS(id)

    div(
        id = ns("wrapper"), style = sprintf("padding-bottom: %spx;", padding_bottom),
        div(class = "section-head-sub",
            if (is.null(title)) {
                uiOutput(ns("title"))
            } else {
                tags$span(title)
            }
        ),
        if (is.null(subtitle)) {
            uiOutput(ns("subtitle"))
        } else {
            tags$p(subtitle)
        },
        div(
            class = "d-flex flex-md-row gap-2 flex-column", style = "padding-bottom: 60px;",
            div(
                class = "col-10",
                plotlyOutput(ns("plot"), height = "100%")
            ),
            div(
                class = "col-md-2 d-flex flex-column gap-5 pt-3",
                if (with_download_controls) {
                    div(
                        class = "d-flex flex-column gap-2",
                        downloadLink(
                            ns("dl_img"),
                            class = "download-link",
                            label = tags$span(
                                tags$img(src = "img/icons/download.svg"),
                                tags$span(class = "download-text", "Download image")
                            )
                        ),
                        downloadLink(
                            ns("dl_data"),
                            class = "download-link",
                            label = tags$span(
                                tags$img(src = "img/icons/download.svg"),
                                tags$span(class = "download-text", "Download data")
                            )
                        )
                    )
                },
                if (with_switch) {
                    div(
                        class = "amu-relative-did-switch",
                        span(class = "switch-text on-label", "Relative use (%)"),
                        materialSwitch(ns("use_did")),
                        span(class = "switch-text off-label", "DID")
                    )
                },
                if (!is.null(sort_options)) {
                    selectInput(
                        ns("sort_select"), "Sort",
                        sort_options
                    )
                },
                if (!is.null(info_button)) {
                    info_button
                },
                if (with_legend) {
                    tagList(
                        hr(),
                        uiOutput(ns("legend"))
                    )
                }
            )
        ),
        if (with_footnotes) {
            uiOutput(ns("footnotes"))
        }
    )
}

#' This will eventually replace generate_amu_section_layout
#' Once the ui has been fully switched over to this function,
#' The previous function will be deleted, and this will be
#' renamed to generate_amu_section_layout.
NEW_generate_amu_section_layout <- function(
    id,
    title,
    summary = "",
    plot_section_ui = NULL,
    padding_bottom = 100,
    summary_padding_bottom = 0
) {
    ns <- NS(id)

    summary_style <- sprintf(
        "text-align: justify; padding-bottom: %spx;", summary_padding_bottom
    )

    div(
        id = ns("wrapper"), class = "map-container", style = sprintf("padding-bottom: %spx;", padding_bottom),
        div(class = "section-head", title),
        div(
            class = "d-flex flex-md-row flex-column", style = "padding-bottom: 60px;",
            div(
                class = "col-md-8", style = summary_style,
                summary
            )
        ),
        uiOutput(ns("filters_bar")),
        if (!is.null(plot_section_ui)) {
            plot_section_ui
        }
    )
}

generate_amu_section_layout <- function(id, title, summary = "", plot_ui = NULL, legend = NULL, footnotes = NULL,
                                        padding_bottom = 100, has_img_dl = TRUE, has_dat_dl = TRUE,
                                        summary_padding_bottom = 0, layout_type = 1, select_ns = "") {
    ns <- NS(id)

    # Generate download buttons for both dls if exist for layout
    if (has_img_dl) {
        dl_img <- ns("plot_amu_dl_img")
        img_dl <- downloadLink(dl_img,
            class = "download-link h-auto",
            label = tags$span(
                tags$img(src = "img/icons/download.svg"),
                tags$span(class = "download-text", "Download image")
            )
        )
    } else {
        img_dl <- div()
    }

    if (has_dat_dl) {
        dl_data <- ns("plot_amu_dl_data")
        dat_dl <- downloadLink(dl_data,
            class = "download-link h-auto",
            label = tags$span(
                tags$img(src = "img/icons/download.svg"),
                tags$span(class = "download-text", "Download data")
            )
        )
    } else {
        dat_dl <- div()
    }

    summary_style <- sprintf(
        "text-align: justify; padding-bottom: %spx;", summary_padding_bottom
    )
    
    has_downloads <- has_img_dl | has_dat_dl
    
    if (layout_type == 1) {
        download_style <- ifelse(has_downloads, "col-md-8", "col-md-12")
      
        div(
            id = ns("wrapper"), class = "map-container", style = sprintf("padding-bottom: %spx;", padding_bottom),
            div(class = "section-head", title),
            div(
                class = "d-flex flex-md-row flex-column", style = "padding-bottom: 60px;",
                div(
                    class = download_style, style = summary_style,
                    summary
                ),
                if (has_downloads) {
                    div(
                        class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0", style = download_style,
                        img_dl,
                        dat_dl
                    )
                } 
            ),
            uiOutput(ns("filters_bar")),
            if (!is.null(plot_ui)) {
                plot_ui
            }
        )
    } else {
        download_style <- ifelse(has_downloads, "", "width: 0%;")
        plot_class <- ifelse(layout_type == 2, "offset-lg-2 col-lg-8 col-md-10", "col-md-10")

        div(
            id = ns("wrapper"), class = "map-container", style = sprintf("padding-bottom: %spx;", padding_bottom),
            div(class = "section-head-sub", title),
            div(
                class = "d-flex flex-md-row flex-column", style = "padding-bottom: 60px;",
                div(
                    class = plot_class,
                    plot_ui
                ),
                div(
                    class = "col-md-2 d-flex flex-column gap-5 pt-3",
                    div(
                        class = "d-flex flex-column gap-2", style = download_style,
                        img_dl,
                        dat_dl,
                    ),
                    uiOutput(ns("filters_bar")),
                    if (!is.null(legend)) {
                        tagList(
                            hr(),
                            legend
                        )
                    }
                )
            ),
            if (!is.null(footnotes)) {
                footnotes
            }
        )
    }
}

generateAMCSectionLayout <- function(section_id, title, summary, dl_ns, plot_ui,
                                     padding_bottom = 100, has_img_dl = TRUE, has_dat_dl = TRUE,
                                     summary_padding_bottom = 0, select_ns = "") {
    # Generate ids for download buttons
    dl_img <- paste0(dl_ns, "_img")
    dl_data <- paste0(dl_ns, "_data")

    # Generate download buttons for both dls if exist for layout
    if (has_img_dl) {
        img_dl <- downloadLink(dl_img,
            class = "download-link",
            label = tags$span(
                tags$img(src = "img/icons/download.svg"),
                tags$span(class = "download-text", "Download image")
            )
        )
    } else {
        img_dl <- div()
    }

    if (has_dat_dl) {
        dat_dl <- downloadLink(dl_data,
            class = "download-link",
            label = tags$span(
                tags$img(src = "img/icons/download.svg"),
                tags$span(class = "download-text", "Download data")
            )
        )
    } else {
        dat_dl <- div()
    }

    summary_style <- sprintf(
        "text-align: justify; padding-bottom: %spx; %s", summary_padding_bottom,
        ifelse((has_img_dl | has_dat_dl), "", "width: 100%;")
    )

    download_style <- ifelse((has_img_dl | has_dat_dl), "", "width: 0%;")

    # Generate layout for section (handles different layout with side section)
    div(
        id = section_id, class = "map-container", style = sprintf("padding-bottom: %spx", padding_bottom),
        div(class = "section-head", title),
        div(
            class = "d-flex flex-md-row flex-column", style = "padding-bottom: 20px;",
            div(
                class = "col-md-8", style = summary_style,
                summary
            ),
            div(
                class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0", style = download_style,
                img_dl,
                dat_dl
            )
        ),
        plot_ui
    )

}

getWhoLegends <- function(dataDF) {
    dataDF$legend <- factor(dataDF$legend, levels = unique(dataDF$legend[order(dataDF$Bins8q)]))
    dataDF <- data.frame(iso3 = dataDF$iso3, var = dataDF$legend, bin = dataDF$Bins8q)

    tmp <- dataDF %>%
        distinct(var, bin) %>%
        arrange(bin)

    legendUIElements <- lapply(1:nrow(tmp), function(idx) {
        binIdx <- tmp$bin[idx]
        legendColor <- g_amr_whoColours[binIdx]


        tagList(
            span(
                class = "map-legend-box", style = paste0("background-color:", legendColor),
                if (idx != 1) {
                    tagList(
                        span(class = "map-legend-bar"),
                        span(
                            class = "map-legend-text",
                            tmp$var[idx]
                        )
                    )
                }
            )
        )
    })

    noDataLegend <- tagList(
        span(
            class = "map-legend-box", style = paste0("margin-left: 30px; background-color: #fff; box-shadow: 0 0 0 2px #09040d"),
            span(
                class = "map-legend-text-nodata",
                "No data"
            )
        )
    )

    notApplicableLegend <- tagList(
        span(
            class = "map-legend-box", style = paste0("margin-left: 30px; background-color: #BFBFBF; box-shadow: 0 0 0 2px #09040d"),
            span(
                class = "map-legend-text-na",
                "Not applicable"
            )
        )
    )

    legendUIElements <- append(legendUIElements, list(noDataLegend, notApplicableLegend))

    return(legendUIElements)
}

getBCIsPanelPlot <- function(ns, id) {
    panelCol1Id <- ns(paste0(id, "-col-1"))
    panelCol2Id <- ns(paste0(id, "-col-2"))
    panelCol3Id <- ns(paste0(id, "-col-3"))
    panelCol4Id <- ns(paste0(id, "-col-4"))

    div(
        class = "d-flex flex-wrap flex-md-row flex-column align-items-stretch", style = "position: relative; min-height: 400px;",
        div(
            class = "d-lg-block d-none xaxis-title-container",
            div(
                class = "xaxis-title",
                "Year"
            )
        ),
        div(
            class = "col-lg-3 col-md-6 col-12", style = "position: relative",
            div(
                class = "d-md-none yaxis-title-container", style = "right: -45px",
                tags$div(class = "yaxis-title", "Number")
            ),
            div(
                class = "plot-legends",
                div(
                    class = "single-plot-legend",
                    div(class = "strip strip-blue me-2"),
                    div("Reported BCIs")
                ),
                div(
                    class = "single-plot-legend",
                    div(class = "strip strip-orange me-2"),
                    div("Reported AST for \u226580% of BCIs")
                )
            ),
            plotlyOutput(panelCol1Id, height = "100%")
        ),
        div(
            class = "col-lg-3 col-md-6 col-12", style = "position: relative",
            div(
                class = "d-lg-none yaxis-title-container", style = "right: -33px",
                tags$div(class = "yaxis-title", "Number")
            ),
            div(
                class = "plot-legends",
                div(
                    class = "single-plot-legend",
                    div(class = "strip strip-blue me-2"),
                    div("Total")
                ),
                div(
                    class = "single-plot-legend",
                    div(class = "strip strip-orange me-2"),
                    div("With AST")
                )
            ),
            plotlyOutput(panelCol2Id, height = "100%")
        ),
        div(
            class = "col-lg-3 col-md-6 col-12", style = "position: relative;",
            div(
                class = "d-md-none yaxis-title-container", style = "right: -25px",
                tags$div(class = "yaxis-title", "Number")
            ),
            plotlyOutput(panelCol3Id, height = "100%")
        ),
        div(
            class = "col-lg-3 col-md-6 col-12", style = "position: relative;",
            div(
                class = "yaxis-title-container", style = "right: -25px",
                tags$div(class = "yaxis-title", "Number")
            ),
            plotlyOutput(panelCol4Id, height = "100%")
        )
    )
}

generateHorizontalLegends <- function(legendsCategory, title = "", legendWrap = FALSE, legendSplit = FALSE, extraClass = "", additionalTextStyle = "", icons = NULL, hasOutline = NULL, wrapperStyle = "", additionalElements = NULL) {
    legendsElement <- lapply(1:length(legendsCategory), function(legendIdx) {
        legendText <- as.character(legendsCategory[legendIdx])
        legendColor <- names(legendsCategory[legendIdx])

        spacing <- ""
        if (legendIdx != length(legendsCategory) || !is.null(additionalElements)) {
            spacing <- "me-5"
        }

        legendOutline <- ""
        if (!is.null(hasOutline)) {
            if (hasOutline[legendIdx]) {
                legendOutline <- "border: 1px solid #000;"
            }
        }

        span(
            class = paste("single-legend-container d-flex align-items-center", spacing),
            style = wrapperStyle,
            if (is.null(icons)) {
                span(class = "simple-legend-indicator", style = sprintf("background-color: %s; %s", legendColor, legendOutline))
            } else {
                leg_style <- ifelse(icons[legendIdx] %in% c("triangle", "x"), "", sprintf("background-color: %s;", legendColor))
                span(class = sprintf("simple-legend-indicator legend-%s", icons[legendIdx]), style = leg_style)
            },
            span(class = "simple-legend-text", style = additionalTextStyle, HTML(legendText))
        )
    })

    if (legendWrap) {
        wrapClass <- "legend-wrap"
    } else {
        wrapClass <- ""
    }



    if (legendSplit) {
        wrapClass <- paste0(wrapClass, " legend-split-wrap")
    }

    # tagList(
    div(
        class = "d-flex flex-column",
        if (title != "") {
            div(
                class = "legend-title fw-bold mb-1",
                title
            )
        },
        div(
            class = paste("d-flex flex-row flex-wrap", wrapClass, extraClass),
            legendsElement,
            if (!is.null(additionalElements)) additionalElements
        )
    )
    # )
}

data_dl_helper <- function(con, dat, filters = list(), fn_df = NULL, isTimeSeries = FALSE) {
    # Write to csv
    sink(con)
    cat("Filters\n")
    for (i in 1:length(filters)) {
        filterLabel <- paste(names(filters[i]), "filter: ")
        valueLabel <- filters[[i]]
        if (length(valueLabel) > 1) {
            valueLabel <- paste(valueLabel, collapse = " | ")
        }

        cat(paste0("\"", filterLabel, valueLabel, "\"\n"))
    }

    if (!is.null(fn_df) && length(fn_df$footnote > 0)) {
        cat("\nFootnotes\n")
        if (isTimeSeries) {
            for (year in sort(unique(fn_df$YEAR), decreasing = TRUE)) {
                cat(paste0("\nYear: ", year, "\n"))
                fnForYear <- fn_df %>%
                    filter(YEAR == year) %>%
                    select(footnote, note)
                write.table(fnForYear, row.names = FALSE, sep = ",")
            }
        } else {
            write.table(fn_df, row.names = FALSE, sep = ",")
        }
    }
    cat("\n\n")
    write.table(dat, row.names = FALSE, sep = ",")

    sink()
}
