# Code developed by Epi-interactive -----------------------------------------------------------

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

# ---------------------------------------------------------------------------------------------

ts_resistance_year_range <- 2018:2023


# XMART data retrieval / processing ---------------------------------------

xm_get_ts_resistance_antibiotics_data <- function(
    region,
    infsys,
    pathogen,
    antibiotic
) {
    ind_grp <- "AMR_RESISTANCE_ANTIBIOTIC_TIME"

    # columns to retrieve from the relay table
    columns <- c(
        "IND_CODE",
        "DIM_TIME",
        "DIM_GEO_CODE_ISO3",
        "DIM_GEO_CODE_M49",
        "VALUE_NUMERIC"
    )

    # filter values
    ind_grp_filter <- sprintf(
        "IND_GRP_CODE in ('%s')",
        paste(ind_grp, collapse = "','")
    )
    infsys_filter <- sprintf(
        "DIM_MEMBER_1_CODE in ('%s')",
        paste(infsys, collapse = "','")
    )
    pathogen_filter <- sprintf(
        "DIM_MEMBER_2_CODE in ('%s')",
        paste(pathogen, collapse = "','")
    )
    antibiotic_filter <- sprintf(
        "DIM_MEMBER_3_CODE in ('%s')",
        paste(antibiotic, collapse = "','")
    )
    years_filter <- sprintf(
        "DIM_TIME in ('%s')",
        paste(ts_resistance_year_range, collapse = "','")
    )

    filter <- paste(
        ind_grp_filter,
        infsys_filter,
        pathogen_filter,
        antibiotic_filter,
        years_filter,
        sep = " and "
    )

    # if the region is not '001' (global region) then get the country M49 codes and join them to the region level data
    # otherwise we will just not filter by M49 whatsoever
    if (region != g_globalRegionVal) {
        countries <- g_region_mapping |>
            filter(GROUP_CODE == region) |>
            pull(GEO_CODE_M49)

        regions <- c(region, countries)

        region_filter <- sprintf(
            "and DIM_GEO_CODE_M49 in ('%s')",
            paste(regions, sep = "','", collapse = "','")
        )
        filter <- paste(filter, region_filter, sep = " ")
    } else {
        region_excl_filter <- sprintf(
            "and DIM_GEO_CODE_M49 in ('%s') eq false",
            paste(g_glassRegions[g_glassRegions != region], collapse = "','")
        )
        filter <- paste(filter, region_excl_filter, sep = " ")
    }

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")
    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}

xm_process_ts_resistance_antibiotics_data <- function(xm_data, type = "CTA", year_range = ts_resistance_year_range) {
    xm_processed_data <- xm_data

    # if we are dealing with country level data, join on the country names
    if (type == "CTA") {
        country_mapping <- g_region_mapping |>
            dplyr::select(GEO_CODE_M49, GEO_NAME_SHORT) |>
            dplyr::mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

        xm_processed_data <- xm_processed_data |>
            dplyr::left_join(country_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49")) |>
            dplyr::rename(CountryTerritoryArea = GEO_NAME_SHORT)
    }

    mapping <- switch(type,
        "CTA" = list(
            "TotalSpecimenIsolates" = "RESISTANCE_ANTI_TIME_TOTALSPECIMENISOLATES",
            "InterpretableAST" = "RESISTANCE_ANTI_TIME_INTERPRETABLEAST",
            "Resistant" = "RESISTANCE_ANTI_TIME_RESISTANT",
            "PercentResistant" = "RESISTANCE_ANTI_TIME_PERCENTRESISTANT"
        ),
        "IQR" = list(
            "NumCTAs" = "RESISTANCE_ANTI_TIME_CTAS",
            "Min" = "RESISTANCE_ANTI_TIME_MIN",
            "Q1" = "RESISTANCE_ANTI_TIME_Q1",
            "Median" = "RESISTANCE_ANTI_TIME_MEDIAN",
            "Q3" = "RESISTANCE_ANTI_TIME_Q3",
            "Max" = "RESISTANCE_ANTI_TIME_MAX",
            "TotalBCIsWithAST" = "RESISTANCE_ANTI_TIME_TOTALBCLSWITHAST"
        )
    )

    # filter the data to keep only IND_CODE values that are in the mapping
    xm_processed_data <- xm_processed_data |>
        dplyr::filter(IND_CODE %in% mapping)

    # Early exit if no data was retrievable
    if (nrow(xm_processed_data) == 0) {
        message(sprintf("Missing data in process_ts_resistance_antibiotics_data: No data available for type: %s", type))
        return(xm_processed_data)
    }

    # pivot the data to have IND_CODE values as columns
    # also re-map the IND_code to the actual names
    xm_processed_data <- xm_processed_data |>
        as.data.table() |>
        dplyr::mutate(IND_CODE = sapply(IND_CODE, function(x) {
            names(mapping[mapping == x])
        }))

    if (type == "CTA") { # if we are dealing with country level data, pivot on the country names also
        xm_processed_data <- xm_processed_data |>
            dplyr::distinct() |>
            data.table::dcast(DIM_TIME + CountryTerritoryArea + DIM_GEO_CODE_ISO3 + DIM_GEO_CODE_M49 ~ IND_CODE,
                value.var = "VALUE_NUMERIC"
            )

        # keep only records which have an iso3 code for each year (2018 to 2022)
        xm_processed_data <- xm_processed_data |>
            dplyr::group_by(DIM_GEO_CODE_ISO3) |>
            dplyr::mutate(NumEntries = length(unique(DIM_TIME))) |>
            dplyr::filter(NumEntries == length(year_range)) |>
            dplyr::select(-NumEntries) |>
            dplyr::ungroup()
    } else {
        xm_processed_data <- xm_processed_data |>
            dplyr::distinct() |>
            data.table::dcast(DIM_TIME ~ IND_CODE, value.var = "VALUE_NUMERIC")
    }

    # Create group level data and rename
    xm_processed_data <- xm_processed_data |>
        as.data.frame() |>
        dplyr::mutate(YearsOfData = length(unique(DIM_TIME))) |>
        dplyr::rename(Year = DIM_TIME)


    return(xm_processed_data)
}


# data retrieval utility functions ------------------------------------------------------------


# Variant of the function that retrieves the data from the API, just to retrieve filtering values
xm_get_ts_resistance_antibiotics_choices <- function(region) {
    ind_grp <- "AMR_RESISTANCE_ANTIBIOTIC_TIME"

    # columns to retrieve from the relay table
    columns <- c("DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE")

    # filter values
    filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))

    # if the region is not '001' (global region) then filter the region and country codes
    if (region != g_globalRegionVal) {
        countries <- g_region_mapping |>
            filter(GROUP_CODE == region) |>
            pull(GEO_CODE_M49)

        regions <- c(region, countries)

        region_filter <- sprintf("and DIM_GEO_CODE_M49 in ('%s')", paste(regions, collapse = "','"))
        filter <- paste(filter, region_filter, sep = " ")
    }

    # construct the API query URL
    url <- XMART_REMOTE_URL(
        filters = filter, columns = columns,
        format = "csv"
    )

    # url <- "https://xmart-api-public-uat.who.int/GLASS/RELAY_GLASS_AMR?&$apply=filter=IND_GRP_CODE%20in%20(%27AMR_RESISTANCE_ANTIBIOTIC_TIME%27)/groupby((DIM_MEMBER_1_CODE,DIM_MEMBER_2_CODE,DIM_MEMBER_3_CODE))/$format=csv"

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url) |>
        dplyr::select(
            "InfSys" = DIM_MEMBER_1_CODE,
            "Pathogen" = DIM_MEMBER_2_CODE,
            "Antibiotic" = DIM_MEMBER_3_CODE
        ) |>
        dplyr::distinct()

    return(xm_data)
}


# ---------------------------------------------------------------------------------------------





addTSResistanceAntiColumnTitle <- function(qPlot, title, download = FALSE, print = FALSE, isPDF = FALSE) {
    AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    if (print) {
        AXES_TITLE_FONTSIZE <- 12
    }

    y_loc <- ifelse(isPDF, 1.05, 1.1)

    qPlot <- qPlot %>% add_annotations(
        text = sprintf("%s", title),
        xref = "paper",
        yref = "paper",
        y = y_loc,
        x = 0.5,
        width = 295,
        align = "center",
        xanchor = "center",
        yanchor = "bottom",
        showarrow = FALSE,
        font = list(
            size = AXES_TITLE_FONTSIZE,
            family = P_FONT_FAMILY
        )
    )
}

# Method to generate left part of plot that includes Antibiotic used, Country Reported and BCIs (Sum of InterpretableAST Across Years)
getAnnotationPlot <- function(CTAVal, BCIVal, totalPlotCount) {
    plot_ly(
        type = "scatter",
        mode = "lines",
        height = 215 * totalPlotCount + 64
    ) %>%
        layout(
            shapes = list(
                list(
                    x0 = 0,
                    x1 = 1,
                    y0 = 0,
                    y1 = 1,
                    xref = "paper",
                    yref = "paper",
                    fillcolor = g_secondaryColour,
                    line = list(
                        color = "transparent"
                    )
                )
            ),
            yanchor = "bottom",
            autosize = TRUE,
            xaxis = list(
                visible = FALSE,
                range = c(0, 100)
            ),
            yaxis = list(
                visible = FALSE,
                range = c(0, 100),
                title = NULL,
                showticklabels = FALSE
            ),
            margin = list(
                pad = 0,
                l = 0
            )
        ) %>%
        add_annotations(
            text = sprintf("CTAs: %s<br>BCIs: %s", trimws(CTAVal), ifelse(nchar(BCIVal) > 4, format(BCIVal, big.mark = " "), BCIVal)),
            showarrow = FALSE,
            yref = "paper",
            xref = "paper",
            x = 0.5,
            y = 0.5,
            align = "left",
            font = list(
                size = P_AXES_TITLE_FONTSIZE,
                family = P_FONT_FAMILY
            ),
            xanchor = "center",
            yanchor = "middle"
        )
}

# Method to generate CTAResist Plot
getCTAResistPercentagePlot <- function(df, download = FALSE, print = FALSE, qYear = ts_resistance_year_range, isPDF = FALSE) {
    minXBounds <- min(qYear) - 0.05
    maxXBounds <- max(qYear) + 0.05

    TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)

    plotHeight <- 400
    if (print) {
        TICK_FONTSIZE <- 10
        plotHeight <- 300
    }

    if (download) {
        AXES_TITLE_FONTSIZE <- P_DL_AXES_TITLE_FONTSIZE
    } else if (print) {
        AXES_TITLE_FONTSIZE <- 10
    } else {
        AXES_TITLE_FONTSIZE <- P_AXES_TITLE_FONTSIZE
    }

    if (isPDF) {
        plotHeight <- 200
    }

    fixedRange <- ifelse(print, T, F)
    plot <- plot_ly(df,
        x = ~Year,
        y = ~PercentResistant,
        type = "scatter",
        mode = "lines",
        height = plotHeight,
        color = ~CountryTerritoryArea,
        colors = "#6BAFE3",
        showlegend = FALSE,
        line = list(width = 2),
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hoverinfo = "text",
        hovertext = ~ sprintf(
            "%s: %.1f%% (%s/%s)",
            CountryTerritoryArea, PercentResistant, Resistant, InterpretableAST
        )
    ) %>%
        layout(
            clickmode = "none",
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
                tickvals = seq(min(qYear), max(qYear), by = 1),
                tickmode = "array",
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                title = list(
                    text = "Year",
                    font = list(
                        size = AXES_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    standoff = 20
                ),
                tickangle = -90,
                fixedrange = TRUE
            ),
            yaxis = list(
                title = list(
                    text = "Percentage (%)",
                    font = list(
                        size = AXES_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    )
                ),
                range = c(0, 105),
                tickvals = seq(0, 100, by = 20),
                tickmode = "array",
                ticksuffix = "",
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = fixedRange
            )
        )

    if (download) {
        plot <- addTSResistanceAntiColumnTitle(plot, title = "Countries, territories and areas (CTAs)", download = download, isPDF = isPDF)
    } else if (print) {
        plot <- addTSResistanceAntiColumnTitle(plot, title = "Countries, territories and areas (CTAs)", print = print, isPDF = isPDF)
    } else {
        plot
    }

    return(plot)
}

getIQRResistPlot <- function(df, download = FALSE, print = FALSE, isPDF = FALSE) {
    # Get interquartile Plot

    iqrPlot <- createInterquartileLinePlot(df,
        xAxis = df$Year,
        minYBounds = 0,
        maxYBounds = 100,
        showXTitle = TRUE,
        showXLabel = TRUE,
        offsetX = 0.05,
        ticksuffix = "",
        tickSide = "left",
        plotTitle = "",
        yAxisTitle = "Percentage (%)",
        isPercentileData = TRUE,
        download = download,
        print = print,
        isPDF = isPDF
    )

    if (download) {
        iqrPlot <- addTSResistanceAntiColumnTitle(iqrPlot, title = "Median (IQR)", download = download, isPDF = isPDF)
    } else if (print) {
        iqrPlot <- addTSResistanceAntiColumnTitle(iqrPlot, title = "Median (IQR)", print = print, isPDF = isPDF)
    } else {
        iqrPlot
    }
    return(iqrPlot)
}


# Other utilities -----------------------------------------------------------------------------


js_func_cta_resist_percentage_plot <- "function() {
const plotlyId = document.getElementById('ts-resistance-antibiotics-plotly-container').getElementsByClassName('plotly')[0].getAttribute('id')
                                const rmHover = null

                                const plotlyChart = document.getElementById(plotlyId)

                                plotlyChart.on('plotly_hover', function(data) {
availablePoints = data.points[0].data.x
                                    closestX = Math.round(data.xvals)

                                    closestIdx = availablePoints.indexOf(closestX)
                                    if (closestIdx < 0) {
closestIdx = 0
                                    }

                                    curveNumber = 0
                                    minRange = 100
                                    for (i = 0
 i < data.points.length
 i++) {
currentRange = Math.abs(data.points[i].data.y[closestIdx] - data.yvals)
                                        if (currentRange < minRange) {
curveNumber = data.points[i].curveNumber
                                            minRange = currentRange
                                        }
                                    }

                                    Plotly.Fx.hover(plotlyId, [{
curveNumber:curveNumber, pointNumber:closestIdx
}])

                                })

                            }"
