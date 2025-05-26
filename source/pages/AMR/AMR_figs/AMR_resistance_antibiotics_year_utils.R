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


# XMART data retrieval / processing -----------------------------------------------------------


xm_get_resistance_antibiotics_year_data <- function(year, region, infsys, pathogen) {
    ind_grp <- "AMR_RESISTANCE_ANTIBIOTIC_BOX"

    columns <- c(
        "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49",
        "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE",
        "IND_CODE", "VALUE_NUMERIC", "VALUE_LABEL"
    )

    # filter values
    filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))

    # if the region is '001' (global region) then filter out other region grouped data
    if (region == g_globalRegionVal) {
        excl_region_filter <- sprintf(
            "DIM_GEO_CODE_M49 in ('%s') eq false",
            paste(g_glassRegions[g_glassRegions != region], collapse = "','")
        )

        filter <- paste(filter, excl_region_filter, sep = " and ")
    } else {
        # must be some other region like African, Eastern med
        # retrieve whatever countries belong in that region and create a filter for these
        countries <- g_region_mapping |>
            filter(GROUP_CODE == region) |>
            pull(GEO_CODE_M49)

        regions <- c(region, countries)

        region_filter <- sprintf("DIM_GEO_CODE_M49 in ('%s')", paste(regions, collapse = "','"))
        filter <- paste(filter, region_filter, sep = " and ")
    }

    year_filter <- sprintf("DIM_TIME eq '%s'", year)
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    pathogen_filter <- sprintf("DIM_MEMBER_2_CODE eq '%s'", pathogen)

    filter <- paste(filter, year_filter, infsys_filter, pathogen_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    unique(xm_data$IND_CODE)
    xm_data
}


xm_process_resistance_antibiotics_year_data <- function(xm_data, grouping = "region") {
    xm_processed_data <- xm_data |>
        as.data.table() |>
        dplyr::distinct() |>
        data.table::dcast(
            DIM_GEO_CODE_ISO3 + DIM_GEO_CODE_M49 + DIM_MEMBER_2_CODE + DIM_MEMBER_3_CODE + VALUE_LABEL ~ IND_CODE,
            value.var = "VALUE_NUMERIC"
        ) |>
        as.data.frame()

    if (grouping == "region") {
        xm_processed_data <- xm_processed_data |>
            dplyr::filter(VALUE_LABEL != "ALL") |>
            dplyr::filter(DIM_GEO_CODE_M49 %in% as.numeric(g_glassRegions))
    } else if (grouping == "country") {
        region_mapping <- g_region_mapping |>
            mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

        # Join with the region mapping data by m49
        xm_processed_data <- xm_processed_data |>
            dplyr::filter(!DIM_GEO_CODE_M49 %in% as.numeric(g_glassRegions)) |>
            dplyr::left_join(region_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49")) |>
            dplyr::rename(CountryTerritoryArea = GEO_NAME_SHORT)
    }

    xm_processed_data <- xm_processed_data |>
        dplyr::rename("PathogenName" = "DIM_MEMBER_2_CODE", "AntibioticName" = "DIM_MEMBER_3_CODE")

    return(xm_processed_data)
}


# Data retrieval utility functions ------------------------------------------------------------

# KOR;IDN;BGD;MDV;MMR;BTN;NPL;MNP;PRK;LKA;TLS;THA
format_resistance_antibiotics_year_region_data <- function(xm_processed_data, type = "BCI") {
    if (type == "BCI") {
        formatted_data <- xm_processed_data |>
            dplyr::select("PathogenName", "AntibioticName",
                "CTA_Total" = "RESISTANCE_ANTI_BOX_CTAS", "BCI_Total" = "RESISTANCE_ANTI_BOX_TOTALBCISWITHAST",
                "Min" = "RESISTANCE_ANTI_BOX_MIN", "Q1" = "RESISTANCE_ANTI_BOX_Q1",
                "Median" = "RESISTANCE_ANTI_BOX_MEDIAN", "Q3" = "RESISTANCE_ANTI_BOX_Q3",
                "Max" = "RESISTANCE_ANTI_BOX_MAX"
            )
    } else if (type == "AST") {
        formatted_data <- xm_processed_data |>
            dplyr::select(dplyr::any_of(c("PathogenName", "AntibioticName",
                "CTA_Total" = "RESISTANCE_ANTI_BOX_CTAS_ABOVE75PERC",
                "BCI_Total" = "RESISTANCE_ANTI_BOX_TOTALBCISWITHAST_ABOVE75PERC",
                "Min" = "RESISTANCE_ANTI_BOX_MIN_ABOVE75PERC",
                "Q1" = "RESISTANCE_ANTI_BOX_Q1_ABOVE75PERC",
                "Median" = "RESISTANCE_ANTI_BOX_MEDIAN_ABOVE75PERC",
                "Q3" = "RESISTANCE_ANTI_BOX_Q3_ABOVE75PERC",
                "Max" = "RESISTANCE_ANTI_BOX_MAX_ABOVE75PERC"
            )))
    }

    return(formatted_data)
}


format_resistance_antibiotics_year_country_data <- function(xm_processed_data, type = "BCI") {
    # For BCI (lhs) chart we show ALL countries that have BCI data
    if (type == "BCI") {
        iso_keep <- xm_processed_data |>
            dplyr::pull(DIM_GEO_CODE_ISO3) |>
            unique()
    }
    # For AST (rhs) chart we show only countries that have VALUE_LABEL == "Yes"
    else if (type == "AST") {
        iso_keep <- xm_processed_data |>
            dplyr::filter(VALUE_LABEL == "Yes") |>
            dplyr::pull(DIM_GEO_CODE_ISO3) |>
            unique()
    }

    formatted_data <- xm_processed_data |>
        dplyr::filter(DIM_GEO_CODE_ISO3 %in% iso_keep) |>
        dplyr::filter(VALUE_LABEL == "") |>
        dplyr::select("CountryTerritoryArea",
            "PathogenName", "AntibioticName",
            "ResistancePercentage" = "RESISTANCE_ANTI_BOX_PERCENTRESISTANT",
            "Resistant" = "RESISTANCE_ANTI_BOX_RESISTANT",
            "InterpretableAST" = "RESISTANCE_ANTI_BOX_INTERPRETABLEAST"
        )

    return(formatted_data)
}

format_resistance_antibiotics_year_country_dl_data <- function(xm_processed_data) {
    iso_keep <- xm_processed_data |>
        dplyr::filter(VALUE_LABEL != "") |>
        dplyr::pull(DIM_GEO_CODE_ISO3) |>
        unique()

    formatted_data <- xm_processed_data |>
        dplyr::filter(DIM_GEO_CODE_ISO3 %in% iso_keep) |>
        dplyr::filter(VALUE_LABEL == "")

    # Join in WHO Regions for each country
    region_mapping <- g_region_mapping |>
        dplyr::select(GEO_CODE_M49, GROUP_CODE) |>
        dplyr::mutate(GEO_CODE_M49 = as.numeric(GEO_CODE_M49)) |>
        dplyr::mutate(WHORegionName = sapply(GROUP_CODE, function(x) names(g_glassRegions)[g_glassRegions == x]))

    formatted_data <- formatted_data |>
        dplyr::left_join(region_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49"))

    formatted_data <- formatted_data |>
        dplyr::select(PathogenName, AntibioticName,
            Iso3 = DIM_GEO_CODE_ISO3,
            CountryTerritoryArea = "CountryTerritoryArea",
            WHORegionName = "WHORegionName",
            InterpretableAST = "RESISTANCE_ANTI_BOX_INTERPRETABLEAST",
            Resistant = "RESISTANCE_ANTI_BOX_RESISTANT",
            ResistancePercentage = "RESISTANCE_ANTI_BOX_PERCENTRESISTANT"
        )

    return(formatted_data)
}




xm_get_resistance_antibiotics_choices <- function(year, region, infsys) {
    ind_grp <- "AMR_RESISTANCE_ANTIBIOTIC_BOX"

    # columns to retrieve from the relay table
    columns <- c("DIM_MEMBER_2_CODE")

    # filter values
    filter <- sprintf("DIM_TIME in ('%s')", paste(year, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    filter <- paste(filter, infsys_filter, sep = " and ")

    # if the region is '001' (global region) then filter out other region grouped data
    if (region == g_globalRegionVal) {
        excl_region_filter <- sprintf(
            "DIM_GEO_CODE_M49 in ('%s') eq false",
            paste(g_glassRegions[g_glassRegions != region], collapse = "','")
        )

        filter <- paste(filter, excl_region_filter, sep = " and ")
    } else {
        # must be some other region like African, Eastern med
        # retrieve whatever countries belong in that region and create a filter for these
        countries <- g_region_mapping |>
            filter(GROUP_CODE == region) |>
            pull(GEO_CODE_M49)

        regions <- c(region, countries)

        region_filter <- sprintf("DIM_GEO_CODE_M49 in ('%s')", paste(regions, collapse = "','"))
        filter <- paste(filter, region_filter, sep = " and ")
    }

    # construct the API query URL
    url <- XMART_REMOTE_URL(
        filters = filter, columns = columns,
        format = "csv"
    )

    # Get the data from the API
    choices <- xm_retrieve_data_from_URL(url) |>
        dplyr::select("Pathogen" = DIM_MEMBER_2_CODE) |>
        dplyr::pull("Pathogen") |>
        unique()

    return(choices)
}

# ---------------------------------------------------------------------------------------------


P_INDIVIDUAL_PLOT_HEIGHT <- 150

addResistanceAntibioticsColumnTitle <- function(qPlot, title, download = FALSE, print = FALSE, isPDF = FALSE) {
    yval <- ifelse(print, 1.55, 1.2)

    GRAPH_TITLE_FONTSIZE <- case_when(
        isPDF ~ P_PDF_TICK_XAXIS_SMALL - 1,
        download ~ P_DL_GRAPH_TITLE_FONTSIZE,
        print ~ 14,
        TRUE ~ P_GRAPH_TITLE_FONTSIZE
    )

    qPlot <- qPlot %>% add_annotations(
        text = sprintf("%s", title),
        xref = "paper",
        yref = "paper",
        y = yval,
        x = 0.5,
        width = 315,
        align = "center",
        xanchor = "center",
        yanchor = "bottom",
        showarrow = FALSE,
        font = list(
            size = GRAPH_TITLE_FONTSIZE,
            family = P_FONT_FAMILY
        )
    )
}

addTitle <- function(qPlot, title, download = FALSE, print = FALSE, isPDF = FALSE) {
    yval <- ifelse(print, 1.1, 1.2)
    xval <- ifelse(print, 0.35, -0.225)
    widthVal <- ifelse(print, 265, 255)

    GRAPH_TITLE_FONTSIZE <- case_when(
        isPDF ~ P_PDF_AMC_PLOT_TITLE_SIZE,
        download ~ P_DL_GRAPH_TITLE_FONTSIZE,
        print ~ 14,
        TRUE ~ P_GRAPH_TITLE_FONTSIZE
    )

    qPlot <- qPlot %>% add_annotations(
        text = sprintf("%s", title),
        xref = "paper",
        yref = "paper",
        y = yval,
        x = xval,
        width = widthVal,
        align = "left",
        xanchor = "center",
        yanchor = "bottom",
        showarrow = FALSE,
        font = list(
            size = GRAPH_TITLE_FONTSIZE,
            family = P_FONT_FAMILY
        )
    )
}

addXaxisTitle <- function(qPlot, title, download = FALSE, print = FALSE, isPDF = FALSE) {
    AXES_TITLE_FONTSIZE <- case_when(
        isPDF ~ P_PDF_AMC_PLOT_TITLE_SIZE,
        download ~ P_DL_AXES_TITLE_FONTSIZE,
        print ~ 14,
        TRUE ~ P_AXES_TITLE_FONTSIZE
    )

    y_loc <- ifelse(isPDF, -1, -0.75)

    qPlot <- qPlot %>% add_annotations(
        text = sprintf("%s", title),
        xref = "paper",
        yref = "paper",
        y = y_loc,
        x = 0.5,
        width = 250,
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


getCTAWithASTGraph <- function(region_data, country_data, totalPlotCount, showXTick = FALSE, yAxisLabel = NULL, firstPanel = FALSE, lastPanel = FALSE, panelTitle = "", panelSubtitle = "", firstRow = FALSE, showXTitle = FALSE, download = FALSE, print = FALSE, isPDF = FALSE) {
    region_data <- region_data |>
        format_resistance_antibiotics_year_region_data(type = "BCI")

    country_data <- country_data |>
        format_resistance_antibiotics_year_country_data(type = "BCI")


    # Generate right side label
    cta <- region_data$CTA_Total
    bci <- region_data$BCI_Total
    bci <- ifelse(nchar(bci) > 4, format(bci, big.mark = " "), bci)
    countsLabel <- paste0("CTAs: ", cta, "<br>BCIs: ", bci)

    if (is.null(yAxisLabel)) {
        yTickLabel <- gsub(" / ", " /<br>", region_data$AntibioticName[1])
        yTickLabel <- gsub("and ", "and<br>", yTickLabel)
    } else {
        yTickLabel <- yAxisLabel
    }

    if (all(bci == 0)) {
        # if the Y tick label cannot be retrieved, set it to the panel title
        yTickLabel <- ifelse(is.na(yTickLabel), panelSubtitle, yTickLabel)
        fig <- createNotAvailablePlot(yTickLabel = yTickLabel, showXTicklabels = showXTick, hasSmallOffset = TRUE, print = print, isPDF = isPDF)
    } else {
        TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
        AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
        xshift <- ifelse(print, 5, 10)
        fixedRange <- ifelse(print, T, F)

        if (print) {
            TICK_FONTSIZE <- 14
            AXES_TITLE_FONTSIZE <- 14
        }

        marker_list <- list(
            color = g_primaryColour
        )

        plot_height <- P_INDIVIDUAL_PLOT_HEIGHT * (totalPlotCount + 2) + 64
        line_width <- NULL

        if (isPDF) {
            TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
            AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
            marker_list <- list(
                color = g_primaryColour,
                size = 2,
                line = list(width = 1)
            )
            plot_height <- min(plot_height / 2, 900)
            line_width <- 1
        }

        # Generate graph
        fig <- plot_ly(
            # Generate data points displayed above plot
            data = country_data,
            x = country_data$ResistancePercentage,
            type = "box",
            name = yTickLabel,
            yaxis = "y1",
            boxpoints = "all",
            color = I("transparent"), fillcolor = "transparent",
            marker = marker_list,
            jitter = 0.3, pointpos = 1.8,
            quartilemethod = "inclusive",
            height = plot_height,
            line = list(width = line_width),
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
                CountryTerritoryArea, ResistancePercentage,
                formatBigNumber_V(Resistant), formatBigNumber_V(InterpretableAST)
            )
        ) %>%
            add_boxplot(
                # Boxplot
                x = country_data$ResistancePercentage, type = "box",
                yaxis = "y1",
                name = yTickLabel,
                boxpoints = FALSE,
                color = I(g_primaryColour), fillcolor = "#C9DEF3"
            ) %>%
            add_trace(
                y = yTickLabel,
                x = region_data$Max,
                name = yTickLabel,
                opacity = 0,
                type = "bar",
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
                    "<b>%s</b><br>Median (IQR) %%: %.1f (%.1f, %.1f)<br>Min-Max (%%): %.1f - %.1f",
                    yTickLabel, region_data$Median,
                    region_data$Q1, region_data$Q3, region_data$Min, region_data$Max
                )
            ) %>%
            layout(
                hovermode = "closest",
                font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE),
                xaxis = list(
                    zeroline = FALSE,
                    showticklabels = showXTick,
                    range = c(-5, 105),
                    tickvals = seq(0, 100, by = 20),
                    tickmode = "array",
                    tickfont = list(
                        size = TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    fixedrange = fixedRange
                ),
                yaxis = list(
                    tickfont = list(
                        size = TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    tickvals = yTickLabel,
                    fixedrange = TRUE
                ),
                showlegend = FALSE,
                plot_bgcolor = "rgba(0,0,0,0)",
                # Padding to assure space for text
                margin = list(l = 120, r = 150, pad = 25),
                shapes = list(
                    list(
                        # Custom sized background
                        type = rect,
                        yref = "paper",
                        x0 = -1,
                        x1 = 101,
                        y0 = 0,
                        y1 = 1,
                        fillcolor = ifelse(isPDF, "rgba(0, 0, 0, 0)", g_quaternaryColour),
                        line = list(
                            color = "transparent"
                        ),
                        layer = "below"
                    )
                )
            ) %>%
            add_annotations(
                # Right side text
                x = 100,
                y = yTickLabel,
                text = countsLabel,
                xref = "x",
                yref = "y",
                xanchor = "left",
                yanchor = "middle",
                showarrow = FALSE,
                xshift = xshift,
                align = "left",
                font = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )
    }

    if (firstPanel) {
        fig <- addResistanceAntibioticsColumnTitle(fig, title = "Countries, territories and areas<br>with \u2265 10 BCIs with AST", download = download, print = print, isPDF = isPDF)
    }
    if (firstRow) {
        fig <- fig %>% addTitle(title = panelTitle, download = download, print = print, isPDF = isPDF)
    }



    if (lastPanel && showXTitle) {
        fig <- addXaxisTitle(fig, title = "Percentage (%)", download = download, print = print, isPDF = isPDF)
    }

    return(fig)
}

getPopulationPercentileGraph <- function(region_data, country_data, above_threshold = TRUE, totalPlotCount, showXTick = FALSE, yAxisLabel, firstPanel = FALSE,
                                         lastPanel = FALSE, totalPlotsInPanel = 1, showXTitle = TRUE, download = FALSE, print = FALSE, isPDF = FALSE) {
    region_data <- region_data |>
        format_resistance_antibiotics_year_region_data(type = "AST")

    country_data <- country_data |>
        format_resistance_antibiotics_year_country_data(type = "AST")

    missing_data_check <- nrow(region_data) == 0 || nrow(country_data) == 0

    # patch to prevent mis-matched region and country data from displaying
    if (nrow(region_data) != 0) {
        num_ctas <- region_data$CTA_Total
        if (is.null(num_ctas) || is.na(num_ctas)) {
            mismatch_data_check <- TRUE
        } else {
            mismatch_data_check <- num_ctas != nrow(country_data)
        }
    } else {
        mismatch_data_check <- FALSE
    }

    # Only attempts to get percentile if there would be enough data
    if (!above_threshold || missing_data_check || mismatch_data_check) {
        # Displays not available if not enough datapoints
        fig <- createNotAvailablePlot(showXTicklabels = showXTick, hasSmallOffset = TRUE, print = print, isPDF = isPDF)
        cfig <- createNotAvailablePlot(showXTicklabels = showXTick, hasSmallOffset = TRUE, isPDF = isPDF)
    } else {
        TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
        AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
        xshift <- ifelse(print, 5, 10)

        if (print) {
            TICK_FONTSIZE <- 14
            AXES_TITLE_FONTSIZE <- 14
        }

        marker_list <- list(
            color = g_primaryColour
        )

        line_width <- NULL

        if (isPDF) {
            TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
            AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
            marker_list <- list(
                color = g_primaryColour,
                size = 2,
                line = list(width = 1)
            )
            line_width <- 1
        }

        fixedRange <- ifelse(print, T, F)

        # Generate right side label
        cta <- region_data$CTA_Total
        bci <- region_data$BCI_Total

        bci <- ifelse(nchar(bci) > 4, format(bci, big.mark = " "), bci)
        countsLabel <- paste0("CTAs: ", cta, "<br>BCIs: ", bci)


        fig <- plot_ly(
            data = country_data,
            # Generate data points displayed above plot
            x = country_data$ResistancePercentage, type = "box",
            yaxis = "y1", name = yAxisLabel,
            boxpoints = "all",
            color = I("transparent"), fillcolor = "transparent",
            quartilemethod = "inclusive",
            marker = marker_list,
            jitter = 0.3, pointpos = 1.8,
            line = list(width = line_width),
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
                CountryTerritoryArea, ResistancePercentage, formatBigNumber_V(Resistant), formatBigNumber_V(InterpretableAST)
            )
        ) %>%
            add_boxplot(
                # Boxplot
                x = country_data$ResistancePercentage, type = "box",
                yaxis = "y1", name = yAxisLabel,
                boxpoints = FALSE,
                color = I(g_primaryColour), fillcolor = "#C9DEF3"
            ) %>%
            add_trace(
                y = yAxisLabel,
                x = region_data$Max,
                name = yAxisLabel,
                opacity = 0,
                type = "bar",
                hoverlabel = list(
                    bgcolor = "white",
                    color = "black",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = TICK_FONTSIZE - 2
                    ),
                    align = "left"
                ),
                hoverinfo = "text", #
                hovertext = ~ sprintf(
                    "<b>%s</b><br><br>Median (IQR) %%: %.1f (%.1f, %.1f)<br>Min-Max (%%): %.1f - %.1f",
                    yAxisLabel, region_data$Median,
                    region_data$Q1, region_data$Q3, region_data$Min, region_data$Max
                )
            ) %>%
            layout(
                font = list(family = "Source Sans Pro", size = 16),
                xaxis = list(
                    zeroline = FALSE,
                    showticklabels = showXTick,
                    range = c(-5, 105),
                    tickvals = seq(0, 100, by = 20),
                    tickmode = "array",
                    tickfont = list(
                        size = TICK_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    fixedrange = fixedRange
                ),
                yaxis = list(
                    visible = FALSE,
                    fixedrange = TRUE
                ),
                showlegend = FALSE,
                yaxis2 = list(
                    side = "right"
                ),
                plot_bgcolor = "rgba(0,0,0,0)",
                # Padding to assure space for text
                margin = list(l = 120, r = 150, pad = 5),
                shapes = list(
                    list(
                        # Custom sized background
                        type = rect,
                        yref = "paper",
                        x0 = -1,
                        x1 = 101,
                        y0 = 0,
                        y1 = 1,
                        fillcolor = ifelse(isPDF, "rgba(0, 0, 0, 0)", g_quaternaryColour),
                        line = list(
                            color = "transparent"
                        ),
                        layer = "below"
                    )
                )
            ) %>%
            add_annotations(
                # Right side text
                x = 100,
                y = yAxisLabel,
                text = countsLabel,
                xref = "x",
                yref = "y",
                xanchor = "left",
                yanchor = "middle",
                showarrow = FALSE,
                xshift = xshift,
                align = "left",
                font = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )
    }

    if (lastPanel && showXTitle) {
        fig <- addXaxisTitle(fig,
            title = "Percentage (%)",
            download = download, print = print, isPDF = isPDF
        )
    }

    if (firstPanel) {
        fig <- addResistanceAntibioticsColumnTitle(fig,
            title = "Countries, territories and areas (CTAs)<br>where BCIs with AST per million<br>population is above the 75th percentile",
            download = download, print = print, isPDF = isPDF
        )
    }

    return(fig)
}

resultPanel <- function(panelPlotCTAs, panelPlotPopulation, download = FALSE, dlTitle = "", file = NULL, filters = list(), plotCount = 0, print = FALSE) {
    if (print) {
        panelPlot <- subplot(panelPlotCTAs, panelPlotPopulation, margin = c(0.1, 0.1, 0, 0)) %>%
            layout(
                margin = list(t = 0, r = 100, l = 50, b = 0),
                showlegend = FALSE
            ) %>%
            plotly::config(displayModeBar = FALSE)
    } else {
        panelPlot <- subplot(panelPlotCTAs, panelPlotPopulation, margin = c(0.05, 0.05, 0, 0)) %>%
            layout(
                margin = list(t = 0, r = 120, l = 300),
                showlegend = FALSE
            ) %>%
            plotly::config(displayModeBar = FALSE)
    }


    if (download) {
        plotDLHeight <- ifelse(plotCount > 3, P_INDIVIDUAL_PLOT_HEIGHT * (plotCount + 2) + 64, P_INDIVIDUAL_PLOT_HEIGHT + (150 * 2) + 64)
        g_getImageDownloader(panelPlot, file, plotTitle = dlTitle, filters = filters, height = plotDLHeight, width = 1280)
    } else {
        return(panelPlot)
    }
}

getPanel <- function(region_data, country_data, specimen, pathogenName, antibioticsName = c(""), download = FALSE, file = NULL, filters = list(), dlTitle = "", print = FALSE, isPDF = FALSE) {
    plotsCTAs <- list()
    plotsPopulation <- list()

    resultDFList <- list()
    resistAvailable <- c()

    # Performing first loop, to get the valid data by only removing the queries that returns 0 row so it wont show on panel
    # This is so we can get the accurate length that should then be used to determine the plot height calculation
    for (cAntibioticName in antibioticsName) {
        current_ab_region_data <- region_data %>% filter(AntibioticName == cAntibioticName)
        current_ab_country_data <- country_data %>% filter(AntibioticName == cAntibioticName)

        if (nrow(current_ab_region_data) == 0) {
            cResist <- getResistGroupForAntibiotic(cAntibioticName)
        } else {
            cResist <- current_ab_region_data$AntibioticResistGroup[1]
            if (!(cResist %in% resistAvailable)) {
                resistAvailable <- c(resistAvailable, cResist)
            }
        }

        resultDFList[[paste(cResist, cAntibioticName, sep = "_")]] <- list(
            region = current_ab_region_data,
            country = current_ab_country_data,
            antibiotic = cAntibioticName
        )
    }

    firstIteration <- TRUE
    showTitle <- TRUE

    groupingOrder <- c(
        "Aminoglycoside resistance",
        "Carbapenem resistance",
        "Third-generation cephalosporin resistance",
        "Fourth-generation cephalosporin resistance",
        "Fluoroquinolone resistance",
        "Macrolide resistance",
        "Penicillin resistance",
        "Polymyxin resistance",
        "Sulfonamides and trimethoprim resistance",
        "Tetracycline resistance"
    )

    resistAvailable <- resistAvailable[order(match(resistAvailable, groupingOrder))]


    if (length(resultDFList) > 0) {
        for (resistIdx in 1:length(resistAvailable)) {
            cResistName <- resistAvailable[resistIdx]

            resistListDF <- resultDFList[startsWith(names(resultDFList), cResistName)]
            resistHasData <- FALSE
            resistPopHasData <- FALSE

            for (resultDF_Idx in 1:length(resistListDF)) {
                if (firstIteration) {
                    showTitle <- TRUE
                    firstIteration <- FALSE
                } else {
                    showTitle <- FALSE
                }

                if (resultDF_Idx == length(resistListDF) && resistIdx == length(resistAvailable)) {
                    showXTitle <- TRUE
                } else {
                    showXTitle <- FALSE
                }

                resultDF <- resistListDF[[resultDF_Idx]]

                # extract country and region data
                resist_country_data <- resultDF$country
                resist_region_data <- resultDF$region
                resist_region_antibiotic <- resultDF$antibiotic

                totalPlots <- length(resultDFList)
                totalPlotsInPanel <- length(resistListDF)

                # Show xtick axis if any of the plot has data and is the last occurence for pop column
                if (nrow(resist_country_data) >= 4) {
                    resistPopHasData <- resistPopHasData || T
                }
                showXPopTick <- ifelse(resultDF_Idx == length(resistListDF), T, F) && resistPopHasData

                # Show xtick axis if any of the plot has data and is the last occurence for cta column
                if (nrow(resist_country_data) > 0) {
                    resistHasData <- resistHasData || T
                }
                showXCTAsTick <- ifelse(resultDF_Idx == length(resistListDF), T, F) && resistHasData

                # Set title to include new line if it's too long
                if (nchar(cResistName) > 32 & !isPDF) {
                    antibioticGroupNameTitle <- gsub(" resistance", "<br>resistance", cResistName)
                } else {
                    antibioticGroupNameTitle <- cResistName
                }

                CTAFig <- getCTAWithASTGraph(resist_region_data, resist_country_data,
                    totalPlots,
                    showXTick = showXCTAsTick,
                    firstPanel = ifelse(showTitle, T, F),
                    lastPanel = ifelse(resultDF_Idx == length(resistListDF), T, F),
                    panelTitle = antibioticGroupNameTitle,
                    panelSubtitle = resist_region_antibiotic,
                    firstRow = ifelse(resultDF_Idx == 1, T, F),
                    showXTitle = showXTitle,
                    download = download,
                    print = print,
                    isPDF = isPDF
                )

                # Display the 75th percentile chart iff there are at least 5 countries with AST data (left hand side)
                above_75_threshold <- max(resist_region_data$RESISTANCE_ANTI_BOX_CTAS) >= 4

                PopulationFig <- getPopulationPercentileGraph(resist_region_data, resist_country_data,
                    above_threshold = above_75_threshold,
                    totalPlots, showXTick = showXPopTick,
                    yAxisLabel = antibioticGroupNameTitle,
                    firstPanel = ifelse(showTitle, T, F),
                    lastPanel = ifelse(resultDF_Idx == length(resistListDF), T, F),
                    totalPlotsInPanel = totalPlotsInPanel,
                    showXTitle = showXTitle,
                    download = download,
                    print = print,
                    isPDF = isPDF
                )

                plotsCTAs[[paste(names(resistListDF[resultDF_Idx]), sep = "_")]] <- CTAFig
                plotsPopulation[[paste(names(resistListDF[resultDF_Idx]), sep = "_")]] <- PopulationFig
            }
        }
    }

    sectionPlotsCTAs <- list()
    sectionPlotsPopulation <- list()

    for (i in 1:length(resistAvailable)) {
        sectionPlotCTAs <- list()
        sectionPlotPopulation <- list()
        sectionPlotCTAs <- plotsCTAs[startsWith(names(plotsCTAs), resistAvailable[i])]
        sectionPlotPopulation <- plotsPopulation[startsWith(names(plotsCTAs), resistAvailable[i])]

        sectionPlotCTAs <- append(sectionPlotCTAs, list(subplot(createBlankPlot(), margin = c(0))))
        sectionPlotPopulation <- append(sectionPlotPopulation, list(subplot(createBlankPlot(), margin = c(0))))

        sectionPlotsCTAs <- append(sectionPlotsCTAs, sectionPlotCTAs)
        sectionPlotsPopulation <- append(sectionPlotsPopulation, sectionPlotPopulation)
    }

    sectionPlotsCTAs <- append(sectionPlotsCTAs, list(subplot(createBlankPlot(), margin = c(0))), after = 0)
    sectionPlotsPopulation <- append(sectionPlotsPopulation, list(subplot(createBlankPlot(), margin = c(0))), after = 0)

    if (isPDF) {
        # Add additional row to top for pdf to allow for text to display fully
        sectionPlotsCTAs <- append(sectionPlotsCTAs, list(subplot(createBlankPlot(), margin = c(0))), after = 0)
        sectionPlotsPopulation <- append(sectionPlotsPopulation, list(subplot(createBlankPlot(), margin = c(0))), after = 0)
    }

    marginY <- getPlotlyMargin(length(sectionPlotsCTAs), ifelse(isPDF, 0.05, 0.05))
    marginBetweenPlots <- c(0, 0, marginY, marginY)

    panelPlotCTAs <- subplot(sectionPlotsCTAs,
        margin = marginBetweenPlots,
        nrows = length(sectionPlotsCTAs)
    )
    panelPlotPopulation <- subplot(sectionPlotsPopulation,
        margin = marginBetweenPlots,
        nrows = length(sectionPlotsPopulation)
    )

    panelPlot <- resultPanel(panelPlotCTAs, panelPlotPopulation, download, file, filters, plotCount = length(plotsCTAs), dlTitle = dlTitle, print = print)

    return(panelPlot)
}


getSDGPanel <- function(region_data, country_data, specimen, pathogensName = c(""), antibioticGroupName, download = FALSE, file = NULL, filters = list(), dlTitle = "", print = FALSE, isPDF = FALSE) {
    # Set up utility variables
    plotsCTAs <- list()
    plotsPopulation <- list()
    resultDFList <- list()

    # For SDG, filter to a single antibiotic group at a time
    region_data <- region_data |>
        dplyr::filter(AntibioticName == antibioticGroupName)

    country_data <- country_data |>
        dplyr::filter(AntibioticName == antibioticGroupName)


    # Performing first loop, to get the valid data by only removing the queries that returns 0 row so it wont show on panel
    # This is so we can get the accurate length that should then be used to determine the plot height calculation
    for (pathogenName in pathogensName) {
        current_region_data <- region_data %>% filter(PathogenName == pathogenName)
        current_country_data <- country_data %>% filter(PathogenName == pathogenName)

        if (nrow(current_region_data) == 0) next

        resultDFList[[pathogenName]] <- list(
            region = current_region_data,
            country = current_country_data
        )
    }

    if (length(resultDFList) > 0) {
        for (resultDF_Idx in 1:length(resultDFList)) {
            resultDF <- resultDFList[[resultDF_Idx]]

            # extract country and region data
            current_country_data <- resultDF$country
            current_region_data <- resultDF$region

            pathogenName <- current_region_data$PathogenName[1]

            totalPlots <- length(resultDFList)

            showXTick <- ifelse(resultDF_Idx == length(resultDFList), T, F)

            if (resultDF_Idx == length(resultDFList)) {
                showXTitle <- TRUE
            } else {
                showXTitle <- FALSE
            }

            if (nchar(antibioticGroupName) > 32) {
                antibioticGroupNameTitle <- gsub(" resistance", "<br>resistance", antibioticGroupName)
            } else {
                antibioticGroupNameTitle <- antibioticGroupName
            }

            CTAFig <- getCTAWithASTGraph(current_region_data, current_country_data,
                totalPlots, showXTick,
                yAxisLabel = setPathogenNameItalic(pathogenName),
                firstPanel = ifelse(resultDF_Idx == 1, T, F),
                lastPanel = ifelse(resultDF_Idx == length(resultDFList), T, F),
                panelTitle = antibioticGroupNameTitle,
                firstRow = ifelse(resultDF_Idx == 1, T, F),
                showXTitle = showXTitle,
                download = download,
                print = print
            )

            # Display the 75th percentile chart iff there are at least 5 countries with AST data (left hand side)
            above_75_threshold <- max(current_region_data$RESISTANCE_ANTI_BOX_CTAS) >= 4

            PopulationFig <- getPopulationPercentileGraph(current_region_data, current_country_data,
                above_threshold = above_75_threshold,
                totalPlots, showXTick, yAxisLabel = pathogenName,
                firstPanel = ifelse(resultDF_Idx == 1, T, F),
                lastPanel = ifelse(resultDF_Idx == length(resultDFList), T, F),
                showXTitle = showXTitle,
                download = download,
                print = print,
                isPDF = isPDF
            )

            plotsCTAs[[paste(specimen, pathogenName, antibioticGroupName, sep = "_")]] <- CTAFig
            plotsPopulation[[paste(specimen, pathogenName, antibioticGroupName, sep = "_")]] <- PopulationFig
        }
    }


    plotsCTAs <- append(plotsCTAs, list(subplot(createBlankPlot(), margin = c(0))))
    plotsPopulation <- append(plotsPopulation, list(subplot(createBlankPlot(), margin = c(0))))
    plotsCTAs <- append(plotsCTAs, list(subplot(createBlankPlot(), margin = c(0))), after = 0)
    plotsPopulation <- append(plotsPopulation, list(subplot(createBlankPlot(), margin = c(0))), after = 0)

    marginY <- getPlotlyMargin(length(plotsCTAs), 0.05)
    marginBetweenPlots <- c(0, 0, marginY, marginY)

    panelPlotCTAs <- subplot(plotsCTAs,
        margin = marginBetweenPlots,
        nrows = length(plotsCTAs)
    )
    panelPlotPopulation <- subplot(plotsPopulation,
        margin = marginBetweenPlots,
        nrows = length(plotsPopulation)
    )

    panelPlot <- resultPanel(panelPlotCTAs, panelPlotPopulation, download, file, filters, plotCount = length(plotsCTAs), dlTitle = dlTitle, print = print)

    return(panelPlot)
}

getResistGroup <- function(df) {
    # Group for resistance-----------------------------------------------------------
    group1 <- c("Amikacin", "Gentamicin", "Spectinomycin")
    group2 <- c("Doripenem", "Ertapenem", "Imipenem", "Meropenem")
    group3 <- c("Ceftriaxone", "Ceftazidime", "Cefotaxime", "Cefixime")
    group4 <- c("Cefepime")
    group5 <- c("Ciprofloxacin", "Levofloxacin")
    group6 <- c("Azithromycin")
    group7 <- c("Ampicillin", "Oxacillin", "Penicillin G")
    group8 <- c("Colistin")
    group9 <- c("Co-trimoxazole")
    group10 <- c("Minocycline", "Tigecycline")

    df <- df %>% mutate(AntibioticResistGroup = case_when(
        (AntibioticName %in% group1) ~ "Aminoglycoside resistance",
        (AntibioticName %in% group2) ~ "Carbapenem resistance",
        (AntibioticName %in% group3) ~ "Third-generation cephalosporin resistance",
        (AntibioticName %in% group4) ~ "Fourth-generation cephalosporin resistance",
        (AntibioticName %in% group5) ~ "Fluoroquinolone resistance",
        (AntibioticName %in% group6) ~ "Macrolide resistance",
        (AntibioticName %in% group7) ~ "Penicillin resistance",
        (AntibioticName %in% group8) ~ "Polymyxin resistance",
        (AntibioticName %in% group9) ~ "Sulfonamides and trimethoprim resistance",
        (AntibioticName %in% group10) ~ "Tetracycline resistance",
        TRUE ~ "group0"
    ))

    return(df)
}


getResistGroupForAntibiotic <- function(antibiotic) {
    # Group for resistance-----------------------------------------------------------
    group1 <- c("Amikacin", "Gentamicin", "Spectinomycin")
    group2 <- c("Doripenem", "Ertapenem", "Imipenem", "Meropenem")
    group3 <- c("Ceftriaxone", "Ceftazidime", "Cefotaxime", "Cefixime")
    group4 <- c("Cefepime")
    group5 <- c("Ciprofloxacin", "Levofloxacin")
    group6 <- c("Azithromycin")
    group7 <- c("Ampicillin", "Oxacillin", "Penicillin G")
    group8 <- c("Colistin")
    group9 <- c("Co-trimoxazole")
    group10 <- c("Minocycline", "Tigecycline")

    resistGroup <- case_when(
        (antibiotic %in% group1) ~ "Aminoglycoside resistance",
        (antibiotic %in% group2) ~ "Carbapenem resistance",
        (antibiotic %in% group3) ~ "Third-generation cephalosporin resistance",
        (antibiotic %in% group4) ~ "Fourth-generation cephalosporin resistance",
        (antibiotic %in% group5) ~ "Fluoroquinolone resistance",
        (antibiotic %in% group6) ~ "Macrolide resistance",
        (antibiotic %in% group7) ~ "Penicillin resistance",
        (antibiotic %in% group8) ~ "Polymyxin resistance",
        (antibiotic %in% group9) ~ "Sulfonamides and trimethoprim resistance",
        (antibiotic %in% group10) ~ "Tetracycline resistance",
        TRUE ~ "group0"
    )

    return(resistGroup)
}


getAvailableAntibiotics <- function(selectedSpecimen, selectedPathogen) {
    availableAntibiotics <- NULL
    if (selectedSpecimen == "BLOOD") {
        if (selectedPathogen == "Acinetobacter spp.") {
            availableAntibiotics <- c(
                "Amikacin",
                "Colistin",
                "Doripenem",
                "Gentamicin",
                "Imipenem",
                "Meropenem",
                "Minocycline",
                "Tigecycline"
            )
        } else if (selectedPathogen == "Escherichia coli") {
            availableAntibiotics <- c(
                "Ampicillin",
                "Cefepime",
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Colistin",
                "Co-trimoxazole",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        } else if (selectedPathogen == "Klebsiella pneumoniae") {
            availableAntibiotics <- c(
                "Cefepime",
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Colistin",
                "Co-trimoxazole",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        } else if (selectedPathogen == "Salmonella spp.") {
            availableAntibiotics <- c(
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        } else if (selectedPathogen == "Streptococcus pneumoniae") {
            availableAntibiotics <- c(
                "Cefotaxime",
                "Ceftriaxone",
                "Co-trimoxazole",
                "Oxacillin",
                "Penicillin G"
            )
        }
    } else if (selectedSpecimen == "STOOL") {
        if (selectedPathogen == "Salmonella spp.") {
            availableAntibiotics <- c(
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        } else if (selectedPathogen == "Shigella spp.") {
            availableAntibiotics <- c(
                "Azithromycin",
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Levofloxacin"
            )
        }
    } else if (selectedSpecimen == "UROGENITAL") {
        if (selectedPathogen == "Neisseria gonorrhoeae") {
            availableAntibiotics <- c(
                "Azithromycin",
                "Cefixime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Gentamicin",
                "Spectinomycin"
            )
        }
    } else if (selectedSpecimen == "URINE") {
        if (selectedPathogen == "Escherichia coli") {
            availableAntibiotics <- c(
                "Ampicillin",
                "Cefepime",
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Colistin",
                "Co-trimoxazole",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        } else if (selectedPathogen == "Klebsiella pneumoniae") {
            availableAntibiotics <- c(
                "Cefepime",
                "Cefotaxime",
                "Ceftazidime",
                "Ceftriaxone",
                "Ciprofloxacin",
                "Colistin",
                "Co-trimoxazole",
                "Doripenem",
                "Ertapenem",
                "Imipenem",
                "Levofloxacin",
                "Meropenem"
            )
        }
    }

    return(availableAntibiotics)
}


resistance_antibiotics_box_plots <- function(region_data, country_data, sdg_pathogen_ab_mapping, selectedRegion = "All", selectedSpecimen = "BLOOD", selectedPathogen = "Acinetobacter spp.", download = FALSE, file = NULL, dlTitle = "", print = FALSE, isPDF = FALSE) {
    if (nrow(region_data) == 0 && nrow(country_data) == 0) {
        return(NULL)
    }

    filters <- list(
        "Region" = selectedRegion,
        "Infection syndrome" = names(g_specimen_lookup_with_sdg)[g_specimen_lookup_with_sdg == selectedSpecimen],
        "Bacterial pathogen" = setPathogenNameItalic(selectedPathogen)
    )

    if (selectedSpecimen != "SDG") {
        availableAntibiotics <- getAvailableAntibiotics(selectedSpecimen, selectedPathogen)

        country_data <- getResistGroup(country_data)
        region_data <- getResistGroup(region_data)

        if (is.null(availableAntibiotics)) {
            return()
        }

        resPanel <- getPanel(region_data,
            country_data,
            specimen = selectedSpecimen,
            pathogenName = selectedPathogen,
            antibioticsName = availableAntibiotics,
            download = download,
            file = file,
            filters = filters,
            dlTitle = dlTitle,
            print = print,
            isPDF = isPDF
        )
    } else {
        antibioticGroupTarget <- sdg_pathogen_ab_mapping[[selectedPathogen]]
        # this may show up as NULL while waiting for the pathogen inputs to switch. In this case, bounce with a silent error
        req(!is.null(antibioticGroupTarget))

        resPanel <- getSDGPanel(region_data,
            country_data,
            specimen = "BLOOD",
            pathogensName = selectedPathogen,
            antibioticGroupName = antibioticGroupTarget,
            download = download,
            file = file,
            filters = filters,
            dlTitle = dlTitle,
            print = print,
            isPDF = isPDF
        )
    }

    return(resPanel)
}
