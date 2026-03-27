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


# XMART data retrieval / processing ---------------------------------------


#' @title xm_get_cta_reported_data
#'
#' @description Retrieve data from the XMART relay table for the specified region and indicator codes
#' This will retrieve only the rows / columns that are needed for the cta reported chart
#'
#' @param region The region code to filter the data by (M49 code, e.g. Global == g_globalRegionVal)
#'
#' @return A data frame containing the retrieved data

xm_get_cta_reported_data <- function(region) {
    ind_grp <- "AMR_CTA_REPORTED"

    ind_codes <- c(
        "CTA_REPORTED_BCI_REPORTED", "CTA_REPORTED_BCI_ENROLLED",
        "CTA_REPORTED_BCI_NOT_ENROLLED", "CTA_REPORTED_BCI_TOTAL",
        "CTA_REPORTED_BCIFOR80_REPORTED", "CTA_REPORTED_BCIFOR80_ENROLLED",
        "CTA_REPORTED_BCIFOR80_NOT_ENROLLED", "CTA_REPORTED_BCIFOR80_TOTAL"
    )

    # columns to retrieve from the relay table
    columns <- c("IND_CODE", "DIM_TIME", "DIM_GEO_CODE_M49", "VALUE_NUMERIC")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    ind_codes_filter <- sprintf("IND_CODE in ('%s')", paste(ind_codes, collapse = "','"))
    region_filter <- sprintf("DIM_GEO_CODE_M49 in ('%s')", paste(region, collapse = "','"))

    filter <- paste(ind_grp_filter, ind_codes_filter, region_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url) %>%
        dplyr::filter(!is.na(VALUE_NUMERIC))

    return(xm_data)
}


#' @title xm_process_cta_reported_data
#'
#' @description Process the data retrieved from the XMART relay table to match the existing ctqa reported chart functions
#' This data needs to be in the same format that we get from xm_get_cta_reported_data
#'
#' @param data The data retrieved from the XMART relay table in the format returned by xm_get_cta_reported_data
#' @param mapping A character string of either "BCI" or "AST", determines which IND_CODE mapping to use
#'
#' @return A data frame containing the processed data, ready for chart creation

xm_process_cta_reported_data <- function(xm_data, mapping = "BCI") {
    # Early exit if no data was retrievable
    if (nrow(xm_data) == 0) {
        return(xm_data)
    }

    mapping <- case_when(
        mapping == "BCI" ~ list(
            "Reported" = "CTA_REPORTED_BCI_REPORTED",
            "Enrolled" = "CTA_REPORTED_BCI_ENROLLED",
            "Not_Enrolled" = "CTA_REPORTED_BCI_NOT_ENROLLED",
            "Total" = "CTA_REPORTED_BCI_TOTAL"
        ),
        mapping == "AST" ~ list(
            "Reported" = "CTA_REPORTED_BCIFOR80_REPORTED",
            "Enrolled" = "CTA_REPORTED_BCIFOR80_ENROLLED",
            "Not_Enrolled" = "CTA_REPORTED_BCIFOR80_NOT_ENROLLED",
            "Total" = "CTA_REPORTED_BCIFOR80_TOTAL"
        )
    ) |> unlist()

    # filter the data to keep only IND_CODE values that are in the mapping
    xm_processed_data <- xm_data |>
        dplyr::filter(IND_CODE %in% mapping)

    # group the data by IND_CODE and DIM_TIME and sum the values
    xm_processed_data <- xm_processed_data |>
        dplyr::group_by(IND_CODE, DIM_TIME) |>
        summarise(VALUE = sum(VALUE_NUMERIC))

    # pivot the data to have IND_CODE values as columns
    # also re-map the IND_code to the actual names
    xm_processed_data <- xm_processed_data |>
        as.data.table() |>
        dplyr::mutate(IND_CODE = sapply(IND_CODE, function(x) {
            names(mapping[mapping == x])
        })) |>
        data.table::dcast(DIM_TIME ~ IND_CODE, value.var = "VALUE") |>
        dplyr::select(Year = DIM_TIME, Reported, Enrolled, Not_Enrolled, Total) |>
        as.data.frame()

    return(xm_processed_data)
}


# Chart creation functions ------------------------------------------------

#' @title amr_cta_reported_chart
#'
#' @description Orchestration function for creating amr cta reported charts
#'
#' @param base_data The data frame containing the data to be used for the chart
#' @param regionSelected The region code to filter the data by (M49 code, e.g. Global == g_globalRegionVal)
#' @param windowWidth The width of the window to adjust the plot features
#' @param download Logical - should the function return a downloadable plot link?
#' @param con The connection object to write the downloadable plot to. Only used if download is TRUE
#' @param legendCategory The legend category to use for the downloadable plot
#' @param dlTitle The title to use for the downloadable plot
#' @param print Logical - is this function being used to generate an exported image? This will affect the plot formatting
#' @param isPDF Logical - is this function being used to generate a plot for PDF export? This will affect the plot formatting
#'
#' @return A plotly object containing the cta reported chart(s)

amr_cta_reported_chart <- function(
    base_data,
    regionSelected,
    windowWidth = NULL,
    download = FALSE,
    con = NULL,
    legendCategory = NULL,
    dlTitle = "",
    print = FALSE,
    isPDF = FALSE
) {
    req(windowWidth)

    # set window size specific values for plot features
    if (windowWidth > 1400) {
        titleOffset <- -0.045
    } else if (windowWidth > 1200) {
        titleOffset <- -0.06
    } else {
        titleOffset <- 0
    }

    bciOffset <- -0.25
    astOffset <- -0.25
    subplotMargin <- 0.125

    # change offset values and margins if we're in print mode
    if (print) {
        bciOffset <- -0.25
        astOffset <- -0.35
        titleOffset <- 0
        subplotMargin <- 0.15
    }

    # Retrieve BCI specific data
    # Retrieve data from XMART relay table and process to match existing functions
    reportedBCI_graph_data <- base_data |>
        xm_process_cta_reported_data(mapping = "BCI")

    # Retrieve AST specific data
    # Retrieve data from XMART relay table and process to match existing functions
    bciFor80_graph_data <- base_data |>
        xm_process_cta_reported_data(mapping = "AST")

    # Do not proceed unless we have data for either BCI or AST
    shiny::validate(
        errorClass = "no-data-plot",
        need(
            nrow(reportedBCI_graph_data) > 0 || nrow(bciFor80_graph_data) > 0,
            "No data available for specified filters"
        )
    )

    # set the number of countries as the max of the "Total" columns in the two dataframes
    number_of_countries <- max(c(
        max(reportedBCI_graph_data$Total),
        max(bciFor80_graph_data$Total)
    ))

    # Create charts for BCI and AST data
    graph_reportedBCI <- get_cta_reported_chart(
        df = reportedBCI_graph_data,
        numberOfCountries = number_of_countries,
        yAxis = reportedBCI_graph_data$Year,
        showLegend = FALSE,
        download = download,
        isPDF = isPDF
    )

    graph_reportedBCI <- attachCTAReportedAnnotations(
        graph_reportedBCI,
        number_of_countries,
        graphTitle = "Reported bacteriologically confirmed infections (BCIs)",
        titleOffset,
        download = download,
        annotationOffset = bciOffset,
        print = print,
        isPDF = isPDF
    )

    graph_astForBci80 <- get_cta_reported_chart(
        df = bciFor80_graph_data,
        numberOfCountries = number_of_countries,
        yAxis = bciFor80_graph_data$Year,
        download = download,
        isPDF = isPDF
    )

    graph_astForBci80 <- attachCTAReportedAnnotations(
        graph_astForBci80,
        number_of_countries,
        graphTitle = "Reported AST for \u226580% of bacteriologically confirmed infections (BCIs)",
        titleOffset,
        download = download,
        annotationOffset = astOffset,
        print = print,
        isPDF = isPDF
    )

    if (download) {
        legendElements <- generateHorizontalLegends(legendCategory)
        graph_reportedBCI <- graph_reportedBCI %>%
            layout(
                margin = list(t = 45)
            )
        graph_astForBci80 <- graph_astForBci80 %>%
            layout(
                margin = list(t = 45)
            )

        plotList <- list(
            "Reported bacteriologically confirmed infection (BCIs)" = graph_reportedBCI,
            "Reported AST for 80% of bacteriologically confirmed infections (BCIs)" = graph_astForBci80
        )

        plotHeights <- rep(400, length(plotList))

        filters <- list(
            list("Region" = regionSelected)
        )
        filtersList <- rep(filters, length(plotList))

        res <- g_getMultiImageZipDownloader(
            plotList = plotList,
            file = con,
            plotTitle = "Numbers of CTAs reporting data to GLASS-AMR",
            plotHeights = plotHeights,
            width = 1000,
            filtersList = filtersList,
            legend = legendElements,
            marginBottom = 30
        )
    } else {
        res <- subplot(
            graph_reportedBCI,
            graph_astForBci80,
            nrows = 2,
            margin = c(0, 0, subplotMargin, subplotMargin),
            titleY = TRUE
        ) %>%
            plotly::layout(
                showlegend = TRUE,
                margin = list(
                    t = 50
                )
            ) %>%
            plotly::config(displayModeBar = FALSE)
    }
    return(res)
}



# Method to create barplot
get_cta_reported_chart <- function(df, numberOfCountries, yAxis, showLegend = FALSE, download = FALSE, isPDF = FALSE) {
    yAxis <- factor(yAxis, levels = rev(yAxis[order(yAxis)]))

    TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    plot_height <- NULL

    if (isPDF) {
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        plot_height <- 400
    }

    # Creating hovertext for each category
    df <- df %>%
        mutate(
            reportedHoverText = sprintf("n=%s (%.1f%% of those enrolled in GLASS-AMR)", Reported, Reported * 100 / (Enrolled)),
            enrolledHoverText = sprintf("n=%s enrolled in GLASS-AMR", Enrolled),
            notEnrolledHoverText = sprintf("n=%s not enrolled in GLASS-AMR", Not_Enrolled)
        ) %>%
        mutate(Enrolled = Enrolled - Reported)

    fig <- plot_ly(df,
        x = ~Reported, y = yAxis, type = "bar",
        orientation = "h", color = I(g_primaryColour),
        name = "Enrolled in GLASS-AMR and reported data      ",
        showlegend = showLegend,
        height = plot_height,
        hovertemplate = getHoverTemplate(yAxis, df$reportedHoverText),
        hoverlabel = list(
            bgcolor = "white", color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            )
        )
    ) %>%
        add_trace(
            x = ~Enrolled,
            color = I(g_tertiaryColour),
            name = "Enrolled in GLASS-AMR      ",
            showlegend = showLegend,
            hovertemplate = ~ getHoverTemplate(yAxis, enrolledHoverText),
            hoverlabel = list(
                bgcolor = "white", color = "black",
                font = list(
                    family = P_FONT_FAMILY,
                    size = TICK_FONTSIZE - 2
                )
            )
        ) %>%
        add_trace(
            x = ~Not_Enrolled,
            color = I(g_quaternaryColour),
            name = "Not enrolled in GLASS-AMR",
            showlegend = showLegend,
            hovertemplate = ~ getHoverTemplate(yAxis, notEnrolledHoverText),
            hoverlabel = list(
                bgcolor = "white", color = "black",
                font = list(
                    family = P_FONT_FAMILY,
                    size = TICK_FONTSIZE - 2
                )
            )
        ) %>%
        layout(
            barmode = "stack",
            plot_bgcolor = "transparent",
            margin = list(
                b = 80
            ),
            legend = list(
                yanchor = "bottom",
                xanchor = "left",
                x = -0.053,
                y = 1.11,
                orientation = "h",
                font = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                traceorder = "normal",
                itemclick = FALSE,
                itemdoubleclick = "toggle"
            ),
            shapes = list(
                list(
                    type = rect,
                    yref = "paper",
                    x0 = 0,
                    x1 = numberOfCountries,
                    y0 = 0,
                    y1 = 1,
                    line = list(
                        color = "black",
                        width = 0.5
                    ),
                    layer = "above"
                )
            ),
            xaxis = list(
                range = list(0, numberOfCountries),
                tickmode = "array",
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = TRUE
            ),
            yaxis = list(
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                ticksuffix = "   ",
                title = list(
                    text = "Year",
                    textangle = -90,
                    font = list(
                        size = AXES_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    standoff = 10
                ),
                type = "category",
                range = c(-1, length(unique(df$Year))), # to avoid the last bar being cut off
                zeroline = FALSE,
                showline = FALSE,
                dtick = 1,
                fixedrange = TRUE
            )
        )

    return(fig)
}


attachCTAReportedAnnotations <- function(fig, number_of_countries, graphTitle, titleOffset, download = FALSE, annotationOffset = -0.25, print = FALSE, isPDF = FALSE) {
    AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    GRAPH_TITLE_FONTSIZE <- ifelse(download, P_DL_GRAPH_TITLE_FONTSIZE, P_GRAPH_TITLE_FONTSIZE)

    if (isPDF) {
        GRAPH_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        AXES_TITLE_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
    }

    fig <- fig %>% add_annotations(
        text = paste0("Number of countries, territories and areas (n=", number_of_countries, ")"),
        showarrow = FALSE,
        xref = "paper",
        yref = "paper",
        xanchor = "center",
        x = 0.475,
        y = annotationOffset,
        font = list(
            size = AXES_TITLE_FONTSIZE,
            family = P_FONT_FAMILY
        )
    )

    if (download) {
        fig <- fig %>%
            layout(
                title = list(
                    text = sprintf("%s", graphTitle),
                    xref = "container",
                    yref = "paper",
                    xanchor = "left",
                    yanchor = "bottom",
                    x = 0,
                    y = 1.05,
                    font = list(
                        size = GRAPH_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    )
                )
            )
    } else {
        fig <- fig %>%
            add_annotations(
                text = sprintf("%s", graphTitle),
                xref = "paper",
                yref = "paper",
                xanchor = "left",
                yanchor = "bottom",
                showarrow = FALSE,
                x = titleOffset,
                y = 1.05,
                font = list(
                    size = GRAPH_TITLE_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )
    }
    return(fig)
}
