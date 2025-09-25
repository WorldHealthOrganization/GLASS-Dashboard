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


# XMART data retrieval / processing ---------------------------------------


# NOTE we need regions and individual countries, filter in a later step


xm_get_testing_coverage_infsys_data <- function(region) {
  ind_grp <- "AMR_TESTING_COVERAGE_INFECTIOUS_SYNDROME"

  # columns to retrieve from the relay table
  columns <- c(
    "DIM_TIME", "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49", "DIM_MEMBER_1_CODE",
    "IND_CODE", "VALUE_NUMERIC"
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

  # construct the API query URL
  url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

  # Get the data from the API
  xm_data <- xm_retrieve_data_from_URL(url)

  return(xm_data)
}



xm_process_testing_coverage_infsys_data <- function(xm_data, grouping = "region") {
  xm_processed_data <- xm_data |>
    as.data.table() |>
    data.table::dcast(
      DIM_TIME + DIM_GEO_CODE_ISO3 + DIM_GEO_CODE_M49 + DIM_MEMBER_1_CODE ~ IND_CODE,
      value.var = "VALUE_NUMERIC"
    ) |>
    as.data.frame()

  if (grouping == "region") {
    xm_processed_data <- xm_processed_data |>
      dplyr::filter(DIM_GEO_CODE_M49 %in% as.numeric(g_glassRegions))
  } else if (grouping == "country") {
    xm_processed_data <- xm_processed_data |>
      dplyr::filter(!DIM_GEO_CODE_M49 %in% as.numeric(g_glassRegions))
  }

  xm_processed_data <- xm_processed_data |>
    dplyr::rename("Year" = "DIM_TIME", "Specimen" = "DIM_MEMBER_1_CODE")

  return(xm_processed_data)
}


# data retrieval utility functions ------------------------------------------------------------


format_testing_coverage_infsys_data <- function(xm_processed_data,
                                                infsys,
                                                mapping = "R_CTA") {
  if (!is.null(infsys)) {
    # Filter the data to just one specimen at a time
    xm_processed_data <- xm_processed_data |>
      dplyr::filter(Specimen == infsys)
  }

  # each 'mapping' represents one of the expected columns in the chart.
  # Each column requires slightly different data, so we format the data accordingly
  if (mapping == "R_CTA") {
    formatted_data <- xm_processed_data |>
      dplyr::select(Year, Specimen,
        Total = TEST_COVERAGE_CTA_TOTAL, Total_Percent = TEST_COVERAGE_CTA_TOTAL_PERCENT_ENROLLED,
        WithAST = TEST_COVERAGE_CTA_WITHAST, WithAST_Percent = TEST_COVERAGE_CTA_WITHAST_PERCENT_ENROLLED,
        WithAST_Report_Percent = TEST_COVERAGE_CTA_REPORTS_BCI_PERCENT
      )
  } else if (mapping == "R_BCI") {
    formatted_data <- xm_processed_data |>
      dplyr::select(Year, Specimen,
        Total = TEST_COVERAGE_BCI_TOTAL, Total_Percent = TEST_COVERAGE_BCI_TOTAL_PERCENT,
        WithAST = TEST_COVERAGE_BCI_WITHAST, WithAST_Percent = TEST_COVERAGE_BCI_WITHAST_PERCENT
      )
  } else if (mapping == "R_IQR") {
    formatted_data <- xm_processed_data |>
      dplyr::select(Year, Specimen,
        "Min" = TEST_COVERAGE_ISOLATEWITHASTPERMILLION_MIN, "Q1" = TEST_COVERAGE_ISOLATEWITHASTPERMILLION_Q1,
        "Median" = TEST_COVERAGE_ISOLATEWITHASTPERMILLION_MEDIAN, "Q3" = TEST_COVERAGE_ISOLATEWITHASTPERMILLION_Q3,
        "Max" = TEST_COVERAGE_ISOLATEWITHASTPERMILLION_MAX
      )
  } else if (mapping == "I_CTA") {
    region_mapping <- g_region_mapping |>
      mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

    formatted_data <- xm_processed_data |>
      # join with country data to get the country name
      dplyr::left_join(region_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49")) |>
      dplyr::select(Year, Specimen,
        "CountryName" = "GEO_NAME_SHORT",
        "PerMillion" = TEST_COVERAGE_IQRDF_ISOLATEWITHASTPERMILLION
      )

    return(formatted_data)
  }
}


# ---------------------------------------------------------------------------------------------




testing_coverage_infsys_chart <- function(region_data,
                                          country_data,
                                          selected_region,
                                          enrollment_data,
                                          windowWidth = 0,
                                          download = FALSE,
                                          con = NULL,
                                          dlTitle = "",
                                          yearRange = 2016:2020,
                                          override_specimen = NULL,
                                          print = FALSE,
                                          isPDF = FALSE) {
  req(windowWidth)

  # Prepare a list to hold all the plots to be used on subplot later on
  CountryTerritoriesPlots <- list()
  BCIPlots <- list()
  IQRPlots <- list()
  ScatterPlots <- list()

  qYear <- yearRange

  involved_specimen <- g_specimen_lookup
  if (!is.null(override_specimen)) {
    involved_specimen <- involved_specimen[involved_specimen %in% override_specimen]
  }

  all_specimens_cta_data <- format_testing_coverage_infsys_data(region_data, infsys = NULL, mapping = "R_CTA")
  # Get the UpperBound of Y axis on plotly by calculating the value, by performing this it would make all the graph similar in the Y axis
  maxval <- max(c(all_specimens_cta_data$Total, all_specimens_cta_data$WithAST), na.rm = TRUE)
  ntick <- getNtick(maxval)
  ctpFigMaxBounds <- getUpperBounds(maxval, ntick)


  # Iterate through the available specimen
  for (specimenIdx in 1:length(involved_specimen)) {
    # Temp variable
    currentSpecimen <- involved_specimen[specimenIdx]
    showXLabel <- !(specimenIdx != length(involved_specimen))
    showXTitle <- windowWidth < 992 && showXLabel && !download
    showLegend <- (download && specimenIdx == 1) || (print && specimenIdx == 1)
    # The space here is a hack to create margin between legends, since there aren't properties that could be used to space them around horizontally
    line2Label <- ifelse(
      print,
      sprintf(
        "Reported AST for \n\u226580%% of BCIs %s ",
        paste(rep(" ", 12), collapse = "")
      ),
      sprintf(
        "Reported AST for \u226580%% of BCIs %s ",
        paste(rep(" ", 12), collapse = "")
      )
    )

    plotTitle <- names(involved_specimen[involved_specimen == currentSpecimen])

    # CountryTerritoriesPlots ---------------------------------------------------

    cta_data <- format_testing_coverage_infsys_data(
      region_data,
      infsys = currentSpecimen,
      mapping = "R_CTA"
    )

    cta_data <- cta_data |>
      dplyr::mutate(
        yAxis1HoverText = sprintf(
          "Reported BCIs: n=%s<br>(%.1f%% of those enrolled in GLASS-AMR)",
          Total,
          Total_Percent
        )
      ) |>
      dplyr::mutate(
        yAxis2HoverText = sprintf(
          "Reported AST for \u226580%% of BCIs: n=%s<br>(%.1f%% of those reporting BCIs;<br>%.1f%% of those enrolled in GLASS-AMR)",
          WithAST,
          WithAST_Report_Percent,
          WithAST_Percent
        )
      )

    # Generate plot by passing the value into Function on utils
    CTPfig <- createLinePlot(
      df = cta_data,
      xAxis = cta_data$Year,
      yAxis1 = cta_data$Total,
      yAxis2 = cta_data$WithAST,
      yAxis1HoverText = cta_data$yAxis1HoverText,
      yAxis2HoverText = cta_data$yAxis2HoverText,
      line1Label = sprintf(
        "Reported BCIs %s ",
        paste(rep(" ", 12), collapse = "")
      ),
      line1Color = "rgb(0,32,92)",
      line2Label = line2Label,
      line2Color = "rgb(242,104,41)",
      plotTitle = sprintf("%s", plotTitle),
      minBounds = 0,
      maxBounds = ctpFigMaxBounds,
      plotCount = length(involved_specimen),
      showXLabel = showXLabel,
      showXTitle = showXTitle,
      showLegend = showLegend,
      legendGroup = "group1",
      download = download,
      print = print,
      isPDF = isPDF
    )

    # Saving current iteration of the plot into the list
    CountryTerritoriesPlots[[currentSpecimen]] <- CTPfig

    # BCIs ----------------------------------------------------------------------

    bci_data <- format_testing_coverage_infsys_data(
      region_data,
      infsys = currentSpecimen,
      mapping = "R_BCI"
    )

    # Get the UpperBound of Y axis on plotly by calculating the value,
    # by performing this it would make all the graph similar in the Y axis

    maxval <- max(c(bci_data$Total, bci_data$WithAST), na.rm = TRUE)

    # Get the UpperBound of Y axis on plotly by calculating the value,
    # by performing this it would make all the graph similar in the Y axis
    ntick <- getNtick(maxval)
    bcisFigMaxBounds <- getUpperBounds(maxval, ntick)

    if (windowWidth < 1400) {
      yAxis2HoverTextTemplate <- "With AST: n=%s<br>(%.1f%% of %s<br>BCIs in %s)"
    } else {
      yAxis2HoverTextTemplate <- "With AST: n=%s<br>(%.1f%% of %s BCIs in %s)"
    }

    bci_data <- bci_data |>
      mutate(
        yAxis1HoverText = sprintf(
          "Total: n=%s<br>(%.1f%% of total %s BCIs in %s)",
          formatBigNumber_V(Total),
          Total_Percent,
          plotTitle,
          Year
        ),
        yAxis2HoverText = sprintf(
          yAxis2HoverTextTemplate,
          formatBigNumber_V(WithAST),
          WithAST_Percent,
          plotTitle,
          Year
        )
      )

    # Generate plot by passing the value into Function on utils
    BCIsfig <- createLinePlot(
      df = bci_data,
      xAxis = bci_data$Year,
      yAxis1 = bci_data$Total,
      yAxis2 = bci_data$WithAST,
      yAxis1HoverText = bci_data$yAxis1HoverText,
      yAxis2HoverText = bci_data$yAxis2HoverText,
      line1Label = "Total",
      line1Color = "rgb(0,32,92)",
      line2Label = "With AST",
      line2Color = "rgb(242,104,41)",
      plotTitle = ifelse(windowWidth < 768 && !download, plotTitle, ""),
      minBounds = 0,
      maxBounds = bcisFigMaxBounds,
      plotCount = length(involved_specimen),
      showXTitle = showXTitle,
      showXLabel = showXLabel,
      showLegend = showLegend,
      legendGroup = "group2",
      download = download,
      print = print,
      isPDF = isPDF
    )

    # Saving current iteration of the plot into the list
    BCIPlots[[currentSpecimen]] <- BCIsfig

    # IQR with AST per 1M pop------------------------------------------------

    iqr_data <- format_testing_coverage_infsys_data(
      region_data,
      infsys = currentSpecimen,
      mapping = "R_IQR"
    )

    # Get Q3 value and use it as a UpperBounds Limit, to focus the graph on the body of IQRPlots
    maxQ3Row <- iqr_data |> slice(which.max(Q3))
    ntick <- getNtick(maxQ3Row$Q3)
    IQRPlotMaxBounds <- getUpperBounds(maxQ3Row$Q3, ntick)

    # Generate plot by passing the value into Function on utils and saved it into list
    IQRPlots[[currentSpecimen]] <- createInterquartileLinePlot(
      df = iqr_data,
      xAxis = iqr_data$Year,
      minYBounds = 0,
      maxYBounds = IQRPlotMaxBounds,
      plotCount = length(involved_specimen),
      showXTitle = showXTitle,
      showXLabel = showXLabel,
      plotTitle = ifelse(windowWidth < 992 && !download, plotTitle, ""),
      download = download,
      print = print,
      isPDF = isPDF
    )

    # Scatter plots AST per1M pop------------------------------------------------

    iso_cta_data <- format_testing_coverage_infsys_data(
      country_data,
      infsys = currentSpecimen,
      mapping = "I_CTA"
    )

    # Get the UpperBound of Y axis on plotly by calculating the value,
    # by performing this it would make all the graph similar in the Y axis
    maxIsoWithAST <- max(iso_cta_data$PerMillion %>% na.omit())

    ntick <- getNtick(maxIsoWithAST)
    scatterMaxBounds <- getUpperBounds(maxIsoWithAST, ntick)

    iso_cta_data <- iso_cta_data %>%
      mutate(
        hoverText = sprintf(
          "%s %s BCIs with AST<br>per million population",
          formatBigNumber_V(round(PerMillion, 1)),
          plotTitle
        )
      )

    # Generate plot by passing the value into Function on utils and saved it into list
    ScatterPlots[[currentSpecimen]] <- createMarkerPlot(
      df = iso_cta_data,
      xAxis = iso_cta_data$Year,
      yAxis = iso_cta_data$PerMillion,
      hoverTitle = paste(
        iso_cta_data$CountryName,
        iso_cta_data$Year,
        sep = ", "
      ),
      hoverText = iso_cta_data$hoverText,
      minBounds = 0,
      maxBounds = scatterMaxBounds,
      plotCount = length(involved_specimen),
      showXTitle = showXTitle,
      showXLabel = showXLabel,
      plotTitle = ifelse(windowWidth < 768 && !download, plotTitle, ""),
      download = download,
      print = print,
      isPDF = isPDF
    )
  }

  # Adding empty header to make sure that all plots are equally sized
  CountryTerritoriesPlots <- addEmptyHeaderFooterPlotOnList(CountryTerritoriesPlots)
  BCIPlots <- addEmptyHeaderFooterPlotOnList(BCIPlots)
  IQRPlots <- addEmptyHeaderFooterPlotOnList(IQRPlots)
  ScatterPlots <- addEmptyHeaderFooterPlotOnList(ScatterPlots)

  if (!download & !print) {
    # this figure is being created directly in the Shiny app
    fig <- getSubplotsColumns(CountryTerritoriesPlots, BCIPlots, IQRPlots, ScatterPlots, autoHeight = TRUE)
  } else {
    # this is either a print or img download request
    filters <- list(
      "Region" = selected_region
    )

    plotCount <- length(involved_specimen)

    fig <- getSubplotsBySpecimen(CountryTerritoriesPlots, BCIPlots, IQRPlots, ScatterPlots, plotNrow = length(CountryTerritoriesPlots), print = print) %>%
      plotly::config(displayModeBar = FALSE)

    if (download) {
      fig <- g_getImageDownloader(fig, con, plotTitle = dlTitle, filters = filters, height = (P_HEIGHT * plotCount) + (100 * 2) + 65)
    }
  }

  fig <- fig %>%
    tagAppendAttributes(class = "fig-5-plot page-break")

  return(fig)
}
