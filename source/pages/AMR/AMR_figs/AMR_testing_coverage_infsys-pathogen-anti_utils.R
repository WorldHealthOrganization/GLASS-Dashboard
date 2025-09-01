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


xm_get_testing_coverage_infsys_pathogen_anti_data <- function(infsys, region) {
    ind_grp <- "AMR_TESTING_COVERAGE_BACT_PATH_ANTI"

    # columns to retrieve from the relay table
    columns <- c(
        "DIM_TIME",
        "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49",
        "DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE",
        "IND_CODE", "VALUE_NUMERIC"
    )

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    filter <- paste(ind_grp_filter, infsys_filter, sep = " and ")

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



xm_process_testing_coverage_infsys_pathogen_anti_data <- function(
    xm_data,
    grouping = "region"
) {
    xm_processed_data <- xm_data |>
        # Temporary patch to filter out broken data
        dplyr::filter(DIM_MEMBER_3_CODE != "0") |>
        as.data.table() |>
        data.table::dcast(
            DIM_TIME +
                DIM_GEO_CODE_ISO3 +
                DIM_GEO_CODE_M49 +
                DIM_MEMBER_1_CODE +
                DIM_MEMBER_2_CODE +
                DIM_MEMBER_3_CODE ~
                IND_CODE,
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
        dplyr::rename(
            "Year" = "DIM_TIME",
            "PathogenName" = "DIM_MEMBER_2_CODE",
            "AntibioticName" = "DIM_MEMBER_3_CODE"
        )

    return(xm_processed_data)
}



# Data utility functions ----------------------------------------------------------------------


format_testing_coverage_infsys_pathogen_anti_data <- function(xm_processed_data,
                                                              pathogen = NULL, antibiotic = NULL,
                                                              mapping = "R_CTA") {
    if (!is.null(pathogen) && !is.null(antibiotic)) {
        # Filter the data to just one pathogen at a time
        xm_processed_data <- xm_processed_data |>
            dplyr::filter(PathogenName == pathogen, AntibioticName == antibiotic)
    }

    # each 'mapping' represents one of the expected columns in the chart.
    # Each column requires slightly different data, so we format the data accordingly
    if (mapping == "R_CTA") {
        formatted_data <- xm_processed_data |>
            dplyr::select(Year, PathogenName, AntibioticName,
                Total = TCBPA_CTA_TOTAL, Total_Percent = TCBPA_CTA_TOTAL_PERCENT_ENROLLED,
                WithAST = TCBPA_CTA_WITHAST, WithAST_Percent = TCBPA_CTA_WITHAST_PERCENT_ENROLLED,
                WithAST_Report_Percent = TCBPA_CTA_REPORTS_BCI_PERCENT
            )
    } else if (mapping == "R_BCI") {
        formatted_data <- xm_processed_data |>
            dplyr::select(Year, PathogenName, AntibioticName,
                Total = TCBPA_BCI_TOTAL, Total_Percent = TCBPA_BCI_TOTAL_PERCENT,
                WithAST = TCBPA_BCI_WITHAST, WithAST_Percent = TCBPA_BCI_WITHAST_PERCENT
            )
    } else if (mapping == "R_IQR") {
        formatted_data <- xm_processed_data |>
            dplyr::select(Year, PathogenName, AntibioticName,
                "Min" = TCBPA_ISOLATEWITHASTPERMILLION_MIN, "Q1" = TCBPA_ISOLATEWITHASTPERMILLION_Q1,
                "Median" = TCBPA_ISOLATEWITHASTPERMILLION_MEDIAN, "Q3" = TCBPA_ISOLATEWITHASTPERMILLION_Q3,
                "Max" = TCBPA_ISOLATEWITHASTPERMILLION_MAX
            )
    } else if (mapping == "I_CTA") {
        region_mapping <- g_region_mapping |>
            mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

        formatted_data <- xm_processed_data |>
            # join with country data to get the country name
            dplyr::left_join(region_mapping, by = c("DIM_GEO_CODE_M49" = "GEO_CODE_M49")) |>
            dplyr::select(Year, PathogenName, AntibioticName,
                "CountryName" = "GEO_NAME_SHORT",
                "PerMillion" = TCBPA_IQRDF_ISOLATEWITHASTPERMILLION
            )

        return(formatted_data)
    }
}


# ---------------------------------------------------------------------------------------------



# Declare Queries on which pairing to show on the plot
getPathogenAntibioticPair <- function(cSpecimen) {
    if (cSpecimen == "BLOOD") {
        pathogenAntibioticPairList <- list(
            "Acinetobacter spp." = "Carbapenems",
            "Escherichia coli" = "Carbapenems",
            "Klebsiella pneumoniae" = "Carbapenems",
            "Salmonella spp." = "Fluoroquinolones",
            "Staphylococcus aureus" = "Methicillin resistance",
            "Escherichia coli" = "Third-generation cephalosporins",
            "Klebsiella pneumoniae" = "Third-generation cephalosporins",
            "Streptococcus pneumoniae" = "Penicillins"
        )
    } else if (cSpecimen == "STOOL") {
        pathogenAntibioticPairList <- list(
            "Salmonella spp." = "Fluoroquinolones",
            "Shigella spp." = "Third-generation cephalosporins"
        )
    } else if (cSpecimen == "UROGENITAL") {
        pathogenAntibioticPairList <- list(
            "Neisseria gonorrhoeae" = "Macrolides",
            "Neisseria gonorrhoeae" = "Third-generation cephalosporins"
        )
    } else if (cSpecimen == "URINE") {
        pathogenAntibioticPairList <- list(
            "Escherichia coli" = "Fluoroquinolones",
            "Klebsiella pneumoniae" = "Fluoroquinolones",
            "Escherichia coli" = "Sulfonamides and trimethoprim",
            "Klebsiella pneumoniae" = "Sulfonamides and trimethoprim",
            "Escherichia coli" = "Third-generation cephalosporins",
            "Klebsiella pneumoniae" = "Third-generation cephalosporins"
        )
    }
    return(pathogenAntibioticPairList)
}



testing_coverage_infsys_pathogen_anti_chart <- function(region_data, country_data,
                                                        selectedRegion = "All",
                                                        selectedSyndrome = "BLOOD",
                                                        windowWidth = 0, download = FALSE,
                                                        file = NULL, dlTitle = "",
                                                        yearRange = 2016:2020, print = FALSE,
                                                        isPDF = FALSE) {
    req(windowWidth)

    # Prepare a list to hold all the plots to be used on subplot later on
    CountryTerritoriesPlots <- list()
    BCIPlots <- list()
    IQRPlots <- list()
    ScatterPlots <- list()

    # Temp var
    cSpecimen <- selectedSyndrome

    # Get the queries of pathogen and antibiotic to iterate
    pathogenAntibioticPair <- getPathogenAntibioticPair(cSpecimen)
    pathogenPair <- names(pathogenAntibioticPair)
    AntibioticGroupPair <- pathogenAntibioticPair
    qYear <- yearRange


    all_specimens_cta_data <- format_testing_coverage_infsys_pathogen_anti_data(region_data, pathogen = NULL, antibiotic = NULL, mapping = "R_CTA")
    # Get the UpperBound of Y axis on plotly by calculating the value, by performing this it would make all the graph similar in the Y axis
    maxval <- max(c(all_specimens_cta_data$Total, all_specimens_cta_data$WithAST), na.rm = TRUE)
    ntick <- getNtick(maxval)
    ctpFigMaxBounds <- getUpperBounds(maxval, ntick)


    for (pairIdx in 1:length(pathogenPair)) {
        # Temp Var
        cPathogen <- pathogenPair[pairIdx]
        cAntibioticGroup <- AntibioticGroupPair[[pairIdx]]

        showXLabel <- (pairIdx == length(pathogenPair))
        if (isPDF) {
            showXLabel <- showXLabel | (pairIdx %% PDF_coverage_plot_split == 0)
        }

        showXTitle <- (windowWidth < 992) && showXLabel && download
        showLegend <- (download && pairIdx == 1) || (print && pairIdx == 1)
        # The space here is a hack to create margin between legends, since there aren't properties that could be used to space them around horizontally
        line2Label <- ifelse(print, "Reported AST for \n\u226580% of BCIs                      ", "Reported AST for \u226580% of BCIs                      ")

        plotId <- paste(cSpecimen, cPathogen, cAntibioticGroup, sep = "_")

        # Countries, territories and areas --------------------------------------

        cta_data <- format_testing_coverage_infsys_pathogen_anti_data(region_data,
            pathogen = cPathogen,
            antibiotic = cAntibioticGroup,
            mapping = "R_CTA"
        )

        # Format the Title to include linebreak incase it's too long
        if (nchar(cAntibioticGroup) > 24) {
            plotLabel <- stri_replace_last_fixed(str = cAntibioticGroup, pattern = " ", replacement = "<br>")
        } else {
            plotLabel <- cAntibioticGroup
        }

        cta_data <- cta_data |>
            dplyr::mutate(yAxis1HoverText = sprintf("Reported BCIs: n=%s<br>(%.1f%% of those enrolled in GLASS-AMR)", Total, Total_Percent)) |>
            dplyr::mutate(yAxis2HoverText = sprintf(
                "Reported AST for \u226580%% of BCIs: n=%s<br>(%.1f%% of those reporting BCIs;<br>%.1f%% of those enrolled in GLASS-AMR)",
                WithAST, WithAST_Report_Percent, WithAST_Percent
            ))

        # Generate plot by passing the value into Function on utils
        CTPfig <- createLinePlot(
            df = cta_data,
            xAxis = cta_data$Year,
            yAxis1 = cta_data$Total,
            yAxis2 = cta_data$WithAST,
            yAxis1HoverText = cta_data$yAxis1HoverText,
            yAxis2HoverText = cta_data$yAxis2HoverText,
            line1Label = "Reported BCIs                     ", # The space here is a hack to create margin between legends, since there aren't properties that could be used to space them around horizontally
            line1Color = "rgb(0,32,92)",
            line2Label = line2Label,
            line2Color = "rgb(242,104,41)",
            plotTitle = sprintf("<b>%s</b><br>(%s)", plotLabel, setPathogenNameItalic(cPathogen)),
            minBounds = 0,
            maxBounds = ctpFigMaxBounds,
            plotCount = length(pathogenPair),
            standOffs = -0.022,
            showXLabel = showXLabel,
            showLegend = showLegend,
            legendGroup = "group1",
            download = download,
            print = print,
            isPDF = isPDF
        )

        # Saving current iteration of the plot into the list
        CountryTerritoriesPlots[[plotId]] <- CTPfig

        # BCIs plots ------------------------------------------------------------


        bci_data <- format_testing_coverage_infsys_pathogen_anti_data(region_data,
            pathogen = cPathogen,
            antibiotic = cAntibioticGroup,
            mapping = "R_BCI"
        )

        # Get the UpperBound of Y axis on plotly by calculating the value,
        # by performing this it would make all the graph similar in the Y axis
        maxval <- max(c(bci_data$Total, bci_data$WithAST), na.rm = TRUE)
        ntick <- getNtick(maxval)
        bcisFigMaxBounds <- getUpperBounds(maxval, ntick)

        plotTitle <- paste0(cPathogen, "<br>", names(g_specimen_lookup[g_specimen_lookup == selectedSyndrome]))

        if (windowWidth < 1400) {
            yAxis2HoverTextTemplate <- "With AST: n=%s<br>(%.1f%% of %s<br>BCIs in %s)"
        } else {
            yAxis2HoverTextTemplate <- "With AST: n=%s<br>(%.1f%% of %s BCIs in %s)"
        }

        infsys_name <- names(g_specimen_lookup[g_specimen_lookup == selectedSyndrome])
        infsys_pathogen <- paste0(cPathogen, " ", infsys_name)

        bci_data <- bci_data |>
            mutate(
                yAxis1HoverText = sprintf(
                    "Total: n=%s<br>(%.1f%% of total %s BCIs in %s)",
                    formatBigNumber_V(Total), Total_Percent,
                    infsys_name, Year
                ),
                yAxis2HoverText = sprintf(
                    yAxis2HoverTextTemplate, formatBigNumber_V(WithAST),
                    WithAST_Percent, infsys_pathogen, Year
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
            plotTitle = "",
            minBounds = 0,
            maxBounds = bcisFigMaxBounds,
            plotCount = length(pathogenPair),
            showXLabel = showXLabel,
            showXTitle = showXTitle,
            showLegend = showLegend,
            legendGroup = "group2",
            download = download,
            print = print,
            isPDF = isPDF
        )

        # Saving current iteration of the plot into the list
        BCIPlots[[plotId]] <- BCIsfig

        # Boxplot with AST per 1M pop--------------------------------------------

        iqr_data <- format_testing_coverage_infsys_pathogen_anti_data(region_data,
            pathogen = cPathogen,
            antibiotic = cAntibioticGroup,
            mapping = "R_IQR"
        )

        # Get Q3 value and use it as a UpperBounds Limit, to focus the graph on the body of IQRPlots
        maxQ3Row <- iqr_data |> slice(which.max(Q3))
        ntick <- getNtick(maxQ3Row$Q3)
        IQRPlotMaxBounds <- getUpperBounds(maxQ3Row$Q3, ntick)


        # Generate plot by passing the value into Function on utils and saved it into list
        IQRFig <- createInterquartileLinePlot(
            df = iqr_data,
            xAxis = iqr_data$Year,
            minYBounds = 0,
            maxYBounds = IQRPlotMaxBounds,
            plotCount = length(pathogenPair),
            showXLabel = showXLabel,
            showXTitle = showXTitle,
            plotTitle = "",
            download = download,
            print = print,
            isPDF = isPDF
        )

        # Saving current iteration of the plot into the list
        IQRPlots[[plotId]] <- IQRFig %>% layout(yaxis = list(title = ""))

        # Scatter plots AST per1M pop------------------------------------------------

        iso_cta_data <- format_testing_coverage_infsys_pathogen_anti_data(country_data,
            pathogen = cPathogen,
            antibiotic = cAntibioticGroup,
            mapping = "I_CTA"
        )

        # Get the UpperBound of Y axis on plotly by calculating the value,
        # by performing this it would make all the graph similar in the Y axis
        maxIsoWithAST <- max(iso_cta_data$PerMillion %>% na.omit())

        ntick <- getNtick(maxIsoWithAST)
        scatterMaxBounds <- getUpperBounds(maxIsoWithAST, ntick)

        iso_cta_data <- iso_cta_data %>%
            mutate(hoverText = sprintf("%s %s BCIs with AST<br>per million population", formatBigNumber_V(round(PerMillion, 1)), PathogenName))

        # Generate plot by passing the value into Function on utils and saved it into list
        ScatterPlots[[plotId]] <- createMarkerPlot(iso_cta_data,
            xAxis = iso_cta_data$Year,
            yAxis = iso_cta_data$PerMillion,
            hoverTitle = paste(iso_cta_data$CountryName, iso_cta_data$Year, sep = ", "),
            hoverText = iso_cta_data$hoverText,
            minBounds = 0,
            maxBounds = scatterMaxBounds,
            plotCount = length(pathogenPair),
            showXLabel = showXLabel,
            showXTitle = showXTitle,
            plotTitle = "",
            download = download,
            print = print,
            isPDF = isPDF
        )
    }

    # pdf - uses variation on download/print impl
    if (isPDF) {
        cap <- PDF_coverage_plot_split
        count <- length(CountryTerritoriesPlots)

        iterations <- ceiling(count / cap)

        fig_list <- lapply(1:iterations, function(i) {
            lower_idx <- (cap * i) + 1 - cap
            upper_idx <- min((cap * i), count)

            specimenCTAPlots <- addEmptyHeaderFooterPlotOnList(CountryTerritoriesPlots[lower_idx:upper_idx])
            specimenBCIPlots <- addEmptyHeaderFooterPlotOnList(BCIPlots[lower_idx:upper_idx])
            specimenIQRPlots <- addEmptyHeaderFooterPlotOnList(IQRPlots[lower_idx:upper_idx])
            specimentScatterPlots <- addEmptyHeaderFooterPlotOnList(ScatterPlots[lower_idx:upper_idx])

            fig <- getSubplotsBySpecimen(specimenCTAPlots, specimenBCIPlots, specimenIQRPlots, specimentScatterPlots,
                plotNrow = length(specimenCTAPlots), print = print,
                isPDF = isPDF, pdfAdditionalPadding = (i == 1)
            ) %>%
                plotly::config(displayModeBar = FALSE)

            return(fig)
        })

        return(fig_list)
    }

    # Adding empty header to make sure that all plots are equally sized
    specimenCTAPlots <- addEmptyHeaderFooterPlotOnList(CountryTerritoriesPlots)
    specimenBCIPlots <- addEmptyHeaderFooterPlotOnList(BCIPlots)
    specimenIQRPlots <- addEmptyHeaderFooterPlotOnList(IQRPlots)
    specimentScatterPlots <- addEmptyHeaderFooterPlotOnList(ScatterPlots)

    # Pass in all the list into the utils function that would create a subplot in return
    if (download | print) {
        fig <- getSubplotsBySpecimen(specimenCTAPlots, specimenBCIPlots, specimenIQRPlots, specimentScatterPlots, plotNrow = length(specimenCTAPlots), print = print) %>%
            plotly::config(displayModeBar = FALSE)

        if (download) {
            plotCount <- length(pathogenPair)

            offset <- ifelse(plotCount == 1, 30, 0)

            filters <- list(
                "Infection type" = names(g_specimen_lookup[g_specimen_lookup == selectedSyndrome]),
                "Region" = selectedRegion
            )

            fig <- g_getImageDownloader(fig, file, plotTitle = dlTitle, filters = filters, height = (P_HEIGHT * plotCount) + (100 * 2) + 65 + offset)
        }
    } else {
        fig <- getSubplotsColumns(specimenCTAPlots, specimenBCIPlots, specimenIQRPlots, specimentScatterPlots)
    }

    return(fig)
}
