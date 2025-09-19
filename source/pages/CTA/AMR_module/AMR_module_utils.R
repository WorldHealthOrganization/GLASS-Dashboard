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


# Method to order dataframe based on Antibiotic Resistance Group
setResistantGroupOrder <- function(df) {
    groupingOrder <- c(
        "Aminoglycoside resistance",
        "Carbapenem resistance",
        "Third-generation cephalosporin resistance",
        "Fourth-generation cephalosporin resistance",
        "Fluoroquinolone resistance",
        "Macrolides resistance",
        "Penicillin resistance",
        "Polymyxin resistance",
        "Sulfonamides and trimethoprim resistance",
        "Tetracycline resistance"
    )

    df$AntibioticGroup <- factor(df$AntibioticGroup, levels = rev(unique(df$AntibioticGroup[order(match(df$AntibioticResistGroup, groupingOrder))])))
    df <- df %>% arrange(AntibioticGroup)

    return(df)
}


# Method to fill data frame with age group category
fillFrequencyDemographicsData <- function(df, cSpecimen, cGender, cOrigin, cAntibioticGroup, cPathogenName, cIso3) {
    df <- df %>%
        select(Iso3, Specimen, Year, AntibioticGroup, PathogenName, percentFrequency, agegroup, gender, origin, upper, lower) %>%
        complete(
            Year = g_amr_year_range,
            Iso3 = cIso3,
            gender = cGender,
            origin = cOrigin,
            PathogenName = cPathogenName,
            AntibioticGroup = cAntibioticGroup,
            Specimen = cSpecimen,
            agegroup = c("<1", "01<04", "05<14", "15<24", "25<34", "35<44", "45<54", "55<64", "65<74", "75<84", "85<"),
            fill = list(percentFrequency = 0, upper = 0, lower = 0)
        ) %>%
        distinct()

    return(df)
}

# Method to generate info UI for specimen infections
getSpecimenInfobox <- function(df, specimen, year = 2022, isPDF = FALSE) {
    totalBCIs <- NULL
    BCIsPerMillion <- NULL

    if (nrow(df) > 0) {
        totalBCIs <- df$totalBCIs
        BCIsPerMillion <- df$totalBCIsPerMillion
    } else {
        if (isPDF) {
            return(NULL)
        }
    }

    tagList(
        div(
            class = "info-box d-flex flex-column",
            div(
                class = "info-box-label", # style="font-weight:bold",
                sprintf(
                    "Total bacteriologically confirmed %s infections in %s",
                    tolower(names(g_specimen_lookup[g_specimen_lookup == specimen])), year
                )
            ),
            div(
                class = "info-box-value",
                if (is.null(totalBCIs)) {
                    "No data available"
                } else if (is.null(BCIsPerMillion)) {
                    sprintf("%s", totalBCIs)
                } else {
                    sprintf("%s (%.1f per million population)", formatBigNumber_V(totalBCIs), BCIsPerMillion)
                }
            )
        )
    )
}

# Method to generate info UI for pathogen infections with demographic age group
getDemographicsAgegroupInfoBox <- function(df, isSDG = FALSE) {
    dataDF <- df %>%
        filter(!is.na(InterpretableAST)) %>%
        group_by(AgeGrouping) %>%
        slice(which.max(TotalPathogenIsolates)) %>%
        ungroup() %>%
        group_by(AgeGrouping) %>%
        summarise(TotalPathogenIsolates = sum(TotalPathogenIsolates)) %>%
        ungroup() %>%
        complete(AgeGrouping = c("<1", "01<04", ">5", "Total", "UnkAge"), fill = list(TotalPathogenIsolates = NA))

    totalBCIs <- dataDF %>%
        filter(AgeGrouping == "Total") %>%
        select(TotalPathogenIsolates)

    suffix <- ""
    if (isSDG) {
        suffix <- sprintf("(%s - %s)", min(dataDF$Year, na.rm = TRUE), max(dataDF$Year, na.rm = TRUE))
    }

    tagList(
        div(
            class = "info-box d-flex flex-wrap justify-content-between",
            div(
                class = "col-3 d-flex flex-column",
                div(class = "info-box-label", "Total BCIs "),
                div(class = "info-box-label", HTML(suffix)),
                div(
                    class = "info-box-value",
                    sprintf("n = %s", formatBigNumber_V(sum(totalBCIs$TotalPathogenIsolates)))
                )
            )
        )
    )
}

getTotalBCIsBox <- function(totalValue, yearRange = NULL) {
    suffix <- ""
    if (!is.null(yearRange)) {
        suffix <- sprintf("(%s - %s)", min(yearRange, na.rm = TRUE), max(yearRange, na.rm = TRUE))
    }

    tagList(
        div(
            class = "info-box d-flex flex-wrap justify-content-between",
            div(
                class = "col-3 d-flex flex-column",
                div(class = "info-box-label", "Total BCIs "),
                div(class = "info-box-label", HTML(suffix)),
                div(
                    class = "info-box-value",
                    sprintf("n = %s", formatBigNumber_V(totalValue))
                )
            )
        )
    )
}


# Method to prepare data for SDG before being passed into table / plot
getSDGDemographicsCountData <- function(df, specimen, pathogenName, antibioticGroup) {
    countDF <- df %>%
        filter(Specimen == specimen, PathogenName == pathogenName, AntibioticGroup == antibioticGroup) %>%
        select(-c(AntibioticResistGroup)) %>%
        mutate(PercentResistant = ((coalesce(Resistant, 0) / (coalesce(InterpretableAST, 0)) * 100)))

    countDF %>%
        group_by(Iso3, Year, Specimen, PathogenName) %>%
        summarise(
            tgc_ab = sum(Antibiotic == "CTX" | Antibiotic == "CAZ" | Antibiotic == "CRO"),
            mt_ab = sum(Antibiotic == "OXA" | Antibiotic == "FOX")
        ) %>%
        ungroup()

    totalDF <- countDF %>%
        group_by(Iso3, Year, Specimen, PathogenName, Antibiotic, AntibioticGroup) %>%
        summarise(
            AgeGrouping = "Total",
            DemographicsOrigin = "Total",
            TotalPathogenIsolates = sum(TotalPathogenIsolates, na.rm = TRUE),
            NumSampledPatients = sum(NumSampledPatients, na.rm = TRUE),
            InterpretableAST = sum(InterpretableAST, na.rm = TRUE),
            Resistant = sum(Resistant, na.rm = TRUE)
        ) %>%
        ungroup() %>%
        mutate(PercentResistant = ((coalesce(Resistant, 0) / (coalesce(InterpretableAST, 0)) * 100)))

    countDF <- lapply(1:nrow(totalDF), function(x) {
        countDF %>% filter(Year == totalDF[x, ]$Year, Antibiotic == totalDF[x, ]$Antibiotic)
    }) %>% bind_rows()

    countDF <- rbind(countDF, totalDF)

    return(countDF)
}

# Method to generate SDG table UI
getSDGDemographicsAgegroupTable <- function(df, isPDF = FALSE) {
    demograpicsCountTableCell <- lapply(min(df$Year):max(df$Year), function(x) {
        demographicsYearDF <- df %>% filter(Year == x)

        demographicsYearDF <- demographicsYearDF %>%
            select(AgeGrouping, InterpretableAST, PercentResistant, percentageTotal)

        demographicsYearDF <- demographicsYearDF %>%
            complete(
                AgeGrouping = c("<1", "01<04", ">5", "Total"),
                fill = list(
                    InterpretableAST = NA,
                    percentageTotal = NA,
                    PercentResistant = 0
                )
            )

        totalDemographicsDF <- demographicsYearDF %>% filter(AgeGrouping == "Total")
        lessThan1YearAge <- demographicsYearDF %>% filter(AgeGrouping == "<1")
        between1YearAnd5YearAge <- demographicsYearDF %>% filter(AgeGrouping == "01<04")
        moreThan5YearAge <- demographicsYearDF %>% filter(AgeGrouping == ">5")

        tags$tr(
            tags$td(x),
            if (!is.na(totalDemographicsDF$InterpretableAST) && totalDemographicsDF$InterpretableAST != 0) {
                tags$td(sprintf("%s (%.1f)", formatBigNumber_V(totalDemographicsDF$InterpretableAST), totalDemographicsDF$percentageTotal))
            } else {
                tags$td("-")
            },
            tags$td(sprintf("%s", formatBigNumber_V(lessThan1YearAge$InterpretableAST, treatZeroAsNA = TRUE))),
            tags$td(sprintf("%s", formatBigNumber_V(between1YearAnd5YearAge$InterpretableAST, treatZeroAsNA = TRUE))),
            tags$td(sprintf("%s", formatBigNumber_V(moreThan5YearAge$InterpretableAST, treatZeroAsNA = TRUE)))
        )
    })

    tagList(
        div(
            class = "cta-amr-table-margin",
            tags$table(
                class = "cta-amr-table",
                tags$thead(
                    tags$tr(
                        tags$th(class = "th-padding", ""),
                        tags$th(colspan = "4", style = "text-align: center", "BCIs with AST")
                    ),
                    tags$tr(
                        style = "text-align: left;",
                        tags$th(width = "15%", "Year"),
                        tags$th(width = ifelse(isPDF, "18%", "21.25%"), "Total (n (%))"),
                        tags$th(width = ifelse(isPDF, "20%", "21.25%"), "< 1 year of age (n)"),
                        tags$th(width = ifelse(isPDF, "26%", "21.25%"), "\u2265 1 and < 5 years of age (n)"),
                        tags$th(width = ifelse(isPDF, "21%", "21.25%"), "\u2265 5 years of age (n)")
                    )
                ),
                tags$tbody(
                    demograpicsCountTableCell
                )
            )
        )
    )
}

# Method to generate SDG plot
getSDGDemographicsAgegroupPlot <- function(df, legendCategory, isDownload = FALSE, isPDF = FALSE) {
    tmpDF <- df %>% filter(AgeGrouping == "Total")

    tmpDF <- tmpDF[!is.na(tmpDF$PercentResistant), ] %>%
        filter(InterpretableAST >= 10)

    if (nrow(tmpDF) == 0) {
        if (isPDF) {
            return(NULL)
        }

        percentageResistPlot <-
            createNotAvailablePlot(ml = 0, mr = 0, mt = 15) %>% plotly::config(
                displayModeBar = FALSE
            )
        return(percentageResistPlot)
    }


    tmpDF <- tmpDF %>%
        mutate(lowerErrBar = PercentResistant - lower, upperErrBar = upper - PercentResistant)

    tmpDF$AgeGrouping <- factor(tmpDF$AgeGrouping, levels = c("Total", "<1", "01<04", ">5"))

    ctaLookupDF <- EI_Countrydta %>% select(Iso3, CountryTerritoryArea)

    tmpDF <- merge(tmpDF, ctaLookupDF, by = c("Iso3"))

    tmpDF <- tmpDF %>% mutate(LegendText = case_when(
        AgeGrouping == "Total" ~ "Total BCIs"
    ))

    tmpDF <- tmpDF %>% mutate(
        HoverContent = ifelse(
            InterpretableAST != 0,
            sprintf("Resistant BCIs: %s/%s (%.1f%% [95%% CI: %.1f-%.1f])", formatBigNumber_V(Resistant), formatBigNumber_V(DenominatorResistant), PercentResistant, lower, upper),
            "Not Available"
        )
    )

    maxBounds <- getUpperBounds(max(tmpDF$upper, na.rm = TRUE), 20)
    if (maxBounds == 0) {
        maxBounds <- 20
    }
    tickVals <- pretty(c(0, maxBounds))

    TICK_FONTSIZE <- ifelse(isDownload, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

    margin_list <- list(pad = 10)

    plot_height <- NULL
    if (isPDF) {
        plot_height <- P_PDF_PLOT_H
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        margin_list <- list(pad = 10, t = 5)
    }

    # Zip download requires hex code
    tick_color <- ifelse(isDownload, "#00205C", g_primaryColour)

    percentageResistPlot <- plot_ly(tmpDF,
        x = ~Year,
        y = ~PercentResistant,
        color = ~AgeGrouping,
        colors = names(legendCategory),
        type = "scatter",
        mode = "lines",
        height = plot_height,
        error_y = ~ list(
            type = "data",
            array = upperErrBar,
            arrayminus = lowerErrBar,
            color = tick_color,
            symmetric = FALSE,
            thickness = 1,
            width = 0
        ),
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(
            title = sprintf("%s (%s) - %s", tmpDF$CountryTerritoryArea, tmpDF$Year, tmpDF$LegendText),
            content = tmpDF$HoverContent
        ),
        showlegend = FALSE
    ) %>%
        layout(
            shapes = list(
                layer = "below",
                type = "rect",
                x0 = 0,
                x1 = 1,
                y0 = 0,
                y1 = 1,
                xref = "paper",
                yref = "paper",
                line = list(
                    color = "#9FA0A1",
                    width = 1
                )
            ),
            margin = margin_list,
            yaxis = list(
                title = list(
                    text = "Percentage (%)",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = 20
                ),
                range = c(0, maxBounds),
                tickmode = "array",
                tickvals = tickVals,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            ),
            xaxis = list(
                title = list(
                    text = "Year",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = 20
                ),
                showgrid = FALSE,
                range = c((min(tmpDF$Year) - 0.2), (max(tmpDF$Year) + 0.2)),
                tickmode = "array",
                tickvals = min(tmpDF$Year):max(tmpDF$Year),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = TRUE
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)
}

# Method to generate section of SDG Plot
getSDGDemographicsAgegroupPlotSection <- function(df, plotTitle, chartFootnote = NULL, isPDF = FALSE) {
    # set legend category
    legendCategory <- setNames("Total BCIs", g_primaryColour)

    # get Plot
    percentageResistPlot <- getSDGDemographicsAgegroupPlot(df, legendCategory, isPDF = isPDF)
    if (isPDF) {
        if (is.null(percentageResistPlot)) {
            return(NULL)
        }
    }


    # return UI element
    tagList(
        div(
            class = "d-flex flex-column cta-amr-plot-margin",
            div(
                class = "cta-plot-header",
                HTML(plotTitle)
            ),
            # legendElements,
            percentageResistPlot,
            if (!is.null(chartFootnote)) {
                div(
                    style = "margin-top: 15px; text-align: justify", class = "report-footnote",
                    chartFootnote
                )
            }
        )
    )
}

# Method to calculate table data for [Resistance to individual microbials (2020)]
getDemographicsAgegroupTableData <- function(df, resistGroup, antibioticGroup) {

    tmpDF <- df %>%
        filter(antibiotic == antibioticGroup) %>%
        select(
            antibiotic,
            AntibioticResistGroup,
            AgeGrouping,
            TotalPathogenIsolates,
            InterpretableAST,
            percentageTotal
        ) %>%
        complete(
            antibiotic = antibioticGroup,
            AntibioticResistGroup = resistGroup,
            AgeGrouping = c("<1", "01<04", ">5", "Total"),
            fill = list(
                TotalPathogenIsolates = NA,
                InterpretableAST = NA,
                percentageTotal = NA
            )
        )

    return(tmpDF)
}

getCompleteResistGroupPair <- function(specimen, pathogenName) {
    if (specimen == "BLOOD") {
        if (pathogenName == "Acinetobacter spp.") {
            resistanceGroup <- list(
                "Aminoglycoside resistance" = c("Amikacin", "Gentamicin"),
                "Carbapenem resistance" = c("Doripenem", "Imipenem", "Meropenem"),
                "Polymyxin resistance" = c("Colistin"),
                "Tetracycline resistance" = c("Minocycline", "Tigecycline")
            )
        } else if (pathogenName == "Escherichia coli") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fourth-generation cephalosporin resistance" = c("Cefepime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin"),
                "Penicillin resistance" = c("Ampicillin"),
                "Polymyxin resistance" = c("Colistin"),
                "Sulfonamides and trimethoprim resistance" = c("Co-trimoxazole")
            )
        } else if (pathogenName == "Klebsiella pneumoniae") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fourth-generation cephalosporin resistance" = c("Cefepime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin"),
                "Polymyxin resistance" = c("Colistin"),
                "Sulfonamides and trimethoprim resistance" = c("Co-trimoxazole")
            )
        } else if (pathogenName == "Salmonella spp.") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin")
            )
        } else if (pathogenName == "Streptococcus pneumoniae") {
            resistanceGroup <- list(
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Cefotaxime"),
                "Penicillin resistance" = c("Oxacillin", "Penicillin G"),
                "Sulfonamides and trimethoprim resistance" = c("Co-trimoxazole")
            )
        }
    } else if (specimen == "STOOL") {
        if (pathogenName == "Salmonella spp.") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin")
            )
        } else if (pathogenName == "Shigella spp.") {
            resistanceGroup <- list(
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin"),
                "Macrolide resistance" = c("Azithromycin")
            )
        }
    } else if (specimen == "UROGENITAL") {
        if (pathogenName == "Neisseria gonorrhoeae") {
            resistanceGroup <- list(
                "Aminoglycoside resistance" = c("Gentamicin", "Spectinomycin"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Cefixime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin"),
                "Macrolide resistance" = c("Azithromycin")
            )
        }
    } else if (specimen == "URINE") {
        if (pathogenName == "Escherichia coli") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fourth-generation cephalosporin resistance" = c("Cefepime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin"),
                "Penicillin resistance" = c("Ampicillin"),
                "Polymyxin resistance" = c("Colistin"),
                "Sulfonamides and trimethoprim resistance" = c("Co-trimoxazole")
            )
        } else if (pathogenName == "Klebsiella pneumoniae") {
            resistanceGroup <- list(
                "Carbapenem resistance" = c("Doripenem", "Ertapenem", "Imipenem", "Meropenem"),
                "Third-generation cephalosporin resistance" = c("Ceftriaxone", "Ceftazidime", "Cefotaxime"),
                "Fourth-generation cephalosporin resistance" = c("Cefepime"),
                "Fluoroquinolone resistance" = c("Ciprofloxacin", "Levofloxacin"),
                "Polymyxin resistance" = c("Colistin"),
                "Sulfonamides and trimethoprim resistance" = c("Co-trimoxazole")
            )
        }
    }

    return(resistanceGroup)
}

# Method to generate table UI for [Resistance to individual microbials (2020)]
getDemographicsAgegroupTable <- function(
    xm_data,
    specimen,
    pathogenName,
    isPDF = FALSE
) {
    completeResistGroup <- getCompleteResistGroupPair(specimen, pathogenName)
    allAvailableResistGroup <- names(completeResistGroup)

    demographicsCells <- lapply(allAvailableResistGroup, function(resistGroup) {
        resistSubheader <- list(
            tags$tr(
                class = "table-subheader",
                tags$td(colspan = 5, resistGroup)
            )
        )

        availableAntibiotics <- completeResistGroup[[resistGroup]] %>% sort()
        antibiotic_xm <- xm_data %>%
            filter(antibiotic %in% availableAntibiotics) %>%
            mutate(AntibioticResistGroup = resistGroup)

        demograpicsCountTableCell <- lapply(
            availableAntibiotics,
            function(antibioticGroup) {
                resDF <- getDemographicsAgegroupTableData(
                    antibiotic_xm,
                    resistGroup,
                    antibioticGroup
                )

                total <- (resDF %>%
                    filter(AgeGrouping == "Total"))$InterpretableAST
                percentageTotal <- (resDF %>%
                    filter(AgeGrouping == "Total"))$percentageTotal
                lessThan1YearAge <- (resDF %>%
                    filter(AgeGrouping == "<1"))$InterpretableAST
                between1YearAnd5YearAge <- (resDF %>%
                    filter(AgeGrouping == "01<04"))$InterpretableAST
                moreThan5YearAge <- (resDF %>%
                    filter(AgeGrouping == ">5"))$InterpretableAST

                tags$tr(
                    tags$td(antibioticGroup),
                    if (!is.na(total) && length(total) > 0 && total != 0) {
                        tags$td(sprintf(
                            "%s (%.1f)",
                            formatBigNumber_V(total),
                            percentageTotal
                        ))
                    } else {
                        tags$td("-")
                    },
                    tags$td(sprintf(
                        "%s",
                        formatBigNumber_V(
                            lessThan1YearAge,
                            treatZeroAsNA = TRUE
                        )
                    )),
                    tags$td(sprintf(
                        "%s",
                        formatBigNumber_V(
                            between1YearAnd5YearAge,
                            treatZeroAsNA = TRUE
                        )
                    )),
                    tags$td(sprintf(
                        "%s",
                        formatBigNumber_V(
                            moreThan5YearAge,
                            treatZeroAsNA = TRUE
                        )
                    ))
                )
            }
        )

        append(resistSubheader, demograpicsCountTableCell)
    })

    tagList(
        div(
            class = "cta-amr-table-margin",
            tags$table(
                class = "cta-amr-table",
                tags$thead(
                    tags$tr(
                        tags$th(class = "th-padding", ""),
                        tags$th(
                            colspan = "4",
                            style = "text-align: center",
                            "BCIs with AST"
                        )
                    ),
                    tags$tr(
                        style = "text-align: left;",
                        tags$th(width = "15%", "Antibiotic"),
                        tags$th(
                            width = ifelse(isPDF, "15.5%", "21.25%"),
                            "Total (n (%))"
                        ),
                        tags$th(
                            width = ifelse(isPDF, "20%", "21.25%"),
                            "< 1 year of age (n)"
                        ),
                        tags$th(
                            width = ifelse(isPDF, "28.25%", "21.25%"),
                            "\u2265 1 and < 5 years of age (n)"
                        ),
                        tags$th(
                            width = ifelse(isPDF, "21.25%", "21.25%"),
                            "\u2265 5 years of age (n)"
                        )
                    )
                ),
                tags$tbody(
                    demographicsCells
                )
            )
        )
    )
}

# Method to get plot for [Resistance to individual microbials (2020)]
getDemographicsAgeGroupPlot <- function(xm_data, legendCategory, isDownload = FALSE, isPDF = FALSE) {
    tmpDF <- xm_data %>%
        filter(AgeGrouping == "Total") %>%
        filter(InterpretableAST >= 10)

    if (nrow(tmpDF) == 0) {
        percentageResistPlot <-
            createNotAvailablePlot(ml = 0, mr = 0, mt = 15) %>% plotly::config(
                displayModeBar = FALSE
            )
        return(percentageResistPlot)
    }

    tmpDF <- tmpDF %>%
        mutate(lowerErrBar = percentage - lower, upperErrBar = upper - percentage)


    # Set order
    tmpDF$AgeGrouping <- factor(tmpDF$AgeGrouping, levels = rev(c("Total", "<1", "01<04", ">5")))

    # Get CTAs Name
    ctaLookupDF <- EI_Countrydta %>% select(Iso3, CountryTerritoryArea)
    tmpDF <- merge(tmpDF, ctaLookupDF, by = c("Iso3"))

    # get text for hover
    tmpDF <- tmpDF %>% mutate(
        LegendText = case_when(
            AgeGrouping == "Total" ~ "Total BCIs"
        )
    )

    tmpDF <- tmpDF %>% mutate(
        HoverContent = sprintf(
            "Resistant BCIs: %s/%s (%.1f%% [95%% CI: %.1f-%.1f])",
            formatBigNumber_V(Resistant),
            formatBigNumber_V(InterpretableAST),
            percentage,
            lower,
            upper
        )
    )

    maxBounds <- getUpperBounds(max(tmpDF$upper, na.rm = TRUE), 20)
    if (maxBounds == 0) {
        maxBounds <- 20
    }
    tickVals <- pretty(c(0, maxBounds))

    TICK_FONTSIZE <- ifelse(isDownload, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

    margin_list <- list(pad = 10)

    if (isPDF) {
        # Adjusts sizes and padding for pdf cases
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE - 1
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        margin_list <- list(pad = 10, t = 5)
    }

    antibioticOrder <- sort(tmpDF$antibiotic, decreasing = TRUE)
    tmpDF$antibiotic <- factor(tmpDF$antibiotic, antibioticOrder)

    # Generates plot height based on number of rows, adds additional padding for the footer
    plot_height <- ifelse(isPDF, 15, 60) * length(unique(tmpDF$antibiotic)) +
        (240 / length(unique(tmpDF$antibiotic)))

    percentageResistPlot <- plot_ly(tmpDF,
        x = ~percentage,
        y = ~antibiotic,
        color = ~AgeGrouping,
        colors = rev(names(legendCategory)),
        height = plot_height,
        type = "bar",
        error_x = ~ list(
            type = "data",
            array = upperErrBar,
            arrayminus = lowerErrBar,
            color = "#818386",
            symmetric = FALSE,
            thickness = 2,
            width = 0
        ),
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(
            title = sprintf("%s (%s) - %s", tmpDF$CountryTerritoryArea, tmpDF$Year, tmpDF$LegendText),
            content = tmpDF$HoverContent
        ),
        showlegend = FALSE
    ) %>%
        layout(
            hovermode = "y",
            bargroupgap = 0,
            bargap = 0.35,
            barmode = "group",
            shapes = list(
                layer = "below",
                type = "rect",
                x0 = 0,
                x1 = 1,
                y0 = 0,
                y1 = 1,
                xref = "paper",
                yref = "paper",
                line = list(
                    color = "#9FA0A1",
                    width = 1
                )
            ),
            margin = margin_list,
            yaxis = list(
                showgrid = FALSE,
                title = list(
                    text = "", font = list(size = 0) #
                ),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = TRUE
            ),
            xaxis = list(
                title = list(
                    text = "Percentage (%)",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = ifelse(isPDF, 0, 20)
                ),
                range = c(0, maxBounds),
                tickmode = "array",
                tickvals = tickVals,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)

    return(percentageResistPlot)
}

# Method to get UI section plot for [Resistance to individual microbials (2020)]
getDemographicsAgegroupPlotSection <- function(df, plotTitle, isPDF = FALSE) {
    # legendCategory = c(g_primaryColour = "Total BCIs")
    legendCategory <- setNames("Total BCIs", g_primaryColour)

    # legendElements <- generateHorizontalLegends(legendCategory)
    df <- setResistantGroupOrder(df)

    percentageResistPlot <- getDemographicsAgeGroupPlot(df, legendCategory, isPDF = isPDF)

    tagList(
        div(
            class = "d-flex flex-column cta-amr-plot-margin",
            div(
                class = "cta-plot-header",
                HTML(plotTitle)
            ),
            # legendElements,
            percentageResistPlot,
            div(
                style = "margin-top: 15px; text-align: justify;", class = "report-footnote",
                "Percentages are calculated considering total BCIs with AST. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown)."
            )
        )
    )
}

# Method to get freq data for [Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
setFrequencyPathogenOrder <- function(df, specimen, reactiveData) {
    freqDF <- df %>%
        mutate(
            PathogenLabel = setPathogenNameItalic_V(PathogenName)
        )

    # saving reactive data to be used for ordering the resist plot
    reactiveData$frequencyOrder <- unique(freqDF$PathogenLabel)[order(freqDF$percentFrequency, decreasing = TRUE)]
    freqDF$PathogenLabel <- factor(freqDF$PathogenLabel, levels = reactiveData$frequencyOrder)

    freqDF <- freqDF %>% arrange(PathogenLabel)

    return(freqDF)
}

# Method to get freq plot for [Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
getFrequencyPathogenPlot <- function(df, specimenName = "", barColors, mt = 0, plotTitle = "", isDownload = FALSE, isPDF = FALSE) {
    pathogenOder <- levels(df$PathogenLabel)
    if (nrow(df) == 0) {
        percentageResistPlot <-
            createNotAvailablePlot(ml = 0, mr = 0, mt = mt) %>% plotly::config(
                displayModeBar = FALSE
            )
        return(percentageResistPlot)
    }

    # get CTAs name for hover
    ctaLookupDF <- EI_Countrydta %>% select(Iso3, CountryTerritoryArea)
    df <- merge(df, ctaLookupDF, by = c("Iso3"))

    df <- df %>%
        mutate(lowerErrBar = percentFrequency - lower, upperErrBar = upper - percentFrequency)

    maxRange <- max(df$upper) * 1.1

    TICK_FONTSIZE <- ifelse(isDownload, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

    colorDF <- data.frame(HexColor = names(barColors), PathogenLabel = unname(barColors))

    df <- merge(df, colorDF, by = c("PathogenLabel"))

    plot_height <- (nrow(df) * 75) + 64 + mt
    plot_width <- NULL
    if (isPDF) {
        plot_height <- (nrow(df) * 25) + 20 + mt
        plot_width <- 640 # "100%"
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE - 3
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
    }

    df$PathogenLabel <- factor(df$PathogenLabel, levels = rev(pathogenOder))

    frequencyPlot <- plot_ly(df,
        x = ~percentFrequency,
        y = ~PathogenLabel,
        marker = ~ list(color = HexColor),
        height = plot_height,
        type = "bar",
        showlegend = FALSE,
        error_x = ~ list(
            type = "data",
            array = upperErrBar,
            arrayminus = lowerErrBar,
            color = "#818386",
            symmetric = FALSE,
            thickness = 1,
            width = 0
        ),
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = AXES_TITLE_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(
            title = sprintf("%s (%s)", df$CountryTerritoryArea, df$Year),
            content = sprintf(
                "%s (95%% CI: %s-%s) %s<br>%s BCIs per 100 000 tested patients",
                formatBigNumber_V(round(df$percentFrequency, digits = 1)),
                formatBigNumber_V(round(df$lower, digits = 1)),
                formatBigNumber_V(round(df$upper, digits = 1)),
                setPathogenNameItalic_V(df$PathogenName), specimenName
            )
        )
    ) %>%
        layout(
            width = plot_width,
            hovermode = "y",
            shapes = list(
                layer = "below",
                type = "rect",
                x0 = 0,
                x1 = 1,
                y0 = 0,
                y1 = 1,
                xref = "paper",
                yref = "paper",
                line = list(
                    color = "#9FA0A1",
                    width = 1
                )
            ),
            margin = list(
                pad = 10,
                t = mt
            ),
            yaxis = list(
                title = list(text = ""),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                showgrid = FALSE,
                fixedrange = TRUE
            ),
            xaxis = list(
                title = list(
                    text = "Number per 100 000 tested patients",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = 20
                ),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                range = c(0, maxRange)
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)

    return(frequencyPlot)
}

# Method to get UI section for [Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
getFrequencyPathogenPlotSection <- function(df, specimenName = "", reactiveData, showPathogenFootnote, isPDF = FALSE) {
    tmpDF <- setFrequencyPathogenOrder(df, specimen, reactiveData)
    barColors <- getFrequencyColorCategory(reactiveData$frequencyOrder)

    frequencyPlot <- getFrequencyPathogenPlot(tmpDF, specimenName, barColors, isPDF = isPDF)

    tagList(
        # frequencyPlot,
        div(
            id = "freq-pathogen-plotly-container",
            frequencyPlot
        ),
        if (showPathogenFootnote) {
            div(
                style = "margin-top: 15px; text-align: justify;", class = "report-footnote",
                "Bacterial pathogens are arranged in descending order of frequency per 100 000 tested patients."
            )
        }
    )
}

# Method to get freq data for [Frequency of drug resistant bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
setFrequencyResistantOrder <- function(df, reactiveData) {
    freqDF <- df %>% mutate(
        AbTargets = sprintf("%s_%s", PathogenName, AntibioticGroup),
        PathogenLabel = setPathogenNameItalic_V(PathogenName)
    )

    # ordering data from the reactive value saved by freq pathogen plot
    freqDF$AbTargets <- factor(freqDF$AbTargets, levels = unique(freqDF$AbTargets)[order(match(freqDF$PathogenLabel, reactiveData$frequencyOrder), -freqDF$percentFrequency, decreasing = TRUE)])
    freqDF <- freqDF[order(freqDF$AbTargets), ]

    freqDF$PathogenLabel <- factor(freqDF$PathogenLabel, levels = reactiveData$frequencyOrder)
    freqDF <- freqDF %>% arrange(PathogenLabel)

    return(freqDF)
}

# Method to get freq plot for [Frequency of drug resistant bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
getFrequencyResistantPlot <- function(df, specimenName = "", barColors, mt = 0, plotTitle = "", isDownload = FALSE, isPDF = FALSE) {
    if (nrow(df) == 0) {
        percentageResistPlot <-
            createNotAvailablePlot(ml = 0, mr = 0, mt = mt) %>% plotly::config(
                displayModeBar = FALSE
            )
        return(percentageResistPlot)
    }

    # get CI calculation for plotly
    tmpDF <- df %>%
        mutate(
            lowerErrBar = percentFrequency - lower,
            upperErrBar = upper - percentFrequency
        )

    # get CTAs name for hover
    ctaLookupDF <- EI_Countrydta %>% select(Iso3, CountryTerritoryArea)
    tmpDF <- merge(tmpDF, ctaLookupDF, by = c("Iso3"))

    # set max bounds for plot
    maxRange <- max(tmpDF$upper) * 1.1

    tmpDF$AntibioticGroup[tmpDF$AntibioticGroup == "Methicillin"] <- "Methicillin resistance"

    TICK_FONTSIZE <- ifelse(isDownload, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

    colorDF <- data.frame(HexColor = names(barColors), PathogenLabel = unname(barColors))

    tmpDF <- merge(tmpDF, colorDF, by = c("PathogenLabel"))

    plot_height <- (30 * nrow(tmpDF)) + 64 + mt
    plot_width <- NULL
    if (isPDF) {
        plot_height <- (10 * nrow(tmpDF)) + 32 + mt
        plot_width <- 640
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE - 3
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
    }

    frequencyPlot <- plot_ly(tmpDF,
        x = ~percentFrequency,
        y = ~AbTargets,
        marker = ~ list(color = HexColor),
        height = plot_height,
        type = "bar",
        showlegend = FALSE,
        error_x = ~ list(
            type = "data",
            array = upperErrBar,
            arrayminus = lowerErrBar,
            color = "#818386",
            symmetric = FALSE,
            thickness = 1,
            width = 0
        ),
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            ),
            align = "left"
        ),
        hovertemplate = getHoverTemplate(
            title = sprintf("%s (%s)", tmpDF$CountryTerritoryArea, tmpDF$Year),
            content = sprintf(
                "%s (95%% CI: %s-%s) %s resistant<br>%s %s <br>BCIs per 100 000 tested patients",
                formatBigNumber_V(round(tmpDF$percentFrequency, digits = 1)),
                formatBigNumber_V(round(tmpDF$lower, digits = 1)),
                formatBigNumber_V(round(tmpDF$upper, digits = 1)),
                tmpDF$AntibioticGroup, setPathogenNameItalic_V(tmpDF$PathogenName), specimenName
            )
        )
    ) %>%
        layout(
            width = plot_width,
            hovermode = "y",
            shapes = list(
                layer = "below",
                type = "rect",
                x0 = 0,
                x1 = 1,
                y0 = 0,
                y1 = 1,
                xref = "paper",
                yref = "paper",
                line = list(
                    color = "#9FA0A1",
                    width = 1
                )
            ),
            margin = list(
                pad = 10,
                t = mt
            ),
            yaxis = list(
                title = list(text = ""),
                showgrid = FALSE,
                tickmode = "array",
                tickvals = tmpDF$AbTargets,
                ticktext = tmpDF$AntibioticGroup,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                categoryorder = "array",
                categoryarray = sort(tmpDF$AbTargets),
                fixedrange = TRUE
            ),
            xaxis = list(
                title = list(
                    text = "Number per 100 000 tested patients",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = 20
                ),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                range = c(0, maxRange)
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)

    return(frequencyPlot)
}

# Method to map colors for [Frequency of drug-resistant BCIs (2020)] section
getFrequencyColorCategory <- function(category) {
    if (length(category) == 0) {
        return(NULL)
    }
    barColors <- c(
        "#00205C",
        "#009ADE",
        "#7EBB00",
        "#5B118B",
        "#FF681E",
        "#A71D8E"
    )

    colorLookup <- category
    names(colorLookup) <- barColors[1:length(category)]

    return(colorLookup)
}

# method to generate UI for [Frequency of drug resistant bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients]
getFrequencyResistantPlotSection <- function(df, specimenName, reactiveData, showPathogenFootnote, isPDF = FALSE) {
    freqDF <- setFrequencyResistantOrder(df, reactiveData)

    availablePathogen <- unique(freqDF$PathogenLabel)

    barColors <- getFrequencyColorCategory(availablePathogen)

    plotLegends <- generateHorizontalLegends(barColors)

    frequencyPlot <- getFrequencyResistantPlot(freqDF, specimenName, barColors, isPDF = isPDF)

    tagList(
        div(
            style = sprintf("margin: %spx 0", ifelse(isPDF, 10, 30)),
            plotLegends
        ),
        div(
            id = "freq-resistance-plotly-container",
            frequencyPlot
        ),
        div(
            style = "margin-top: 15px !important; text-align: justify", class = "report-footnote",
            if (showPathogenFootnote) {
                tags$p(
                    "Within each bacterial pathogen - arranged in descending order of frequency per 100 000 tested patients -
                     drug-resistant bacterial pathogens are arranged in descending order of frequency per 100 000 tested patients.
                    "
                )
            } else {
                tags$p("
                        Drug-resistant bacterial pathogens are arranged in descending order of frequency per 100 000 tested patients.
                    ")
            },
            tags$p(
                "Frequency observations per 100,000 tested patients based on < 10 BCIs with AST, are excluded from the plot."
            )
        )
    )
}


# method to set input for all available pathogen antibiotic pair combination for [Frequency of drug-resistant BCIs by patient demographics and infection origin (2020)]
prepareFrequencySelectedFilter <- function(df, specimen, isSDG = FALSE) {
    if (is.null(df)) {
        return(NULL)
    }

    tmpDF <- df %>% filter(Specimen == specimen)

    # Either Blood or Urine only
    if (specimen == "URINE") {
        tmpDF <- tmpDF %>% filter(
            ((AntibioticGroup == "Cefotaxime" & PathogenName == "Escherichia coli") |
                (AntibioticGroup == "Ciprofloxacin" & PathogenName == "Escherichia coli") |
                (AntibioticGroup == "Co-trimoxazole" & PathogenName == "Escherichia coli") |
                (AntibioticGroup == "Cefotaxime" & PathogenName == "Klebsiella pneumoniae") |
                (AntibioticGroup == "Ciprofloxacin" & PathogenName == "Klebsiella pneumoniae") |
                (AntibioticGroup == "Co-trimoxazole" & PathogenName == "Klebsiella pneumoniae")
            )
        )
    } else {
        if (isSDG) {
            tmpDF <- tmpDF %>% filter(
                AntibioticGroup %in% c("Methicillin", "Third-generation cephalosporins")
            )
        } else {
            tmpDF <- tmpDF %>% filter(
                ((AntibioticGroup == "Meropenem" & PathogenName == "Acinetobacter spp.") |
                    (AntibioticGroup == "Meropenem" & PathogenName == "Escherichia coli") |
                    (AntibioticGroup == "Meropenem" & PathogenName == "Klebsiella pneumoniae") |
                    (AntibioticGroup == "Cefotaxime" & PathogenName == "Klebsiella pneumoniae") |
                    (AntibioticGroup == "Cefotaxime" & PathogenName == "Escherichia coli")
                )
            )
        }
    }

    return(tmpDF)
}

# method to get individual plot by gender, age, origin aggregation
getFrequencyDemographicPlot <- function(df, iso3, specimen, gender, origin, pathogenName, antibioticGroup, barColor, isReversed = FALSE, maxBounds = 100, isDownload = FALSE, isPDF = FALSE) {
    # all of the female plot are flipped, hence we should set the range from the maximum bounds to 0
    if (isReversed) {
        xAxisRange <- c(maxBounds, 0)
    } else {
        xAxisRange <- c(0, maxBounds)
    }

    # fill all the age group even if it doesnt exist, this will cause the plot to be uniformed
    df <- fillFrequencyDemographicsData(df,
        cGender = names(gender),
        cOrigin = names(origin),
        cAntibioticGroup = antibioticGroup,
        cPathogenName = pathogenName,
        cIso3 = iso3,
        cSpecimen = specimen
    )

    # get CTAs name for hover
    ctaLookupDF <- EI_Countrydta %>% select(Iso3, CountryTerritoryArea)
    df <- merge(df, ctaLookupDF, by = c("Iso3"))

    # set ordering
    df$agegroup <- factor(df$agegroup, levels = c("<1", "01<04", "05<14", "15<24", "25<34", "35<44", "45<54", "55<64", "65<74", "75<84", "85<"))

    if (!is.null(screenDims$windowWidth) && screenDims$windowWidth < 1400 && !isDownload) {
        tickSizeOffset <- 2
        plotStandoff <- 5
    } else {
        tickSizeOffset <- 0
        plotStandoff <- 15
    }

    TICK_FONTSIZE <- case_when(
        isPDF ~ 10,
        isDownload ~ P_DL_TICK_FONTSIZE,
        TRUE ~ P_TICK_FONTSIZE - tickSizeOffset
    )
    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

    df <- df %>% mutate(hoverText = ifelse(percentFrequency == 0 & lower == 0 & upper == 0, "Not available",
        sprintf(
            "%s (95%% CI: %s-%s)<br>%s %s-resistant %s",
            formatBigNumber_V(round(percentFrequency, digits = 1)),
            formatBigNumber_V(round(lower, digits = 1)),
            formatBigNumber_V(round(upper, digits = 1)), origin, AntibioticGroup, setPathogenNameItalic_V(PathogenName)
        )
    ))

    agegroup_vals <- levels(df$agegroup)
    agegroup_labels <- case_when(
        agegroup_vals == "<1" ~ "<1",
        agegroup_vals == "85<" ~ "\u226585",
        agegroup_vals != "85<" ~ str_replace(agegroup_vals, "<", "-")
    )

    plot_height <- case_when(
        isPDF ~ 300, # small consistent height for pdf cases
        isDownload ~ 750, # larger consistent height for image download cases
        # Generates plot size based on size, req min value of 750 to avoid styling issues
        TRUE ~ max(30 * length(df$agegroup), 500)
    )


    plot_pad_top <- ifelse(isPDF, 35, 75)
    plot_pad_bot <- case_when(
        isPDF ~ 55,
        isDownload ~ 100,
        TRUE ~ 95
    )

    if (isPDF) {
        plotStandoff <- 5
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
    }


    frequencyPlot <-
        plot_ly(df,
            x = ~percentFrequency,
            y = ~agegroup,
            marker = list(color = barColor),
            type = "bar",
            height = plot_height,
            error_x = ~ list(
                type = "data",
                array = upper - percentFrequency,
                arrayminus = percentFrequency - lower,
                color = "#818386",
                symmetric = FALSE,
                thickness = 1,
                width = 0
            ),
            hoverlabel = list(
                bgcolor = "white",
                color = "black",
                font = list(
                    family = P_FONT_FAMILY,
                    size = TICK_FONTSIZE - 2
                ),
                align = "left"
            ),
            hovertemplate = ~ getHoverTemplate(
                title = sprintf("%s (%s) %s, %s years of age", df$CountryTerritoryArea, Year, gender, agegroup),
                content = hoverText
            )
        ) %>%
        layout(
            hovermode = "y",
            margin = list(
                pad = plotStandoff,
                b = plot_pad_bot,
                t = plot_pad_top
            ),
            showlegend = FALSE,
            xaxis = list(
                range = xAxisRange,
                title = list(
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    )
                ),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            ),
            yaxis = list(
                title = list(
                    text = "Age group (years)",
                    font = list(
                        family = P_FONT_FAMILY,
                        size = AXES_TITLE_FONTSIZE
                    ),
                    standoff = 22
                ),
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                tickvals = agegroup_vals,
                ticktext = agegroup_labels,
                categoryorder = "array",
                categoryarray = agegroup_vals,
                fixedrange = TRUE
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
                    line = list(
                        color = "#818383",
                        width = 1
                    ),
                    layer = "below"
                )
            )
        )

    return(frequencyPlot)
}

# get entirety of plots for [Frequency of other selected drug resistant bloodstream BCIs per 100 000 tested patients, disaggregated by age, sex and infection origin]
getFrequencyDemographicsPlotGroup <- function(df, iso3, specimen, pathogenName, antibioticGroup, isDownload = FALSE, isPDF = FALSE) {
    infectionOriginGroup <- c(
        "community origin" = "CO",
        "hospital origin" = "HO"
    )

    genderGroup <- c(
        "Females" = "F",
        "Males" = "M"
    )

    infectionOriginPlots <- list()

    AXES_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)
    GRAPH_TITLE_FONTSIZE <- ifelse(isDownload, P_DL_GRAPH_TITLE_FONTSIZE, P_GRAPH_TITLE_FONTSIZE)

    # looping by infection origin will produce the infection origin plot which combines the Gender plot
    for (infectionOriginIdx in 1:length(infectionOriginGroup)) {
        cInfectionOrigin <- infectionOriginGroup[infectionOriginIdx]
        xAxisLabel <- ifelse(cInfectionOrigin == "CO", "Community", "Hospital")

        infectionOriginDF <- df %>%
            filter(origin == cInfectionOrigin) %>%
            mutate(origin = names(cInfectionOrigin))

        cGenderOriginPlots <- list()
        # looping by gender would produce gender plot that would then be combined to create full plot for the origin
        for (genderIdx in 1:length(genderGroup)) {
            cGender <- genderGroup[genderIdx]
            isReversed <- FALSE
            barColor <- g_tertiaryColour

            if (names(cGender) == "Females") {
                barColor <- g_primaryColour
                isReversed <- TRUE
            }

            genderInfectionOriginDF <- infectionOriginDF %>%
                filter(gender == cGender) %>%
                mutate(gender = names(cGender))

            tmpGenderInfectionOriginPlot <- getFrequencyDemographicPlot(genderInfectionOriginDF,
                iso3 = iso3,
                specimen = specimen,
                gender = cGender,
                origin = cInfectionOrigin,
                pathogenName = pathogenName,
                antibioticGroup = antibioticGroup,
                barColor = barColor, isReversed = isReversed,
                maxBounds = max(df$upper) * 1.1,
                isDownload = isDownload,
                isPDF = isPDF
            )
            cGenderOriginPlots[[paste0(cInfectionOrigin, cGender)]] <- tmpGenderInfectionOriginPlot
        }

        if (isPDF) {
            GRAPH_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
        }

        # combine the gender plot and set Title
        infectionOriginPlot <- subplot(cGenderOriginPlots, margin = 0, shareY = TRUE) %>%
            add_annotations(
                x = 0.5,
                y = ifelse(isPDF, 1.1, 1.05),
                xref = "paper",
                yref = "paper",
                align = "center",
                xanchor = "center",
                yanchor = "top",
                text = unname(xAxisLabel),
                showarrow = FALSE,
                font = list(
                    size = GRAPH_TITLE_FONTSIZE,
                    family = P_FONT_FAMILY
                )
            )

        infectionOriginPlots[[cInfectionOrigin]] <- infectionOriginPlot
    }

    xAxisTitleYOffset <- -0.175

    if (isPDF) {
        AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
    }

    # combine origins plot to get 2 plots side by side
    frequencyDemographicPlot <- subplot(infectionOriginPlots, shareY = TRUE) %>%
        layout(
            annotations = list(
                x = 0.5,
                y = xAxisTitleYOffset,
                xref = "paper",
                yref = "paper",
                text = "Frequency",
                yanchor = "bottom",
                showarrow = FALSE,
                font = list(
                    family = P_FONT_FAMILY,
                    size = AXES_TITLE_FONTSIZE
                )
            )
        ) %>%
        plotly::config(displayModeBar = FALSE)

    if (isPDF) {
        frequencyDemographicPlot <- frequencyDemographicPlot %>%
            layout(
                width = "100%"
            )
    }

    return(frequencyDemographicPlot)
}
