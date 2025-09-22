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

AMR_module_server <- function(id, cta_select, is_active_tab, dataAvailability) {
    source("source/pages/CTA/AMR_module/AMR_module_utils.R")
    source("source/pages/CTA/AMR_module/cta-xmart-utils.R")
    source("source/pages/CTA/AMR_module/data_fetching/specimen_info.R")
    source("source/pages/CTA/AMR_module/data_fetching/sdg_indicators.R")
    source("source/pages/CTA/AMR_module/data_fetching/resistance_to_individual_antibiotics.R")
    source("source/pages/CTA/AMR_module/data_fetching/frequency_of_drug-resistant_BCIs.R")
    source("source/pages/CTA/AMR_module/data_fetching/frequency_of_drug-resistant_BCIS_demographics.R")
    # source("source/pages/CTA/AMR_module/CTA_AMR_report.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        renderPathogenSelectizeItalic <- list(
            render = I(g_renderPathogenSelectize)
        )

        reactiveData <- reactiveValues(frequencyOrder = NULL, cSpecimen = "BLOOD")
        demographicsHasData <- c()
        # Reactives to store all base calculation
        CTAsName <- reactive({
            EI_Countrydta[EI_Countrydta$Iso3 == cta_select(), ]$CountryTerritoryArea
        })
        specimenName <- reactive({
            names(g_specimen_lookup[g_specimen_lookup == reactiveData$cSpecimen])
        })

        ctaDataDFs <- reactiveValues(populationDF = NULL, surveillanceDF = NULL)
        observe({
            req(is_active_tab())
            ctaDataDFs$populationDF <- get_population_data(cta_select())
            ctaDataDFs$surveillanceDF <- get_surveillance_data(cta_select())
        }) %>% bindEvent(cta_select(), is_active_tab(), ignoreNULL = TRUE)

        specimenInfoDF <- reactive({
            req(is_active_tab(), cta_select())
            getSpecimenInfoDF(cta_select())
        })

        sdgIndicatorDF <- reactive({
            req(is_active_tab(), cta_select(), reactiveData$cSpecimen)
            getSDGIndicatorsXMartData(cta_select(), reactiveData$cSpecimen)
        })

        resistanceDF <- reactive({
            req(is_active_tab(), cta_select(), reactiveData$cSpecimen, input[["resistance-individual-macrobial-pathogen-select"]])
            cPathogen <- input[["resistance-individual-macrobial-pathogen-select"]]
            yearSelected <- input[["resistance_individual_year"]]
            getResistanceXMartData(
                cta_select(),
                reactiveData$cSpecimen,
                cPathogen,
                year = yearSelected
            )
        })

        frequencyPathogenDF <- reactive({
            req(is_active_tab(), cta_select(), reactiveData$cSpecimen)
            yearSelected <- input[["freq_bci_year"]]
            getFrequencyPathogenXMartData(
                cta_select(),
                reactiveData$cSpecimen,
                year = yearSelected
            )
        })

        frequencyResistantDF <- reactive({
            req(is_active_tab(), cta_select(), reactiveData$cSpecimen)
            yearSelected <- input[["freq_bci_demo_year"]]
            getFrequencyResistantXMartData(
                cta_select(),
                reactiveData$cSpecimen,
                year = yearSelected
            )
        })

        frequencyDemographicsDF <- reactive({
            req(is_active_tab(), cta_select(), reactiveData$cSpecimen)
            yearSelected <- input[["freq_bci_demo_year"]]
            getFrequencyDemographicsXMartData(
                cta_select(),
                reactiveData$cSpecimen,
                year = yearSelected
            )
        })

        # UI Component ------------------------------------------------------------
        getSDGIndicatorSection <- function(specimen, pathogenName, antibioticGroup, tableFootnote = NULL, chartFootnote, isPDF = FALSE) {
            tmpDF <- sdgIndicatorDF()

            if (!is.null(tmpDF)) {
                tmpDF <- tmpDF %>% filter(AntibioticGroup == antibioticGroup)
            }

            plotTitle <- sprintf("Percentage resistance to %s in %s", tolower(antibioticGroup), setPathogenNameItalic(pathogenName))
            if (is.null(tmpDF) || nrow(tmpDF) == 0 || all(is.na(tmpDF$InterpretableAST))) {
                if (isPDF) {
                    return(NULL)
                }

                content <- tagList(
                    div(class = "no-data-plot", "No data available")
                )
            } else {
                totalBCI <- max(tmpDF$TotalBCI, na.rm = TRUE)
                content <- tagList(
                    div(
                        class = "mb-3 mt-4",
                        getTotalBCIsBox(totalBCI, tmpDF$Year)
                    ),
                    div(
                        class = "d-flex flex-wrap page-break",
                        div(
                            class = "col-6 ", # page-break
                            getSDGDemographicsAgegroupTable(tmpDF, isPDF = isPDF),
                            if (!is.null(tableFootnote)) {
                                div(style = "margin-top: 15px; margin-right: 30px;", tableFootnote)
                            }
                        ),
                        div(
                            class = "col-6 ", # page-break
                            getSDGDemographicsAgegroupPlotSection(tmpDF, plotTitle = plotTitle, chartFootnote, isPDF = isPDF)
                        )
                    )
                )
            }

            tagList(
                div(
                    class = "subsection-header",
                    HTML(setPathogenNameItalic(pathogenName)),
                ),
                content
            )
        }

        getResistanceAntimicrobialSection <- function(
            specimen,
            pathogenName,
            isPDF = FALSE,
            year = 2022
        ) {
            xm_data <- resistanceDF()

            fn_pathogen_name <- case_when(
                pathogenName == "Escherichia coli" ~ "E. coli",
                pathogenName == "Streptococcus pneumoniae" ~ "S. pneumoniae",
                pathogenName == "Neisseria gonorrhoeae" ~ "N. gonorrhoeae",
                pathogenName == "Klebsiella pneumoniae" ~ "K. pneumoniae",
                TRUE ~ pathogenName
            )

            tableFootnote <- sprintf(
                "The table shows AST coverage for individual antibiotics in %s, and the distribution of BCIs with AST by patient age group. Percentages displayed in the \"total\" column, are calculated as the number of BCIs with AST results out of the total BCIs due to %s. Total BCIs with AST include observations where the age of the patient is unknown.",
                setPathogenNameItalic(fn_pathogen_name),
                setPathogenNameItalic(fn_pathogen_name)
            )

            tableFootnote_style <- sprintf(
                "margin-top: %spx; margin-right: 30px; text-align: justify; %s",
                ifelse(isPDF, 5, 15),
                ifelse(isPDF, "margin-bottom: 5px;", "")
            )

            # Prevent double '..' from pathogen name abbreviations
            if (str_ends(tableFootnote, fixed(".."))) {
                tableFootnote <- substr(
                    tableFootnote,
                    1,
                    nchar(tableFootnote) - 1
                )
            }

            plotTitle <- sprintf(
                "Percentage resistance to antibiotics under surveillance in %s %s BCIs",
                setPathogenNameItalic(pathogenName),
                tolower(names(g_specimen_lookup[g_specimen_lookup == specimen]))
            )

            if (
                is.null(xm_data) ||
                    nrow(xm_data) == 0 ||
                    all(is.na(xm_data$InterpretableAST))
            ) {
                if (isPDF) {
                    return(NULL)
                }

                content <- tagList(
                    div(class = "no-data-plot", "No data available")
                )
            } else {
                content <- tagList(
                    div(
                        class = "mb-3 mt-4",
                        getDemographicsAgegroupInfoBox(xm_data)
                    ),
                    div(
                        class = "d-flex flex-wrap",
                        div(
                            class = "col-6 ",
                            getDemographicsAgegroupTable(
                                xm_data,
                                specimen,
                                pathogenName,
                                isPDF = isPDF
                            ),
                            if (!is.null(tableFootnote)) {
                                div(
                                    style = tableFootnote_style,
                                    HTML(tableFootnote)
                                )
                            }
                        ),
                        div(
                            class = "col-6 page-break",
                            getDemographicsAgegroupPlotSection(
                                xm_data,
                                plotTitle = plotTitle,
                                isPDF = isPDF
                            )
                        )
                    )
                )
            }

            tagList(
                div(
                    class = "subsection-header",
                    HTML(setPathogenNameItalic(pathogenName)),
                ),
                content
            )
        }

        getFrequencySection <- function(
            specimen,
            isPDF = FALSE,
            year = max(g_yearRange)
        ) {
            pathogen_data <- frequencyPathogenDF()
            resistant_data <- frequencyResistantDF()

            if (!is.null(pathogen_data)) {
                pathogen_data <- pathogen_data %>%
                    filter(InterpretableAST >= 10)
            }
            if (!is.null(resistant_data)) {
                resistant_data <- resistant_data %>%
                    filter(InterpretableAST >= 10)
            }

            if (
                (is.null(pathogen_data) || nrow(pathogen_data) == 0) &&
                    (is.null(resistant_data) || nrow(resistant_data) == 0)
            ) {
                if (isPDF) {
                    return(NULL)
                }

                return(
                    div(class = "no-data-plot", "No data available")
                )
            }

            specimenName <- tolower(names(g_specimen_lookup[
                g_specimen_lookup == specimen
            ]))

            unique_pathogens <- unique(c(
                pathogen_data$PathogenName,
                resistant_data$PathogenName
            ))
            if (length(unique_pathogens) == 1) {
                specimenName <- setPathogenNameItalic_V(unique_pathogens)
                frequencyPathogenPlotTitle <- sprintf(
                    "Frequency of %s BCIs per 100 000 tested patients",
                    specimenName
                )
                frequencyResistantPlotTitle <- sprintf(
                    "Frequency of drug-resistant %s BCIs per 100 000 tested patients",
                    specimenName
                )
                showPathogenFootnote <- FALSE
            } else {
                frequencyPathogenPlotTitle <- sprintf(
                    "Frequency of %s BCIs due to bacterial pathogens under surveillance per 100 000 tested patients",
                    specimenName
                )
                frequencyResistantPlotTitle <- sprintf(
                    "Frequency of drug-resistant %s BCIs due to bacterial pathogens under surveillance per 100 000 tested patients",
                    specimenName
                )
                showPathogenFootnote <- TRUE
            }

            div_style <- ifelse(isPDF, "width:100%", "")

            tagList(
                div(
                    class = "d-flex page-break",
                    div(
                        class = "col-6 ", # page-break
                        style = div_style,
                        div(
                            style = ifelse(isPDF, "", "margin-right: 30px"),
                            div(
                                class = "subsection-header",
                                HTML(frequencyPathogenPlotTitle)
                            ),
                            getFrequencyPathogenPlotSection(
                                pathogen_data,
                                specimenName,
                                reactiveData,
                                showPathogenFootnote,
                                isPDF = isPDF
                            )
                        ),
                    ),
                    div(
                        class = "col-6 ", # page-break
                        div(
                            style = ifelse(isPDF, "", "margin-left: 30px"),
                            div(
                                class = "subsection-header",
                                HTML(frequencyResistantPlotTitle)
                            ),
                            getFrequencyResistantPlotSection(
                                resistant_data,
                                specimenName,
                                reactiveData,
                                showPathogenFootnote,
                                isPDF = isPDF
                            )
                        )
                    )
                )
            )
        }

        getFrequencyDemographicsPlotSection <- function(df, specimen, pathogenName, antibioticGroup, isSDG = FALSE, isPDF = FALSE) {
            tmpDF <- df %>%
                filter(InterpretableAST >= 10) %>%
                filter(AntibioticGroup == antibioticGroup, PathogenName == pathogenName)

            tmpDF <- tmpDF %>% mutate(PercentResistant = ((coalesce(Resistant, 0) / (coalesce(InterpretableAST, 0)) * 100)))

            tmpDF <- tmpDF %>%
                as.data.frame() %>%
                group_by(gender, agegroup, origin) %>%
                slice_max(PercentResistant) %>%
                as.data.frame() %>%
                distinct()

            if (nrow(tmpDF) == 0 | all(is.na(tmpDF$NumSampledPatients))) {
                frequencyDemographicPlot <- tagList(
                    div(class = "no-data-plot", style = "margin-top: 60px; padding: 162.5px 0;", "No data available")
                )
            } else {
                uniqueDemographics <- tmpDF %>%
                    select(agegroup, origin) %>%
                    distinct()

                if (!is.null(uniqueDemographics) && nrow(uniqueDemographics) >= 9) {
                    frequencyDemographicPlot <- getFrequencyDemographicsPlotGroup(tmpDF,
                        iso3 = cta_select(),
                        specimen = specimen,
                        pathogenName = pathogenName,
                        antibioticGroup = antibioticGroup,
                        isPDF = isPDF
                    )

                    demographicsHasData <<- c(demographicsHasData, T)
                } else {
                    frequencyDemographicPlot <- tagList(
                        div(class = "no-data-plot", style = "margin-top: 60px; padding: 162.5px 0;", "No data available")
                    )

                    demographicsHasData <<- c(demographicsHasData, F)
                }
            }

            tagList(
                div(
                    class = "demographic-plot-container",
                    div(
                        class = "demographic-plot-title",
                        HTML(
                            sprintf("%s-resistant", antibioticGroup),
                            setPathogenNameItalic(pathogenName)
                        )
                    ),
                    frequencyDemographicPlot
                )
            )
        }

        getFrequencyDemographicOriginSection <- function(
            specimen,
            isSDG = FALSE,
            isPDF = FALSE,
            year = NULL
        ) {
            if (is.null(year)) {
                year <- max(g_yearRange)
            }

            specimenName <- names(g_specimen_lookup[
                g_specimen_lookup == specimen
            ])

            if (isSDG) {
                plotTitle <- sprintf(
                    "Frequency of %s BCIs due to Sustainable Development Goals (SDG) AMR Indicators per 100 000 tested patients, disaggregated by age, sex and infection origin",
                    tolower(specimenName)
                )
            } else {
                plotTitle <- sprintf(
                    "Frequency of selected drug resistant %s BCIs per 100 000 tested patients, disaggregated by age, sex and infection origin",
                    tolower(specimenName)
                )
            }

            df <- frequencyDemographicsDF() %>%
                prepareFrequencySelectedFilter(specimen, isSDG)

            if (!is.null(df)) {
                df <- df %>% filter(origin %in% c("CO", "HO"))
            }

            if (
                is.null(df) ||
                    nrow(df) == 0 ||
                    all(is.na(df$NumSampledPatients))
            ) {
                if (isPDF) {
                    return(NULL)
                }

                plotContent <- tagList(
                    div(class = "no-data-plot", "No data available")
                )
            } else {
                demographicsHasData <<- c()

                genderLegendCategory <- setNames(
                    c("Female", "Male"),
                    c(g_primaryColour, g_tertiaryColour)
                )

                genderLegend <- generateHorizontalLegends(genderLegendCategory)

                availablePathogen <- unique(df$PathogenName) %>% sort()

                # Tracking for pagebreaks
                if (isPDF) {
                    pgBreakGroup <- df %>%
                        filter(
                            Specimen == specimen,
                            PathogenName %in% availablePathogen
                        ) %>%
                        select(PathogenName, AntibioticGroup) %>%
                        distinct() %>%
                        arrange(PathogenName, AntibioticGroup) %>%
                        mutate(isPageBreak = (row_number()) %% 3 == 2) # Breaks into groups of 3 (first group of size 2)
                }

                demographicPlots <- lapply(
                    availablePathogen,
                    function(cPathogen) {
                        availableAntibiotic <- df %>%
                            filter(
                                Specimen == specimen,
                                PathogenName == cPathogen
                            ) %>%
                            select(AntibioticGroup) %>%
                            distinct() %>%
                            unlist() %>%
                            sort()

                        if (length(availableAntibiotic) > 0) {
                            demographicPlot <- lapply(
                                seq_along(availableAntibiotic),
                                function(antibioticIdx) {
                                    # Tracking for pagebreaks
                                    isPageBreak <- ifelse(
                                        isPDF,
                                        no = FALSE,
                                        yes = filter(
                                            pgBreakGroup,
                                            PathogenName == cPathogen,
                                            AntibioticGroup ==
                                                availableAntibiotic[
                                                    antibioticIdx
                                                ]
                                        )$isPageBreak
                                    )

                                    div_style <- sprintf(
                                        "margin-bottom: %spx;",
                                        ifelse(isPDF, 15, 45)
                                    )
                                    if (isPageBreak) {
                                        div_style <- paste0(
                                            div_style,
                                            "page-break-after: always;"
                                        )
                                    }

                                    div_class <- sprintf(
                                        "col-6 d-flex flex-column justify-content-between %s",
                                        ""
                                    )

                                    cAntibiotic <- availableAntibiotic[
                                        antibioticIdx
                                    ]
                                    div(
                                        class = div_class,
                                        style = div_style,
                                        getFrequencyDemographicsPlotSection(
                                            df,
                                            specimen,
                                            cPathogen,
                                            cAntibiotic,
                                            isSDG,
                                            isPDF = isPDF
                                        ),
                                        div(
                                            class = "demographics-footnote report-footnote small-fn",
                                            style = "margin-top: 5px; text-align: justify;",
                                            "Frequency observations per 100,000 tested patients based on < 10 BCIs with AST, are excluded from the plots."
                                        )
                                    )
                                }
                            )
                        }
                    }
                )

                if (any(demographicsHasData)) {
                    plotContent <- tagList(
                        div(
                            style = sprintf(
                                "margin-bottom: %spx",
                                ifelse(isPDF, 5, 15)
                            ),
                            genderLegend
                        ),
                        div(
                            class = "d-flex flex-wrap demographic-plots",
                            demographicPlots
                        )
                    )
                } else {
                    if (isPDF) {
                        return(NULL)
                    }

                    plotContent <- tagList(
                        div(class = "no-data-plot", "No data available")
                    )
                }
            }

            padding_height <- ifelse(isPDF, "", "height: 60px")

            tagList(
                div(
                    class = "d-flex flex-column ", # page-break
                    div(
                        class = "subsection-header d-flex align-items-end",
                        style = padding_height,
                        plotTitle
                    ),
                    plotContent
                )
            )
        }

        # Main UI ---------------------------------------------------------------
        getAMRBloodUI <- function() {
            reactiveData$cSpecimen <- "BLOOD"

            df <- specimenInfoDF() %>%
                filter(Specimen == reactiveData$cSpecimen)

            # keep the row with the latest update year
            df <- df %>%
                filter(Year == max(Year, na.rm = TRUE))

            # Return no data box if the country does not have the current specimen
            if (nrow(df) == 0 || !dataAvailability()) {
                return(
                    div(class = "no-data-plot", "No data available")
                )
            }

            tagList(
                div(
                    class = "section",
                    getSpecimenInfobox(
                        df,
                        reactiveData$cSpecimen,
                        unique(df$Year)
                    ),
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Sustainable Development Goals (SDG) AMR Indicators"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            HTML(
                                "Time series showing percentage resistance to third-generation cephalosporins in <i>Escherichia coli</i> and methicillin resistance in <i>Staphylococcus aureus</i> bloodstream BCIs."
                            )
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-sdg-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-sdg-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    )
                ),
                div(
                    class = "section",
                    getSDGIndicatorSection(
                        reactiveData$cSpecimen,
                        "Escherichia coli",
                        "Third-generation cephalosporins",
                        tableFootnote = HTML(
                            "<p>The table shows AST coverage for third-generation cephalosporins in <i>E. coli</i> overall, and the distribution of BCIs with AST by patient age group. Testing coverage is calculated by taking the maximum number of BCIs with AST results for any of the third-generation cephalosporins under surveillance. Percentages displayed in the \"total\" column, are calculated as the number of BCIs with AST results each year out of the total BCIs due to <i>E. coli</i> in the same year. Total BCIs with AST include observations where the age of the patient is unknown.</p>"
                        ),
                        chartFootnote = HTML(
                            "<p>Resistance to third-generation cephalosporins is calculated by taking the maximum resistance value identified from individual antibiotics, where more than one antibiotic was tested. The denominator of the resistance percentage calculation may thus differ from the number displayed in the testing coverage table.</p><p>Percentages are calculated considering total BCIs with AST for the relevant antibiotic/s. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown).</p>"
                        )
                    )
                ),
                div(
                    class = "section",
                    getSDGIndicatorSection(
                        reactiveData$cSpecimen,
                        "Staphylococcus aureus",
                        "Methicillin",
                        tableFootnote = HTML(
                            "<p>The table shows AST coverage for methicillin-resistance in <i>S. aureus</i> overall, and the distribution of BCIs with AST by patient age group. Testing coverage is calculated by taking the maximum number of BCIs with AST results for oxacillin and/or second-generation cephalosporins (that is, cefoxitin). Percentages displayed in the \"total\" column, are calculated as the number of BCIs with AST results each year out of the total BCIs due to <i>S. aureus</i> in the same year. Total BCIs with AST include observations where the age of the patient is unknown.</p>"
                        ),
                        chartFootnote = HTML(
                            "<p>Methicillin-resistance in <i>S. aureus</i> has been calculated by considering AST results for both oxacillin and/or cefoxitin and by taking the maximum resistance value where both antibiotics were tested. The denominator of the resistance percentage calculation may thus differ from the number displayed in the testing coverage table.</p><p>Percentages are calculated considering total BCIs with AST for the relevant antibiotic/s. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown).</p>"
                        )
                    )
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Resistance to individual antibiotics"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            "Percentage resistance to individual antibiotics in bacteriologically confirmed bloodstream infections due to bacterial pathogens under surveillance in selected year."
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        div(
                            class = "me-5 d-flex",
                            selectizeInput(
                                ns("resistance_individual_year"),
                                label = "Year",
                                choices = max(g_yearRange):2020
                            ) %>%
                                tagAppendAttributes(
                                    style = 'padding-right: 40px;'
                                ),
                            selectizeInput(
                                ns(
                                    "resistance-individual-macrobial-pathogen-select"
                                ),
                                label = "Pathogen",
                                choices = c(
                                    "Acinetobacter spp.",
                                    "Escherichia coli",
                                    "Klebsiella pneumoniae",
                                    "Salmonella spp.",
                                    "Streptococcus pneumoniae"
                                ),
                                selected = "Acinetobacter spp.",
                                options = renderPathogenSelectizeItalic
                            )
                        )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns(
                        "resistance-individual-macrobial-group-section"
                    )) |>
                        g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            "Frequency of drug-resistant bacteriologically confirmed bloodstream infections per 100 000 tested patients, for bacterial pathogens under surveillance."
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_section")) |> g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs by patient demographics and infection origin"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            HTML(paste0(
                                "Frequency of selected drug-resistant bacteriologically confirmed bloodstream infections per 100,000 tested patients, disaggregated by patients' age, sex, and reported infection origin.<br>
                             Frequency plots are only shown for drug-resistant pathogen combinations where \u2265 10 BCIs with AST are available for >40% of 22 age-gender groups.  Plots are only shown if this standard is met for either BCIs of community or hospital origin.
                            "
                            ))
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-freq-demographic-origin-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-freq-demographic-origin-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_demo_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_origin_section_SDG")) |> g_Spinner()
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_origin_section")) |> g_Spinner()
                )
            )
        }

        getAMRStoolUI <- function() {
            reactiveData$cSpecimen <- "STOOL"

            df <- specimenInfoDF() %>%
                filter(Specimen == reactiveData$cSpecimen)

            # keep the row with the latest update year
            df <- df %>%
                filter(Year == max(Year, na.rm = TRUE))

            # Return no data box if the country does not have the current specimen
            if (nrow(df) == 0 || !dataAvailability()) {
                return(
                    div(class = "no-data-plot", "No data available")
                )
            }

            tagList(
                div(
                    class = "section",
                    getSpecimenInfobox(
                        df,
                        reactiveData$cSpecimen,
                        unique(df$Year)
                    ),
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Resistance to individual antibiotics"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            "Percentage resistance to individual antibiotics in bacteriologically confirmed gastrointestinal infections due to bacterial pathogens under surveillance in selected year."
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        div(
                            class = "me-5 d-flex",
                            selectizeInput(
                                ns("resistance_individual_year"),
                                label = "Year",
                                choices = max(g_yearRange):2020
                            ) %>%
                                tagAppendAttributes(
                                    style = 'padding-right: 40px;'
                                ),
                            selectizeInput(
                                ns(
                                    "resistance-individual-macrobial-pathogen-select"
                                ),
                                label = "Pathogen",
                                choices = c(
                                    "Salmonella spp.",
                                    "Shigella spp."
                                ),
                                selected = "Salmonella spp.",
                                options = renderPathogenSelectizeItalic
                            )
                        )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns(
                        "resistance-individual-macrobial-group-section"
                    )) |>
                        g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            paste0(
                                "Frequency of drug-resistant bacteriologically confirmed gastrointestinal infections per 100 000 tested patients, for bacterial pathogens under surveillance."
                            )
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_section")) |> g_Spinner()
                )
            )
        }

        getAMRGenitalUI <- function() {
            reactiveData$cSpecimen <- "UROGENITAL"

            df <- specimenInfoDF() %>%
                filter(Specimen == reactiveData$cSpecimen)

            # keep the row with the latest update year
            df <- df %>%
                filter(Year == max(Year, na.rm = TRUE))

            # Return no data box if the country does not have the current specimen
            if (nrow(df) == 0 || !dataAvailability()) {
                return(
                    div(class = "no-data-plot", "No data available")
                )
            }

            tagList(
                div(
                    class = "section",
                    getSpecimenInfobox(
                        df,
                        reactiveData$cSpecimen,
                        unique(df$Year)
                    ),
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Resistance to individual antibiotics"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            "Percentage resistance to individual antibiotics in bacteriologically confirmed gonorrhea infections due to bacterial pathogens under surveillance in selected year."
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        div(
                            class = "me-5 d-flex",
                            selectizeInput(
                                ns("resistance_individual_year"),
                                label = "Year",
                                choices = max(g_yearRange):2020
                            ) %>%
                                tagAppendAttributes(
                                    style = 'padding-right: 40px;'
                                ),
                            selectizeInput(
                                ns(
                                    "resistance-individual-macrobial-pathogen-select"
                                ),
                                label = "Pathogen",
                                choices = c("Neisseria gonorrhoeae"),
                                selected = "Neisseria gonorrhoeae",
                                options = renderPathogenSelectizeItalic
                            )
                        )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns(
                        "resistance-individual-macrobial-group-section"
                    )) |>
                        g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            paste0(
                                "Frequency of drug-resistant bacteriologically confirmed gonorrhoea infections per 100 000 tested patients."
                            )
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_section")) |> g_Spinner()
                )
            )
        }

        getAMRUrineUI <- function() {
            reactiveData$cSpecimen <- "URINE"

            df <- specimenInfoDF() %>%
                filter(Specimen == reactiveData$cSpecimen)

            # keep the row with the latest update year
            df <- df %>%
                filter(Year == max(Year, na.rm = TRUE))

            # Return no data box if the country does not have the current specimen
            if (nrow(df) == 0 || !dataAvailability()) {
                return(
                    div(class = "no-data-plot", "No data available")
                )
            }

            tagList(
                div(
                    class = "section",
                    getSpecimenInfobox(
                        df,
                        reactiveData$cSpecimen,
                        unique(df$Year)
                    ),
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Resistance to individual antibiotics"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            "Percentage resistance to individual antibiotics in bacteriologically confirmed urinary tract infections due to bacterial pathogens under surveillance in selected year."
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-resistance-individual-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        div(
                            class = "me-5 d-flex",
                            selectizeInput(
                                ns("resistance_individual_year"),
                                label = "Year",
                                choices = max(g_yearRange):2020
                            ) %>%
                                tagAppendAttributes(
                                    style = 'padding-right: 40px;'
                                ),

                            selectizeInput(
                                ns(
                                    "resistance-individual-macrobial-pathogen-select"
                                ),
                                label = "Pathogen",
                                choices = c(
                                    "Escherichia coli",
                                    "Klebsiella pneumoniae"
                                ),
                                selected = "Escherichia coli",
                                options = renderPathogenSelectizeItalic
                            )
                        )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns(
                        "resistance-individual-macrobial-group-section"
                    )) |>
                        g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            paste0(
                                "Frequency of drug-resistant bacteriologically confirmed urinary tract infections per 100 000 tested patients, for bacterial pathogens under surveillance."
                            )
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-frequency-allCase-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_section")) |> g_Spinner()
                ),
                div(
                    class = "section",
                    div(
                        class = "section-header",
                        "Frequency of drug-resistant BCIs by patient demographics and infection origin"
                    ),
                    div(
                        class = "d-flex flex-md-row flex-column mb-3 mt-4",
                        div(
                            class = "col-md-8",
                            style = "text-align: justify",
                            HTML(paste0(
                                "Frequency of selected drug-resistant bacteriologically confirmed urinary tract infections per 100 000 tested patients, disaggregated by patients' age, sex, and reported infection origin, in.<br>
                                 Frequency plots are only shown for drug-resistant pathogen combinations where \u2265 10 BCIs with AST are available for >40% of 22 age-gender groups.  Plots are only shown if this standard is met for either BCIs of community or hospital origin.
                            "
                            ))
                        ),
                        div(
                            class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                            downloadLink(
                                ns("plot-cta-freq-demographic-origin-dl-img"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download Image"
                                    )
                                )
                            ),
                            downloadLink(
                                ns("plot-cta-freq-demographic-origin-dl-data"),
                                class = "download-link",
                                label = tags$span(
                                    tags$img(src = "img/icons/download.svg"),
                                    tags$span(
                                        class = "download-text",
                                        "Download data"
                                    )
                                )
                            )
                        )
                    ),
                    div(
                        class = "amr-filter d-flex flex-wrap",
                        selectizeInput(
                            ns("freq_bci_demo_year"),
                            label = "Year",
                            choices = max(g_yearRange):2020
                        ) %>%
                            tagAppendAttributes(
                                style = 'padding-right: 40px;'
                            )
                    )
                ),
                div(
                    class = "section-container",
                    uiOutput(ns("freq_bci_origin_section")) |> g_Spinner()
                )
            )
        }

        output[["freq_bci_section"]] <- renderUI({

            yearSelected <- input[["freq_bci_year"]]

            tagList(
                getFrequencySection(reactiveData$cSpecimen, year = yearSelected)
            )
        })

        output[["freq_bci_origin_section"]] <- renderUI({
            yearSelected <- input[["freq_bci_origin_year"]]

            tagList(
                getFrequencyDemographicOriginSection(
                    reactiveData$cSpecimen,
                    year = yearSelected
                )
            )
        })

        output[["freq_bci_origin_section_SDG"]] <- renderUI({
            yearSelected <- input[["freq_bci_origin_year"]]

            tagList(
                getFrequencyDemographicOriginSection(
                    reactiveData$cSpecimen,
                    isSDG = TRUE,
                    year = yearSelected
                )
            )
        })

        output[["resistance-individual-macrobial-group-section"]] <- renderUI({
            cPathogenSelected <- input[["resistance-individual-macrobial-pathogen-select"]]
            yearSelected <- input[["resistance_individual_year"]]

            tagList(
                getResistanceAntimicrobialSection(
                    reactiveData$cSpecimen,
                    cPathogenSelected,
                    year = yearSelected
                )
            )
        })




        # Population section
        output[["cta-population"]] <- renderUI({
            req(cta_select())

            populationDF <- ctaDataDFs$populationDF

            if (is.null(populationDF) || nrow(populationDF) == 0) {
                popText <- "Population: "
                popValue <- "NA"
            } else {
                year <- max(populationDF$Year)
                popText <- sprintf("Population %s (UN): ", year)
                popValue <- formatBigNumber_V(populationDF$Population)
            }

            tagList(
                div(
                    class = "d-flex", style = "margin: 30px 0",
                    div(
                        class = "col-6",
                        div(
                            class = "info-box d-flex align-items-center gap-1", style = "margin-right: 30px",
                            div(
                                class = "info-box-label  info-box-label-small-font",
                                popText
                            ),
                            div(
                                popValue
                            )
                        )
                    )
                )
            )
        })

        # Surveillance section
        output[["surveillance-info"]] <- renderUI({
            req(cta_select())

            surveillanceDF <- ctaDataDFs$surveillanceDF
            if (is.null(surveillanceDF)) {
                surveillanceDF <- data.frame()
            }

            NCC_data <- surveillanceDF$NCC_data %||% "No data"
            NRL_data <- surveillanceDF$NRL_data %||% "No data"
            EQA_NRL_data <- surveillanceDF$EQA_NRL_data %||% "No data"
            AST_data <- surveillanceDF$AST_data %||% "No data"
            EQA_GLASS_data <- surveillanceDF$EQA_GLASS_data %||% "No data"

            GLASS_Percentage_EQA_Labs <- surveillanceDF$GLASS_Percentage_EQA_Labs %||% "-"
            GLASS_Num_Acute_HCF <- surveillanceDF$GLASS_Num_Acute_HCF %||% "-"
            GLASS_Num_Hospitals <- surveillanceDF$GLASS_Num_Hospitals %||% "-"

            tagList(
                div(
                    class = "d-flex flex-wrap", style = "margin-top: 30px",
                    div(
                        class = "col-6", style = "padding-right: 30px",
                        div(
                            class = "data-availability-section",
                            div(
                                class = "section-header", "National AMR Surveillance System Indicators",
                                infoLightboxBtn(ns("data-amr-surveillance-system-indicators"))
                            ),
                            if (
                                NCC_data == "No data" &&
                                    NRL_data == "No data" &&
                                    EQA_NRL_data == "No data" &&
                                    AST_data == "No data" &&
                                    EQA_GLASS_data == "No data" &&
                                    GLASS_Percentage_EQA_Labs == "-"
                            ) {
                                div(
                                    class = "no-data-plot",
                                    "No data available"
                                )
                            } else {
                                div(
                                    class = "data-participation-table",
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", "National coordination centre"),
                                        div(class = "col-4 col-xxl-3", NCC_data)
                                    ),
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", "National reference laboratory"),
                                        div(class = "col-4 col-xxl-3", NRL_data)
                                    ),
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", "External quality assurance of national reference laboratory"),
                                        div(class = "col-4 col-xxl-3", EQA_NRL_data)
                                    ),
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", "International standards for AST"),
                                        div(class = "col-4 col-xxl-3", AST_data)
                                    ),
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", span(HTML("External quality assurance (EQA) provided <strong>to all</strong> laboratories reporting AST to GLASS"))),
                                        div(class = "col-4 col-xxl-3", EQA_GLASS_data)
                                    ),
                                    div(
                                        div(class = "col-8 col-xxl-9 me-3", "Percentage of laboratories reporting to GLASS, where EQA is provided"),
                                        div(class = "col-4 col-xxl-3", GLASS_Percentage_EQA_Labs)
                                    )
                                )
                            }
                        )
                    ),
                    div(
                        class = "col-6", style = "padding-left: 30px",
                        div(
                            class = "data-availability-section",
                            div(
                                class = "section-header", "Numbers of Surveillance Sites Reporting Data to GLASS-AMR",
                                infoLightboxBtn(ns("data-amr-surveillance-sites-reporting"))
                            ),
                            if (all(GLASS_Num_Acute_HCF == "-", GLASS_Num_Hospitals == "-")) {
                                div(
                                    class = "no-data-plot",
                                    "No data available"
                                )
                            } else {
                                tagList(
                                    div(
                                        class = "data-participation-table",
                                        div(
                                            div(class = "col-9 col-xxl-10", "Total health facilities"),
                                            div(class = "col-3 col-xxl-2", GLASS_Num_Acute_HCF)
                                        ),
                                        div(
                                            div(class = "col-9 col-xxl-10", "Hospitals"),
                                            div(class = "col-3 col-xxl-2", GLASS_Num_Hospitals)
                                        )
                                    ),
                                    div(
                                        style = "margin-top: 15px;",
                                        tags$p("Total health facilities comprise from standalone facilities delivering outpatient (ambulatory) care only to hospitals (facilities that deliver inpatient care). Counts refer to facilities that can deliver acute care. Facilities delivering long-term care only (e.g., nursing homes, rehabilitation centres) are excluded from the counts.")
                                    )
                                )
                            }
                        )
                    )
                )
            )
        })

        # Ouput different navigation on tabs
        output[["detailed-panel-links"]] <- renderUI({
            panelLinks <- lapply(1:length(g_specimen_lookup), function(x) {
                activeClass <- ""
                if (!is.null(input$currentPanel) && input$currentPanel == g_specimen_lookup[x] ||
                    is.null(input$currentPanel) && g_specimen_lookup[x] == g_specimen_lookup[1]) {
                    activeClass <- "active"
                }

                div(
                    class = paste0("panel-link ", activeClass),
                    onclick = paste0("Shiny.setInputValue('", ns("currentPanel"), "', '", g_specimen_lookup[x], "')"),
                    names(g_specimen_lookup[x]),
                    div(class = "highlight")
                )
            })

            tagList(
                div(
                    class = "detailed-panel-subtext",
                    "GLASS-AMR summary data by infection type: Bacteriologically confirmed infections (BCIs)
                        and antibiotic susceptibility test (AST) results"
                ),
                div(
                    class = "d-flex panel-links",
                    panelLinks
                )
            )
        })

        # Output different Main UI tab on AMR depending on input
        output[["detailed-panel-info"]] <- renderUI({
            currentPanel <- ifelse(is.null(input$currentPanel), "BLOOD", input$currentPanel)

            if (currentPanel == "STOOL") {
                panelUI <- getAMRStoolUI()
            } else if (currentPanel == "UROGENITAL") {
                panelUI <- getAMRGenitalUI()
            } else if (currentPanel == "URINE") {
                panelUI <- getAMRUrineUI()
            } else {
                panelUI <- getAMRBloodUI()
            }

            tagList(
                panelUI
            )
        })

        output$cta_summary_text <- renderUI({
            tagList(
                tags$p(
                    style = "text-align: justify",
                    paste0(
                        "The GLASS-AMR profile begins by describing the status of the national AMR surveillance system in 2023. Summary ",
                        max(g_yearRange),
                        " AMR data for bacteriologically confirmed infections (BCIs) due to bacterial pathogens under surveillance, are then shown by infection type in separate data tabs. Under the bloodstream tab, ",
                        min(g_yearRange), "-", max(g_yearRange),
                        " AMR time series are also presented, where available, for Sustainable Development Goal (SDG) AMR indicators."
                    )
                ),
                tags$p(style = "text-align: justify", "Several summary statistics are presented. First, percentage resistance to individual antibiotics is calculated for each infection type and bacterial pathogen combination as the number of BCIs with resistant or non-susceptible antibiotic susceptibility test (AST) results, out of the total BCIs with interpretable AST. Second, bacterial pathogen frequencies per 100 000 tested patients are calculated for each combination as (number of BCIs / number of sampled patients) *100 000. Third, the frequency of drug-resistant bacterial pathogens is calculated as (number of resistant BCIs / number of sampled patients) *100 000."),
                tags$p(
                    style = "text-align: justify",
                    paste0(
                        "Frequency data are available only if numbers of patients sampled in ",
                        max(g_yearRange),
                        " were reported to GLASS-AMR in addition to reporting microbiology test results (that is, BCIs). 95% confidence intervals (CIs) for percentage and frequency estimates have been calculated using the Wilson method. The frequency of selected drug-resistant pathogens by patient age and sex, and by infection origin (that is, either community or hospital origin, depending on the likely onset of the identified BCI), are shown subject to the availability of data."
                    )
                )
            )
        })

        # Downloads ------------------------------------------------------------

        # Data Downloads ------------------------------------------------------
        output[["plot-cta-sdg-dl-data"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Sustainable Development Goals (SDG) AMR Indicators (%s-%s)_%s.zip", min(g_yearRange), max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                # SDG Input
                antibioticPairList <- c(
                    "Escherichia coli" = "Third-generation cephalosporins",
                    "Staphylococcus aureus" = "Methicillin"
                )


                # loop through SDG input, creating the CSV and returning the saved file names
                tmpFileNames <- sapply(1:length(antibioticPairList), function(antibioticPairIdx) {
                    # get current iteration input
                    pathogenName <- names(antibioticPairList[antibioticPairIdx])
                    antibioticGroup <- antibioticPairList[antibioticPairIdx]

                    fileName <- sprintf("SDG-AMR-indicators_%s-%s-%s-%s.csv", min(g_yearRange), max(g_yearRange), pathogenName, antibioticGroup)

                    tmpDF <- sdgIndicatorDF() %>% filter(AntibioticGroup == antibioticGroup)

                    nYear <- max(g_yearRange)
                    nYear_min <- min(g_yearRange)

                    # get data based on year
                    dlData <- lapply(nYear_min:nYear, function(x) {
                        demographicsYearDF <- tmpDF %>% filter(Year == x)

                        demographicsYearDF <- tmpDF %>%
                            filter(Year == x) %>%
                            select(Year, AgeGrouping, InterpretableAST, percentageTotal)

                        totalDemographicsDF <- demographicsYearDF %>% filter(AgeGrouping == "Total")

                        demographicsYearDF <- demographicsYearDF %>%
                            complete(
                                Year = x,
                                AgeGrouping = c("<1", "01<04", ">5", "Total"),
                                fill = list(
                                    InterpretableAST = NA,
                                    percentageTotal = NA
                                )
                            )


                        totalDemographicsDF <- demographicsYearDF %>% filter(AgeGrouping == "Total")
                        lessThan1YearAge <- demographicsYearDF %>% filter(AgeGrouping == "<1")
                        between1YearAnd5YearAge <- demographicsYearDF %>% filter(AgeGrouping == "01<04")
                        moreThan5YearAge <- demographicsYearDF %>% filter(AgeGrouping == ">5")

                        tableDF <- data.frame(
                            Year = x,
                            TotalBCIsWithAST = totalDemographicsDF$InterpretableAST,
                            PercentCoverage = totalDemographicsDF$percentageTotal,
                            LessThan1Year = lessThan1YearAge$InterpretableAST,
                            BetweenOneAndFiveYears = between1YearAnd5YearAge$InterpretableAST,
                            MoreThan5Year = moreThan5YearAge$InterpretableAST
                        )
                    })
                    dlTableData <- do.call(rbind, dlData)
                    dlTableData[dlTableData == 0] <- "-"
                    dlTableData[is.na(dlTableData)] <- "-"

                    # Plot data
                    plotDataDF <- tmpDF %>% filter(AgeGrouping == "Total")

                    plotDataDF <- plotDataDF %>%
                        filter(InterpretableAST >= 10)

                    if (nrow(plotDataDF) > 0) {
                        dlPlotData <- plotDataDF
                    } else {
                        dlPlotData <- data.frame("No data available" = "")
                    }

                    dlPlotData <- dlPlotData %>%
                        mutate(Specimen = reactiveData$cSpecimen, PathogenName = pathogenName) %>%
                        select(Iso3, Year, Specimen, PathogenName, AntibioticGroup, AgeGrouping, InterpretableAST, Resistant, PercentResistant, lower, upper)

                    sink(fileName)
                    cat("Filters\n")
                    cat(paste0("CTAs filter: ", CTAsName(), "\n"))
                    cat(paste0("Infection Type filter: ", specimenName(), "\n"))
                    cat(paste0("Pathogen: ", pathogenName, "\n"))
                    cat(paste0("Resistance:", antibioticGroup, "\n"))
                    cat("\n\n")

                    cat("Table data\n")
                    write.table(dlTableData, row.names = FALSE, sep = ",")

                    cat("\n\n")

                    cat("Plot data\n")
                    write.table(dlPlotData, row.names = FALSE, sep = ",")

                    sink()

                    fileName
                })
                zip(con, tmpFileNames)
            },
            contentType = "application/zip"
        )

        output[["plot-cta-resistance-individual-dl-data"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Resistance to individual antibiotics (%s)_%s.csv", max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                nYear <- max(g_yearRange)
                tmpDF <- resistanceDF()
                cPathogen <- input[["resistance-individual-macrobial-pathogen-select"]]

                if (nrow(tmpDF) > 0) {
                    completeResistGroup <- getCompleteResistGroupPair(reactiveData$cSpecimen, cPathogen)
                    allAvailableResistGroup <- names(completeResistGroup)

                    demographicsCells <- lapply(allAvailableResistGroup, function(resistGroup) {
                        availableAntibiotics <- completeResistGroup[[resistGroup]] %>% sort()
                        resistDF <- tmpDF %>%
                            filter(antibiotic %in% availableAntibiotics) %>%
                            mutate(AntibioticResistGroup = resistGroup)

                        demograpicsCountTableCell <- lapply(availableAntibiotics, function(antibioticGroup) {
                            resDF <- getDemographicsAgegroupTableData(resistDF, resistGroup, antibioticGroup)

                            totalDemographicsDF <- resDF %>% filter(AgeGrouping == "Total")
                            lessThan1YearAge <- resDF %>% filter(AgeGrouping == "<1")
                            between1YearAnd5YearAge <- resDF %>% filter(AgeGrouping == "01<04")
                            moreThan5YearAge <- resDF %>% filter(AgeGrouping == ">5")

                            data.frame(
                                AntibioticName = antibioticGroup,
                                AntibioticResistGroup = resistGroup,
                                TotalBCIsWithAST = totalDemographicsDF$InterpretableAST,
                                PercentCoverage = totalDemographicsDF$percentageTotal,
                                LessThan1Year = lessThan1YearAge$InterpretableAST,
                                BetweenOneAndFiveYears = between1YearAnd5YearAge$InterpretableAST,
                                MoreThan5Year = moreThan5YearAge$InterpretableAST
                            )
                        })
                    })

                    dlTableData <- unlist(demographicsCells, recursive = FALSE)
                    dlTableData <- do.call(rbind, dlTableData)
                    dlTableData[dlTableData == 0] <- "-"
                    dlTableData[is.na(dlTableData)] <- "-"
                } else {
                    # set default dataframe for no data download
                    dlTableData <- data.frame("No data available" = "")
                }

                plotDataDF <- tmpDF %>% filter(AgeGrouping == "Total")

                plotDataDF <- plotDataDF %>% filter(InterpretableAST >= 10)

                if (nrow(plotDataDF) > 0) {
                    dlPlotData <- plotDataDF %>%
                        mutate(Year = nYear, Specimen = reactiveData$cSpecimen, PathogenName = cPathogen) %>%
                        select(Iso3, Year, Specimen, PathogenName, AntibioticGroup, AgeGrouping, Resistant, InterpretableAST, PercentResistant = percentage, lower, upper)
                } else {
                    dlPlotData <- data.frame("No data available" = "")
                }

                sink(con)
                cat("Filters\n")
                cat(paste0("CTAs filter: ", CTAsName(), "\n"))
                cat(paste0("Infection Type filter: ", specimenName(), "\n"))
                cat(paste0("Pathogen: ", cPathogen, "\n"))
                cat(paste0("Year: ", max(g_yearRange), "\n"))
                cat("\n\n")

                cat("Table data\n")
                write.table(dlTableData, row.names = FALSE, sep = ",")

                cat("\n\n")

                cat("Plot data\n")
                write.table(dlPlotData, row.names = FALSE, sep = ",")

                sink()
            }
        )

        output[["plot-cta-frequency-allCase-dl-data"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Frequency of drug-resistant BCIs (%s)_%s.csv", max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                nYear <- max(g_yearRange)

                pathogen_data <- frequencyPathogenDF() %>% filter(InterpretableAST >= 10)
                resistant_data <- frequencyResistantDF() %>% filter(InterpretableAST >= 10)

                freqPathogenDF <- setFrequencyPathogenOrder(pathogen_data, reactiveData$cSpecimen, reactiveData) %>%
                    mutate(Specimen = reactiveData$cSpecimen) %>%
                    rename(
                        "PercentFrequency" = "percentFrequency",
                        "LowerLimit" = "lower",
                        "UpperLimit" = "upper"
                    ) %>%
                    select(Iso3, Year, Specimen, PathogenName, PercentFrequency, LowerLimit, UpperLimit)
                freqDrugResistDF <- setFrequencyResistantOrder(resistant_data, reactiveData) %>%
                    mutate(Year = nYear, Specimen = reactiveData$cSpecimen) %>%
                    rename(
                        "PercentFrequency" = "percentFrequency",
                        "LowerLimit" = "lower",
                        "UpperLimit" = "upper"
                    ) %>%
                    select(Iso3, Year, Specimen, PathogenName, AntibioticGroup, NumSampledPatients, TotalPathogenIsolates = PATHOGENISOLATESWITHAST, Resistant, PercentFrequency, LowerLimit, UpperLimit)

                sink(con)
                cat("Filters\n")
                cat(paste0("CTAs filter: ", CTAsName(), "\n"))
                cat(paste0("Infection Type filter: ", specimenName(), "\n"))
                cat(paste0("Year filter: ", max(g_yearRange), "\n"))
                cat("\n\n")

                cat("Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients\n")
                write.table(freqPathogenDF, row.names = FALSE, sep = ",")

                cat("\n\n")

                cat("Frequency of drug-resistant bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients\n")
                write.table(freqDrugResistDF, row.names = FALSE, sep = ",")

                sink()
            }
        )

        output[["plot-cta-freq-demographic-origin-dl-data"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Frequency of drug-resistant BCIs by patient demographics and infection origin (%s)_%s.zip", max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                dataList <- list()

                specimen <- reactiveData$cSpecimen
                if (specimen == "BLOOD") {
                    SDGDemographicsDF <- frequencyDemographicsDF() %>%
                        prepareFrequencySelectedFilter(specimen, isSDG = TRUE)
                    dataList <- append(dataList, list(SDGDemographicsDF))
                }
                selectedDemographicsDF <- frequencyDemographicsDF() %>% prepareFrequencySelectedFilter(specimen)
                dataList <- append(dataList, list(selectedDemographicsDF))

                listDLFileName <- c()

                for (i in 1:length(dataList)) {
                    currentDF <- dataList[[i]]

                    availablePathogen <- unique(currentDF$PathogenName)

                    dlDataFileName <- sapply(availablePathogen, function(pathogenName) {
                        pathogenDF <- currentDF %>% filter(PathogenName == pathogenName)

                        availableAntibiotic <- unique(pathogenDF$AntibioticGroup)

                        dlData <- sapply(availableAntibiotic, function(antibioticGroup) {
                            fileName <- sprintf("%s-resistant %s.csv", antibioticGroup, pathogenName)

                            antibioticDF <- pathogenDF %>% filter(AntibioticGroup == antibioticGroup)
                            antibioticDF <- antibioticDF %>% filter(InterpretableAST >= 10)

                            if (nrow(antibioticDF) > 0) {
                                antibioticDF <- antibioticDF %>% mutate(PercentResistant = ((coalesce(Resistant, 0) / (coalesce(InterpretableAST, 0)) * 100)))

                                antibioticDF <- antibioticDF %>%
                                    as.data.frame() %>%
                                    group_by(gender, agegroup, origin) %>%
                                    slice_max(PercentResistant) %>%
                                    as.data.frame() %>%
                                    distinct()

                                dlData <- antibioticDF %>%
                                    rename(
                                        FreqDrugResPath = "percentFrequency",
                                        Resistance = "AntibioticGroup",
                                        LowerLimit = "lower",
                                        UpperLimit = "upper"
                                    ) %>%
                                    select(Iso3, Year, Specimen, gender, agegroup, origin, PathogenName, NumSampledPatients, Resistant, Resistance, FreqDrugResPath, LowerLimit, UpperLimit)
                            } else {
                                dlData <- data.frame("No data available" = "")
                            }
                            filters <- list(
                                "CTAs" = CTAsName(),
                                "Infection Type" = specimenName(),
                                "Pathogen" = pathogenName,
                                "Resistance" = antibioticGroup,
                                "Year" = max(g_yearRange)
                            )

                            data_dl_helper(fileName, dlData, filters = filters)

                            fileName
                        })
                    })

                    listDLFileName <- c(listDLFileName, dlDataFileName) %>%
                        unname() %>%
                        unlist() %>%
                        as.vector()
                }

                zip(con, listDLFileName)
            },
            contentType = "application/zip"
        )

        # Img Downloads ------------------------------------------------------
        output[["plot-cta-sdg-dl-img"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Sustainable Development Goals (SDG) AMR Indicators (%s-%s)_%s.zip", min(g_yearRange), max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                legendCategory <- c(
                    "#00205C" = "Total BCIs",
                    "#009ADE" = "BCIs in < 1 year of age",
                    "#7EBB00" = "BCIs in \u2265 1 and < 5 years of age",
                    "#5B118B" = "BCIs in \u2265 5 years of age"
                )

                legendElements <- generateHorizontalLegends(legendCategory)

                pathogenPairList <- list(
                    "Escherichia coli" = "Third-generation cephalosporins",
                    "Staphylococcus aureus" = "Methicillin"
                )

                plotHeights <- c()
                filtersList <- list()

                plotList <- lapply(1:length(pathogenPairList), function(pathogenPairIdx) {
                    cPathogenPair <- pathogenPairList[pathogenPairIdx]
                    pathogenName <- names(cPathogenPair)
                    antibioticGroup <- cPathogenPair

                    tmpDF <- sdgIndicatorDF() %>% filter(AntibioticGroup == antibioticGroup)

                    plotHeights <<- c(plotHeights, 350)


                    filters <- list(
                        list(
                            "CTAs" = CTAsName(),
                            "Infection Type" = specimenName(),
                            "Pathogen" = setPathogenNameItalic(names(cPathogenPair)),
                            "Resistance" = cPathogenPair
                        )
                    )
                    filtersList <<- append(filtersList, filters)

                    getSDGDemographicsAgegroupPlot(tmpDF, legendCategory, isDownload = TRUE)
                })

                names(plotList) <- unname(pathogenPairList)

                fn <- data.frame(fnText = sprintf("Percentages are calculated considering total BCIs with AST. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown)."))

                g_getMultiImageZipDownloader(
                    plotList = plotList,
                    file = con,
                    plotTitle = sprintf("Sustainable Development Goals (SDG) AMR Indicators (%s-%s)", min(g_yearRange), max(g_yearRange)),
                    plotHeights = plotHeights,
                    filtersList = filtersList,
                    fn = fn,
                    legend = legendElements
                )
            },
            contentType = "application/zip"
        )

        output[["plot-cta-resistance-individual-dl-img"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Resistance to individual antibiotics (%s)_%s_(%s_%s).png", max(g_yearRange), CTAsName(), specimenName(), input[["resistance-individual-macrobial-pathogen-select"]]))
            },
            content = function(con) {
                legendCategory <- setNames("Total BCIs", g_primaryColour)

                legendElements <- generateHorizontalLegends(legendCategory)
                cPathogen <- input[["resistance-individual-macrobial-pathogen-select"]]

                tmpDF <- resistanceDF()

                plotHeights <- c()


                filters <- list(
                    "CTAs" = CTAsName(),
                    "Infection Type" = specimenName(),
                    "Pathogen" = setPathogenNameItalic(cPathogen)
                )

                if (nrow(tmpDF) == 0) {
                    plotHeights <- 350

                    fig <- createNotAvailablePlot(mr = 0, ml = 0)
                } else {
                    tmpDF <- setResistantGroupOrder(tmpDF)

                    rowCount <- length(unique(tmpDF$antibiotic))
                    plotHeights <- round(60 * rowCount + (240 / rowCount))

                    fig <- getDemographicsAgeGroupPlot(tmpDF, legendCategory, isDownload = TRUE)
                }

                fn <- data.frame(fnText = "Percentages are calculated considering total BCIs with AST. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown).")

                g_getImageDownloader(fig, con,
                    plotTitle = sprintf("Resistance to individual antibiotics (%s)", max(g_yearRange)),
                    height = plotHeights,
                    filters = filters,
                    legend = legendElements,
                    fn = fn
                )
            }
        )

        output[["plot-cta-frequency-allCase-dl-img"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Frequency of drug-resistant BCIs (%s)_%s.zip", max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                specimenName <- reactiveData$cSpecimen

                pathogen_data <- frequencyPathogenDF()
                resistant_data <- frequencyResistantDF()

                freqPathogenDF <- setFrequencyPathogenOrder(pathogen_data, reactiveData$cSpecimen, reactiveData)
                freqResistDF <- setFrequencyResistantOrder(resistant_data, reactiveData)

                barColors <- getFrequencyColorCategory(reactiveData$frequencyOrder)

                legendElements <- generateHorizontalLegends(barColors, extraClass = "legend-inline")

                attachFreqDrugResistTitle <- function(fig, title) {
                    fig <- fig %>% layout(
                        title = list(
                            x = 0,
                            y = 1.02,
                            yref = "paper",
                            xref = "container",
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY,
                                color = g_primaryColour
                            ),
                            text = title
                        )
                    )

                    return(fig)
                }

                marginTop <- 60

                freqPathogenPlot <- getFrequencyPathogenPlot(freqPathogenDF, barColors = barColors, mt = marginTop, isDownload = TRUE)
                freqPathogenPlot <- attachFreqDrugResistTitle(
                    fig = freqPathogenPlot,
                    title = "Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients"
                )

                freqResistPlot <- getFrequencyResistantPlot(freqResistDF, barColors = barColors, mt = marginTop, isDownload = TRUE)
                freqResistPlot <- attachFreqDrugResistTitle(
                    fig = freqResistPlot,
                    title = "Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients"
                )
                if (nrow(freqPathogenDF) > 0) {
                    freqPathogenPlotHeight <- (nrow(freqPathogenDF) * 75) + 64 + marginTop
                } else {
                    freqPathogenPlotHeight <- 350
                }

                if (nrow(freqResistDF) > 0) {
                    freqResistPlotHeight <- (30 * nrow(freqResistDF)) + 64 + marginTop
                } else {
                    freqResistPlotHeight <- 350
                }
                # Preparing params to pass into g_getMultiImageZipDownloader

                # creating named list for plots. the name here would be used as a filename inside a zip
                plotList <- list(
                    "Frequency of bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients" = freqPathogenPlot,
                    "Frequency of drug-resistant bloodstream BCIs due to bacterial pathogens under surveillance per 100 000 tested patients" = freqResistPlot
                )

                # set height for individual image
                plotHeights <- c(freqPathogenPlotHeight, freqResistPlotHeight)

                # set filters at the top of plot, since everything is the same for all plots we are replicating it
                filters <- list(
                    list(
                        "CTAs" = CTAsName(),
                        "Infection Type" = specimenName()
                    )
                )
                filtersList <- rep(filters, length(plotList))

                fn <- data.frame(fnText = "Observations (i.e., frequencies per 100 000 tested patients) based on < 10 BCIs with AST, are excluded from the plot.")

                # Calling multi image downloader to turn it into zip
                g_getMultiImageZipDownloader(
                    plotList = plotList,
                    file = con,
                    plotTitle = sprintf("Frequency of drug-resistant BCIs (%s)", max(g_yearRange)),
                    plotHeights = plotHeights,
                    width = 1000,
                    filtersList = filtersList,
                    legend = legendElements,
                    fn = fn
                )
            },
            contentType = "application/zip"
        )

        output[["plot-cta-freq-demographic-origin-dl-img"]] <- downloadHandler(
            filename = function() {
                return(sprintf("Frequency of drug-resistant BCIs by patient demographics and infection origin (%s)_%s.zip", max(g_yearRange), CTAsName()))
            },
            content = function(con) {
                dfList <- list()
                xm_data <- frequencyDemographicsDF()

                if (reactiveData$cSpecimen == "BLOOD") {
                    df_sdg <- xm_data %>% prepareFrequencySelectedFilter(reactiveData$cSpecimen, isSDG = TRUE)
                    dfList <- append(dfList, list("Frequency of bloodstream BCIs due to Sustainable Development Goals (SDG)" = df_sdg))
                }
                df_other <- xm_data %>% prepareFrequencySelectedFilter(reactiveData$cSpecimen)
                dfList <- append(dfList, list("Frequency of selected drug resistant bloodstream BCIs" = df_other))

                completeDemographicPlots <- list()

                plotHeights <- c()

                for (i in 1:length(dfList)) {
                    df <- dfList[[i]]

                    availablePathogen <- unique(df$PathogenName) %>% sort()

                    if (length(availablePathogen) > 0) {
                        demographicPlots <- lapply(availablePathogen, function(cPathogen) {
                            availableAntibiotic <- df %>%
                                filter(Specimen == reactiveData$cSpecimen, PathogenName == cPathogen) %>%
                                select(AntibioticGroup) %>%
                                distinct() %>%
                                unlist() %>%
                                sort()

                            demographicPlot <- lapply(1:length(availableAntibiotic), function(antibioticIdx) {
                                cAntibiotic <- availableAntibiotic[antibioticIdx]

                                df <- df %>% filter(InterpretableAST >= 10)
                                tmpDF <- df %>% filter(AntibioticGroup == cAntibiotic, PathogenName == cPathogen)
                                tmpDF <- tmpDF %>% mutate(PercentResistant = ((coalesce(Resistant, 0) / (coalesce(InterpretableAST, 0)) * 100)))

                                tmpDF <- tmpDF %>%
                                    as.data.frame() %>%
                                    group_by(gender, agegroup, origin) %>%
                                    slice_max(PercentResistant) %>%
                                    as.data.frame() %>%
                                    distinct()

                                if (nrow(tmpDF) > 0) {
                                    uniqueDemographics <- tmpDF %>%
                                        select(agegroup, origin) %>%
                                        distinct()

                                    if (!is.null(uniqueDemographics) && nrow(uniqueDemographics) >= 9) {
                                        frequencyDemographicPlot <- getFrequencyDemographicsPlotGroup(tmpDF,
                                            iso3 = cta_select(),
                                            specimen = reactiveData$cSpecimen,
                                            pathogenName = cPathogen,
                                            antibioticGroup = cAntibiotic,
                                            isDownload = TRUE
                                        )

                                        plotHeights <<- c(plotHeights, 750)
                                    } else {
                                        frequencyDemographicPlot <- createNotAvailablePlot("No data available", mr = 0, ml = 0, mt = 75)

                                        plotHeights <<- c(plotHeights, 350)
                                    }
                                } else {
                                    frequencyDemographicPlot <- createNotAvailablePlot("No data available", mr = 0, ml = 0, mt = 75)

                                    plotHeights <<- c(plotHeights, 350)
                                }

                                frequencyDemographicPlot <- frequencyDemographicPlot %>%
                                    layout(
                                        title = list(
                                            x = 0,
                                            y = 1.25,
                                            xref = "container",
                                            yref = "paper",
                                            align = "left",
                                            xanchor = "left",
                                            yanchor = "bottom",
                                            text = sprintf(
                                                "%s-resistant %s",
                                                cAntibiotic,
                                                setPathogenNameItalic(cPathogen)
                                            ),
                                            showarrow = FALSE,
                                            font = list(
                                                size = P_DL_GRAPH_TITLE_FONTSIZE,
                                                family = P_FONT_FAMILY,
                                                color = g_primaryColour
                                            )
                                        )
                                    )

                                frequencyDemographicPlot
                            })
                            setNames(demographicPlot, sprintf("%s-resistant %s", availableAntibiotic, cPathogen))
                        })
                    } else {
                        cPanelName <- names(dfList[i])

                        plotHeights <- c(plotHeights, 350)
                        fig <- list(createNotAvailablePlot("No data available", mr = 0, ml = 0))

                        demographicPlots <- list(fig)
                        demographicPlots <- setNames(demographicPlots, cPanelName)
                    }

                    demographicPlots <- unlist(demographicPlots, recursive = FALSE)

                    completeDemographicPlots <- append(completeDemographicPlots, demographicPlots)
                }

                filters <- list(
                    list(
                        "CTAs" = CTAsName(),
                        "Infection Type" = specimenName()
                    )
                )
                filtersList <- rep(filters, length(completeDemographicPlots))



                legendCategory <- setNames(
                    c("Female", "Male"),
                    c(g_primaryColour, g_tertiaryColour)
                )


                legendElements <- generateHorizontalLegends(legendCategory)

                fn <- data.frame(fnText = "Frequency observations per 100,000 tested patients based on < 10 BCIs with AST, are excluded from the plots.")

                # Calling multi image downloader to turn it into zip
                g_getMultiImageZipDownloader(
                    plotList = completeDemographicPlots,
                    file = con,
                    plotTitle = sprintf("Frequency of drug-resistant BCIs by patient demographics and infection origin (%s)", max(g_yearRange)),
                    plotHeights = plotHeights,
                    width = 1000,
                    filtersList = filtersList,
                    legend = legendElements,
                    fn = fn
                )
            },
            contentType = "application/zip"
        )



        # pdf modal handling ------------------------------------------------------

        output$reportModalContent <- renderUI({
            div(
                class = "modalContent",
                hr(class = "hrLine"),
                # p("Please select what to include in the Global AMR data PDF report download. You may select multiple options"),
                div(
                    class = "amr-filter", style = "width: 100%",
                    selectizeInput(ns("pdf_year_select"),
                        label = "Select year for 'Resistance to individual antibiotics' and frequency themes",
                        choices = g_amr_year_range
                    )
                )
            )
        })

        # pdf download ------------------------------------------------------------

        output$confirm <- downloadHandler(
            filename = function() {
                return(paste0(
                    "CTA-AMR-report-",
                    stri_trans_general(filter(EI_Countrydta, Iso3 == cta_select())$CountryTerritoryArea, id = "Latin-ASCII"),
                    ".html"
                ))
            },
            content = function(con) {
                library(svglite)
                return(NULL)

                function_list <- list(
                    getSDGIndicatorSection = getSDGIndicatorSection,
                    getResistanceAntimicrobialSection = getResistanceAntimicrobialSection,
                    getFrequencySection = getFrequencySection,
                    getFrequencyDemographicOriginSection = getFrequencyDemographicOriginSection,
                    getSpecimenInfobox = getSpecimenInfobox # df, popDF, specimen, year
                )

                data_list <- list(
                    allCaseDF = allCaseDF,
                    SDGDemographicsDF = prepareFrequencySelectedFilter(completeDataDF(), "BLOOD", isSDG = TRUE),
                    selectedDemographicsDF_Blood = prepareFrequencySelectedFilter(completeDataDF(), "BLOOD"),
                    selectedDemographicsDF_Urine = prepareFrequencySelectedFilter(completeDataDF(), "URINE"),
                    popDF = popDF
                )

                pdfInfo <- cta_amr_generate_pdf_dl(
                    select_year = max(g_yearRange),
                    select_country = cta_select(),
                    data_list = data_list,
                    function_list = function_list,
                    resist_year = input$pdf_year_select,
                    freq_year = input$pdf_year_select,
                    freq_origin_year = input$pdf_year_select
                )

                runjs("$('#cta-profiles-amr_module-cta_amr_dl_pdf').modal('hide');")

                rmarkdown::render(
                    input = "source/reports/report-template.rmd",
                    envir = new.env(parent = globalenv()),
                    output_file = con,
                    params = list(
                        inputQMD = pdfInfo$inputs,
                        contentQMD = pdfInfo$contents
                    )
                )
            }
        )
    })
}
