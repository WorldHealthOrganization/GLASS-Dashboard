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

AMU_module_server <- function(id, cta_select) {
    source("source/pages/CTA/AMU_module/CTA_AMU_report.R")

    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns

            fn_index_version <- paste0("ATC/DDD index version: 2023", "<br>")
            fn_add_index_version <- function() {
                data.frame("fn" = "", "fn_l" = "", "fnText" = fn_index_version)
            }

            # Functions ------------------------------------------------------------

            appendLocName <- function(str) {
                paste0(str, " - ", country())
            }

            # Hover template helper functions
            hoverDIDformat <- function(year, groupname, did) {
                getHoverTemplate(
                    paste0(country(), ", ", year),
                    paste0(groupname, ": ", formatDecimalAsText(did), " DDD/1000 inh./day")
                )
            }

            hoverDIDPropformat <- function(year, groupname, did, prop, consumptiontype = "antibiotics", groupLineBreak = FALSE) {
                getHoverTemplate(
                    paste0(country(), ", ", year),
                    paste0(groupname, ifelse(groupLineBreak, ":<br>", ": "), formatDecimalAsText(did), " DDD/1000 inh./day (", formatDecimalAsText(prop), "% of ", consumptiontype, " use)")
                )
            }

            hoverPropDIDformat <- function(year, groupname, prop, consumptiontype, did, groupLineBreak = FALSE) {
                getHoverTemplate(
                    paste0(country(), ", ", year),
                    paste0(
                        groupname, ifelse(groupLineBreak, ":<br>", ": "),
                        if_else(consumptiontype == "antibiotics", "", "<br>"),
                        formatDecimalAsText(prop), "% of ", consumptiontype, " use (",
                        formatDecimalAsText(did), " DDD/1000 inh./day)"
                    )
                )
            }

            # Reactives - general --------------------------------------------------

            country <- reactive({
                (EI_Countrydta %>%
                    select(CountryTerritoryArea, COUNTRY = Iso3) %>%
                    filter(COUNTRY == cta_select())
                )$CountryTerritoryArea
            })

            # Reactives - data -----------------------------------------------------

            amcSummary <- reactive({
                amu_summary %>% filter(COUNTRY == cta_select(), YEAR %in% g_yearRange)
            })

            amcFiltered <- reactive({
                data_AMU %>%
                    filter(COUNTRY == cta_select(), YEAR %in% g_yearRange)
            })

            amcTableData <- reactive({
                data <- amcSummary()
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(data) != 0),
                    "No data for selected filters"
                ))

                # Num formattng
                data <- data %>% mutate(POPULATION = formatBigNumber_V(POPULATION))

                # Handle data avail for previous years
                years <- data.frame(
                    YEAR = g_yearRange %>% rev()
                )

                # Adjust data to include missing years
                data <- left_join(years, data, by = "YEAR") %>% mutate(
                    DATA_AVAIL = case_when(
                        is.na(COVERAGE) ~ "No",
                        TRUE ~ "Yes"
                    )
                )
                data[is.na(data)] <- ""

                return(data)
            })

            amcOverallConsumption <- reactive({
                amcFiltered() %>%
                    arrange(desc(YEAR)) %>%
                    group_by(COUNTRY, am_groups, YEAR) %>%
                    dplyr::summarize(DDD = sum(DDD), DID = sum(DID)) %>%
                    ungroup() %>%
                    select(COUNTRY, am_groups, YEAR, DID)
            })

            amcConsuptionAtc3 <- reactive({
                amcFiltered() %>%
                    filter(am_groups %like% "Antibacterials") %>%
                    mutate(ATC3 = substr(ATC5, 1, 4)) %>%
                    group_by(COUNTRY, YEAR) %>%
                    dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                    ungroup() %>%
                    group_by(COUNTRY, YEAR, ATC3, TOTAL_DID) %>%
                    dplyr::summarise(DID = sum(DID)) %>%
                    ungroup() %>%
                    mutate(PROP = 100 * DID / TOTAL_DID) %>%
                    left_join(atc_classification, by = c("ATC3" = "CODE")) %>%
                    select(-c(NAME, LEVEL))
            })

            get_atc4_section_data <- function(data) {
                data %>%
                    mutate(ATC4 = substr(ATC5, 1, 5)) %>%
                    group_by(COUNTRY, YEAR) %>%
                    dplyr::mutate(TOTAL_DID = sum(DID)) %>%
                    ungroup() %>%
                    group_by(COUNTRY, YEAR, ATC4, TOTAL_DID) %>%
                    dplyr::summarise(DID = sum(DID)) %>%
                    ungroup() %>%
                    mutate(PROP = 100 * DID / TOTAL_DID) %>%
                    left_join(atc_classification, by = c("ATC4" = "CODE")) %>%
                    select(-c(NAME, LEVEL))
            }

            antibioticATC4Data <- reactive({
                data <- amcFiltered() %>%
                    filter(am_groups == "Antibacterials (ATC J01, A07AA, P01AB)") %>%
                    get_atc4_section_data()

                data
            })

            otherATC4Data <- reactive({
                data <- amcFiltered() %>%
                    filter(am_groups == other_atc4_groups[input$antimicrobial_select]) %>%
                    get_atc4_section_data()

                data
            })

            amcConsuptionAdministration <- reactive({
                amcFiltered() %>%
                    filter(am_groups %like% "Antibacterials") %>%
                    group_by(COUNTRY, YEAR) %>%
                    dplyr::mutate(TOTAL_DDD = sum(DDD)) %>%
                    ungroup() %>%
                    group_by(COUNTRY, YEAR, ROA, TOTAL_DDD) %>%
                    dplyr::summarise(DDD = sum(DDD), DID = sum(DID)) %>%
                    ungroup() %>%
                    mutate(PROP = 100 * DDD / TOTAL_DDD) %>%
                    select(COUNTRY, ROA, DDD, DID, PROP, YEAR) %>%
                    mutate(ROA_NAME = case_when(
                        ROA == "O" ~ "Oral",
                        ROA == "P" ~ "Parenteral",
                        ROA == "I" ~ "Inhalation",
                        ROA == "R" ~ "Rectal"
                    ))
            })

            amcConsuptionAWaReClass <- reactive({
                amcFiltered() %>%
                    filter(am_groups %like% "Antibacterials") %>%
                    # new script additions for 2023
                    mutate(ATC5 = case_when(
                        ATC5 == "J01AA08" & ROA == "O" ~ "J01AA08_O",
                        ATC5 == "J01AA08" & ROA == "P" ~ "J01AA08_P",
                        ATC5 == "J01XX01" & ROA == "O" ~ "J01XX01_O",
                        ATC5 == "J01XX01" & ROA == "P" ~ "J01XX01_P",
                        TRUE ~ ATC5
                    )) %>%
                    mutate(ATC5 = as.character(ATC5)) %>%
                    # ###
                    left_join(atc_aware, by = c("ATC5")) %>%
                    group_by(COUNTRY, AWR, YEAR) %>%
                    dplyr::summarise(DDD = sum(DDD), DID = sum(DID)) %>%
                    ungroup() %>%
                    group_by(COUNTRY, YEAR) %>%
                    dplyr::mutate(TOTAL_DDD = sum(DDD)) %>%
                    mutate(PROP = 100 * DDD / TOTAL_DDD) %>%
                    ungroup() %>%
                    select(COUNTRY, AWR, DID, DDD, PROP, YEAR) %>%
                    mutate(AWR_NAME = case_when(
                        AWR == "A" ~ "Access",
                        AWR == "W" ~ "Watch",
                        AWR == "R" ~ "Reserve",
                        TRUE ~ "Not classified/Not recommended"
                    ))
            })

            amcConsuptionDU75 <- reactive({
                data <- amcFiltered() %>%
                    amcConsuptionDU75Handling()

                data_all <- filter(data, ROA == "TOT") %>%
                    amcConsuptionDU75TextCombination() %>%
                    rename("text_all" = "text")
                data_o <- filter(data, ROA == "O") %>%
                    amcConsuptionDU75TextCombination() %>%
                    rename("text_o" = "text")
                data_p <- filter(data, ROA == "P") %>%
                    amcConsuptionDU75TextCombination() %>%
                    rename("text_p" = "text")

                data_all %>%
                    left_join(data_o, by = "YEAR") %>%
                    left_join(data_p, by = "YEAR")
            })

            amcConsuptionDU75Handling <- function(data) {
                total_case <- data %>% # data_AMU
                    # filter(COUNTRY=="CIV")%>%
                    ungroup() %>%
                    filter(am_groups == "Antibacterials (ATC J01, A07AA, P01AB)") %>%
                    group_by(
                        ATC5,
                        YEAR,
                        COUNTRY
                    ) %>%
                    dplyr::summarise(ATC_DID = sum(DID)) %>%
                    ungroup() %>%
                    group_by(
                        YEAR,
                        COUNTRY
                    ) %>%
                    dplyr::mutate(TOTAL_DID = sum(ATC_DID)) %>%
                    dplyr::arrange(desc(ATC_DID)) %>%
                    dplyr::mutate(PROP = ATC_DID / TOTAL_DID, CUM_PROP = cumsum(PROP)) %>%
                    dplyr::filter(CUM_PROP <= head(CUM_PROP[CUM_PROP >= 0.75], 1)) %>%
                    dplyr::mutate(PROP = round(PROP, digits = 3) * 100) %>%
                    dplyr::mutate(CUM_PROP = round(CUM_PROP, digits = 3) * 100) %>%
                    left_join(atc_classification, by = c("ATC5" = "CODE")) %>%
                    select(-c(NAME, LEVEL)) %>%
                    left_join(atc_aware) %>%
                    mutate(ROA = "TOT") %>%
                    mutate(ATC_DU75 = paste0(ATC_NAME, " (", PROP, ")")) %>%
                    select(
                        YEAR,
                        COUNTRY,
                        ROA,
                        AWR, ## this is for the color code
                        ATC_NAME, ## this is for "Antibacterial agents (ATC5)"
                        ATC_DU75,
                        ATC_DID, ### this is for "DDD/1000inh./day"
                        PROP, ### this is for "Percentage (%)"
                        CUM_PROP ### this is for "Cumulative percentage (%)"
                    )
                ### this is to calculate DU75 for the Oral and Parenteral. At the end you bind the Total
                DATA_DU75 <- data %>%
                    filter(ROA %in% c("O", "P")) %>%
                    # filter(COUNTRY=="CIV")%>%
                    ungroup() %>%
                    filter(am_groups == "Antibacterials (ATC J01, A07AA, P01AB)") %>%
                    group_by(
                        ATC5,
                        ROA, ### here the filter "ROA" will depend on the choice made by the user
                        YEAR, #
                        COUNTRY # no need since the dataset is already filter
                    ) %>%
                    dplyr::summarise(ATC_DID = sum(DID)) %>%
                    ungroup() %>%
                    group_by(
                        ROA, ### here the filter "ROA" will depend on the choice made by the user
                        YEAR, #
                        COUNTRY # no need since the dataset is already filter
                    ) %>%
                    dplyr::mutate(TOTAL_DID = sum(ATC_DID)) %>%
                    dplyr::arrange(desc(ATC_DID)) %>%
                    dplyr::mutate(PROP = ATC_DID / TOTAL_DID, CUM_PROP = cumsum(PROP)) %>%
                    dplyr::filter(CUM_PROP <= head(CUM_PROP[CUM_PROP >= 0.75], 1)) %>%
                    dplyr::mutate(PROP = round(PROP, digits = 3) * 100) %>%
                    dplyr::mutate(CUM_PROP = round(CUM_PROP, digits = 3) * 100) %>%
                    left_join(atc_classification, by = c("ATC5" = "CODE")) %>%
                    select(-c(NAME, LEVEL)) %>%
                    left_join(atc_aware) %>%
                    mutate(ATC_DU75 = paste0(ATC_NAME, " (", PROP, ")")) %>%
                    select(
                        YEAR,
                        COUNTRY,
                        ROA,
                        AWR, ## this is for the color code
                        ATC_NAME, ## this is for "Antibacterial agents (ATC5)"
                        ATC_DU75,
                        ATC_DID, ### this is for "DDD/1000inh./day"
                        PROP, ### this is for "Percentage (%)"
                        CUM_PROP ### this is for "Cumulative percentage (%)"
                    ) %>%
                    ## finally we bind the DU75 total
                    bind_rows(total_case)

                return(DATA_DU75)
            }

            amcConsuptionDU75TextCombination <- function(data) {
                data %>%
                    mutate(
                        color = case_when(
                            AWR == "A" ~ "#609F0A",
                            AWR == "W" ~ "#BF8F00",
                            AWR == "R" ~ "#CC0100",
                            is.na(AWR) ~ "#8D8989",
                            TRUE ~ "#000000"
                        )
                        # styleEqual(c("A", "W", "R", NA), c('#DCEFD6','#FFF5CC','#FACDD0','#F6F6F6'))
                    ) %>%
                    arrange(desc(PROP)) %>%
                    mutate(
                        # PROP_text = paste0(ATC_NAME, " (",PROP,"%)")
                        PROP_text = paste0("<span style='color: ", color, ";'>", ATC_NAME, " (", PROP, "%)</span>")
                    ) %>%
                    group_by(YEAR) %>%
                    # arrange(desc(PROP)) %>%
                    summarise(text = paste(PROP_text, sep = ",<br>", collapse = ",<br>")) %>% #
                    ungroup() %>%
                    arrange(desc(YEAR))
            }

            # Reactives - plots ----------------------------------------------------

            # Overall use
            overallConsuptionPlot <- function(download = FALSE, isPDF = FALSE) {
                data <- amcOverallConsumption()

                # mutate data into cols based on groups, generate hover template
                plotdat <- data.frame(YEAR = unique(data$YEAR)) %>%
                    left_join(select(filter(data, am_groups == "Antibacterials (ATC J01, A07AA, P01AB)"), YEAR, "antibacterials_did" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, am_groups == "Antimycotics and antifungals for systemic use (J02, D01B)"), YEAR, "antimycotics_did" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, am_groups == "Drugs for the treatment of tuberculosis (ATC J04A)"), YEAR, "drugs_did" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, am_groups == "Antivirals for systemic use (ATC J05)"), YEAR, "antivirals_did" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, am_groups == "Antimalarials (ATC P01B)"), YEAR, "antimalarials_did" = DID), by = "YEAR") %>%
                    mutate(
                        antibacterials_hover = hoverDIDformat(YEAR, "Antibiotics (ATC J01, A07AA, P01AB)", antibacterials_did),
                        antimycotics_hover = hoverDIDformat(YEAR, "Antimycotics and antifungals for systemic use (ATC J02, D01B)", antimycotics_did),
                        drugs_hover = hoverDIDformat(YEAR, "Drugs for the treatment of tuberculosis (ATC J04A)", drugs_did),
                        antivirals_hover = hoverDIDformat(YEAR, "Antivirals for systemic use (ATC J05)", antivirals_did),
                        antimalarials_hover = hoverDIDformat(YEAR, "Antimalarials (ATC P01B)", antimalarials_did)
                    )

                # Handle cases where data comparabilty is not Y
                dat_comparability <- left_join(
                    mutate(plotdat, COUNTRY = unique(data$COUNTRY)),
                    select(amcSummary(), COUNTRY, YEAR, Comparability),
                    by = c("COUNTRY", "YEAR")
                ) %>% select(COUNTRY, YEAR, Comparability)

                if (!all(dat_comparability$Comparability == "Y")) {
                    # Handle case with breaks
                    years_list <- sapply(1:nrow(dat_comparability), function(idx) {
                        dat_row <- dat_comparability[idx, ]
                        if (dat_row$Comparability == "Y") {
                            c(dat_row$YEAR)
                        } else {
                            c(NA, dat_row$YEAR)
                        }
                    }) %>% unlist()

                    years_list <- data.frame(YEAR = as.numeric(years_list))

                    plotdat <- left_join(years_list, plotdat, by = "YEAR")
                }

                # graph ranges
                yearMin <- min(g_yearRange) - 0.1
                yearMax <- max(g_yearRange) + 0.1
                didMax <- max(data$DID) + 1

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                tick_freq <- case_when(
                    max(data$DID) < 30 ~ 5,
                    max(data$DID) < 60 ~ 10,
                    max(data$DID) < 250 ~ 20,
                    TRUE ~ 50
                )

                # generate graph
                fig <- plot_ly(
                    plotdat,
                    x = ~YEAR, y = ~antibacterials_did, color = I("#4574C7"), name = "Antibiotics", type = "scatter", mode = "lines", height = plot_height, width = plot_width,
                    hoverinfo = ~antibacterials_hover, hovertemplate = ~antibacterials_hover, hoverlabel = list(bgcolor = "white", color = "black", font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE - 2))
                ) %>%
                    add_trace(x = ~YEAR, y = ~antimycotics_did, color = I("#EE7D31"), name = "Antifungals", hoverinfo = ~antimycotics_hover, hovertemplate = ~antimycotics_hover) %>%
                    add_trace(x = ~YEAR, y = ~antivirals_did, color = I("#00B050"), name = "Antivirals", hoverinfo = ~antivirals_hover, hovertemplate = ~antivirals_hover) %>%
                    add_trace(x = ~YEAR, y = ~drugs_did, color = I("#FF0000"), name = "Antituberculosis medicines", hoverinfo = ~drugs_hover, hovertemplate = ~drugs_hover) %>%
                    add_trace(x = ~YEAR, y = ~antimalarials_did, color = I("#9467BD"), name = "Antimalarials", hoverinfo = ~antimalarials_hover, hovertemplate = ~antimalarials_hover) %>%
                    layout(
                        showlegend = FALSE,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickvals = g_yearRange, ticktext = g_yearRange, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "DDD/1000 inh./day", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            range = list(0, didMax), dtick = tick_freq, tick0 = 0,
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)

                # handle symbols
                fig <- fig %>%
                    add_markers(
                        x = ~YEAR, y = ~antibacterials_did,
                        marker = list(symbol = "square", color = "#4574C7", size = 7.5)
                    ) %>%
                    add_markers(
                        x = ~YEAR, y = ~antimycotics_did,
                        marker = list(symbol = "circle", color = "#EE7D31", size = 7.5),
                        hoverinfo = ~antimycotics_hover, hovertemplate = ~antimycotics_hover
                    ) %>%
                    add_markers(
                        x = ~YEAR, y = ~antivirals_did,
                        marker = list(symbol = "diamond", color = "#00B050", size = 7.5),
                        hoverinfo = ~antivirals_hover, hovertemplate = ~antivirals_hover
                    ) %>%
                    add_markers(
                        x = ~YEAR, y = ~drugs_did,
                        marker = list(symbol = "star-triangle-up", color = "#FF0000", size = 7.5),
                        hoverinfo = ~drugs_hover, hovertemplate = ~drugs_hover
                    ) %>%
                    add_markers(
                        x = ~YEAR, y = ~antimalarials_did,
                        marker = list(symbol = "x", color = "#9467BD", size = 7.5),
                        hoverinfo = ~antimalarials_hover, hovertemplate = ~antimalarials_hover
                    )

                fig
            }

            # Use by pharmacological subgroup (ATC3)
            atc3Plot <- function(download = FALSE, isPDF = FALSE) {
                # generate hover template
                data <- amcConsuptionAtc3() %>%
                    mutate(
                        hovertext = hoverDIDPropformat(YEAR, ATC_NAME, DID, PROP, groupLineBreak = TRUE),
                        assure_names = 0
                    )

                # create order for color and label
                baseDF <- data %>% left_join(atc_colors, by = c("ATC3" = "ATC"))
                colorOrder <- baseDF[!duplicated(baseDF$ATC3), ] %>%
                    arrange(ATC3) %>%
                    select(COLOR) %>%
                    unlist() %>%
                    as.vector()

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(data,
                    x = ~YEAR,
                    y = ~DID,
                    color = ~ATC3,
                    colors = colorOrder,
                    type = "bar",
                    height = plot_height, width = plot_width,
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
                    add_trace(x = ~YEAR, y = ~assure_names) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "DDD/1000 inh./day", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)
                fig
            }

            atc3PercentagePlot <- function(download = FALSE, isPDF = FALSE) {
                # generate hover template
                data <- amcConsuptionAtc3() %>%
                    mutate(
                        hovertext = hoverPropDIDformat(YEAR, ATC_NAME, PROP, "antibiotics", DID, groupLineBreak = TRUE)
                    )

                # create order for color
                baseDF <- data %>% left_join(atc_colors, by = c("ATC3" = "ATC"))
                colorOrder <- baseDF[!duplicated(baseDF$ATC3), ] %>%
                    arrange(ATC3) %>%
                    select(COLOR) %>%
                    unlist() %>%
                    as.vector()

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(data,
                    x = ~YEAR,
                    y = ~PROP,
                    color = ~ATC3,
                    colors = colorOrder,
                    type = "bar",
                    height = plot_height, width = plot_width,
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
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "Percentage (%)", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY),
                            dtick = 20, tick0 = 0,
                            tickmode = "linear",
                            range = c(0, 100)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)

                fig
            }

            atc4Plot <- function(atc_data, color_data, am_group = "antibiotics", download = FALSE, isPDF = FALSE) {
                # generate hover template
                data <- atc_data() %>%
                    mutate(
                        hovertext = hoverDIDPropformat(YEAR, ATC_NAME, DID, PROP, am_group, groupLineBreak = TRUE),
                        assure_names = 0
                    )

                colorOrder <- color_data() %>%
                    select(COLOR) %>%
                    unlist() %>%
                    as.vector()

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(data,
                    x = ~YEAR,
                    y = ~DID,
                    color = ~ATC4,
                    colors = colorOrder,
                    type = "bar",
                    height = plot_height, width = plot_width,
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
                    add_trace(x = ~YEAR, y = ~assure_names) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "DDD/1000 inh./day", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)
                fig
            }

            atc4PercentagePlot <- function(atc4_data, color_data, am_group = "antibiotics", download = FALSE, isPDF = FALSE) {
                # generate hover template
                data <- atc4_data() %>%
                    mutate(
                        hovertext = hoverPropDIDformat(YEAR, ATC_NAME, PROP, am_group, DID)
                    )

                colorOrder <- color_data() %>%
                    select(COLOR) %>%
                    unlist() %>%
                    as.vector()

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(data,
                    x = ~YEAR,
                    y = ~PROP,
                    color = ~ATC4,
                    colors = colorOrder,
                    type = "bar",
                    height = plot_height, width = plot_width,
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
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "Percentage (%)", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY),
                            dtick = 20, tick0 = 0,
                            tickmode = "linear",
                            range = c(0, 100)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)

                fig
            }

            # Use by route of administration
            routeofAdminPlot <- function(download = FALSE, isPDF = FALSE) {
                data <- amcConsuptionAdministration()

                # mutate data into cols based on groups, generate hover template
                plotdat <- data.frame(YEAR = unique(data$YEAR)) %>%
                    left_join(select(filter(data, ROA_NAME == "Oral"), YEAR, "prop_oral" = PROP, "did_oral" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Parenteral"), YEAR, "prop_parenteral" = PROP, "did_parenteral" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Inhalation"), YEAR, "prop_inhalation" = PROP, "did_inhalation" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Rectal"), YEAR, "prop_rectal" = PROP, "did_rectal" = DID), by = "YEAR") %>%
                    mutate(
                        oral_hover = hoverDIDPropformat(YEAR, "Oral", did_oral, prop_oral, "antibiotics"),
                        parenteral_hover = hoverDIDPropformat(YEAR, "Parenteral", did_parenteral, prop_parenteral, "antibiotics"),
                        inhalation_hover = hoverDIDPropformat(YEAR, "Inhalation", did_inhalation, prop_inhalation, "antibiotics"),
                        rectal_hover = hoverDIDPropformat(YEAR, "Rectal", did_rectal, prop_rectal, "antibiotics")
                    )

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(plotdat,
                    x = ~YEAR, y = ~did_oral, color = I("#89B9E1"), name = "Oral", type = "bar", height = plot_height, width = plot_width,
                    hoverinfo = ~oral_hover, hovertemplate = ~oral_hover, hoverlabel = list(bgcolor = "white", color = "black", font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE - 2))
                ) %>%
                    add_trace(x = ~YEAR, y = ~did_parenteral, color = I("#869876"), name = "Parenteral", hoverinfo = ~parenteral_hover, hovertemplate = ~parenteral_hover) %>%
                    add_trace(x = ~YEAR, y = ~did_inhalation, color = I("#D37F58"), name = "Inhalation", hoverinfo = ~inhalation_hover, hovertemplate = ~inhalation_hover) %>%
                    add_trace(x = ~YEAR, y = ~did_rectal, color = I("#DFDD79"), name = "Rectal", hoverinfo = ~rectal_hover, hovertemplate = ~rectal_hover) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "DDD/1000 inh./day", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)

                fig
            }

            # Use by route of administration
            routeofAdminPercentagePlot <- function(download = FALSE, isPDF = FALSE) {
                data <- amcConsuptionAdministration()

                # mutate data into cols based on groups, generate hover template
                plotdat <- data.frame(YEAR = unique(data$YEAR)) %>%
                    left_join(select(filter(data, ROA_NAME == "Oral"), YEAR, "prop_oral" = PROP, "did_oral" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Parenteral"), YEAR, "prop_parenteral" = PROP, "did_parenteral" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Inhalation"), YEAR, "prop_inhalation" = PROP, "did_inhalation" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, ROA_NAME == "Rectal"), YEAR, "prop_rectal" = PROP, "did_rectal" = DID), by = "YEAR") %>%
                    mutate(
                        oral_hover = hoverPropDIDformat(YEAR, "Oral", prop_oral, "antibiotics", did_oral),
                        parenteral_hover = hoverPropDIDformat(YEAR, "Parenteral", prop_parenteral, "antibiotics", did_parenteral),
                        inhalation_hover = hoverPropDIDformat(YEAR, "Inhalation", prop_inhalation, "antibiotics", did_inhalation),
                        rectal_hover = hoverPropDIDformat(YEAR, "Rectal", prop_rectal, "antibiotics", did_rectal)
                    )

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                # generate graph
                fig <- plot_ly(plotdat,
                    x = ~YEAR, y = ~prop_oral, color = I("#89B9E1"), name = "Oral", type = "bar", height = plot_height, width = plot_width,
                    hoverinfo = ~oral_hover, hovertemplate = ~oral_hover, hoverlabel = list(bgcolor = "white", color = "black", font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE - 2))
                ) %>%
                    add_trace(x = ~YEAR, y = ~prop_parenteral, color = I("#869876"), name = "Parenteral", hoverinfo = ~parenteral_hover, hovertemplate = ~parenteral_hover) %>%
                    add_trace(x = ~YEAR, y = ~prop_inhalation, color = I("#D37F58"), name = "Inhalation", hoverinfo = ~inhalation_hover, hovertemplate = ~inhalation_hover) %>%
                    add_trace(x = ~YEAR, y = ~prop_rectal, color = I("#DFDD79"), name = "Rectal", hoverinfo = ~rectal_hover, hovertemplate = ~rectal_hover) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black",
                            title = list(text = "Percentage (%)", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY),
                            dtick = 20, tick0 = 0,
                            tickmode = "linear",
                            range = c(0, 100)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)


                # handle additional annotations for pdf
                if (isPDF) {
                    fig <- fig %>% add_annotations(
                        text = paste0(round(plotdat$prop_oral), "%"),
                        x = plotdat$YEAR,
                        y = c(20, 20, 20, 20, 20, 20),
                        xref = "x",
                        yref = "y",
                        font = list( # family = 'Arial',
                            size = P_PDF_PLOT_FONT_SIZE,
                            color = "#000000"
                        ),
                        showarrow = FALSE
                    )
                }

                fig
            }

            # Use by AWaRe classification
            awarePlot <- function(download = FALSE, isPDF = FALSE) {
                data <- amcConsuptionAWaReClass()

                # mutate data into cols based on groups, generate hover template
                plotdat <- data.frame(YEAR = unique(data$YEAR)) %>%
                    left_join(select(filter(data, AWR_NAME == "Access"), YEAR, "prop_access" = PROP, "did_access" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Reserve"), YEAR, "prop_reserve" = PROP, "did_reserve" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Watch"), YEAR, "prop_watch" = PROP, "did_watch" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Not classified/Not recommended"), YEAR, "prop_na" = PROP, "did_na" = DID), by = "YEAR") %>%
                    mutate(
                        access_hover = hoverDIDPropformat(YEAR, "Access", did_access, prop_access),
                        reserve_hover = hoverDIDPropformat(YEAR, "Reserve", did_reserve, prop_reserve),
                        watch_hover = hoverDIDPropformat(YEAR, "Watch", did_watch, prop_watch),
                        na_hover = hoverDIDPropformat(YEAR, "Not classified/Not recommended", did_na, prop_na)
                    )

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                line_70 <- list(
                    color = "#2D7712",
                    width = 2,
                    dash = "dash"
                )

                yAxisGridList <- list(
                    list(
                        type = "line",
                        y0 = 70,
                        y1 = 70,
                        xref = "paper",
                        x0 = 0,
                        x1 = 1,
                        line = line_70,
                        layer = "below"
                    )
                )

                # generate graph
                fig <- plot_ly(plotdat,
                    x = ~YEAR, y = ~did_access, color = I("#53AF32"), name = "Access", type = "bar", height = plot_height, width = plot_width,
                    hoverinfo = ~access_hover, hovertemplate = ~access_hover, hoverlabel = list(bgcolor = "white", color = "black", font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE - 2))
                ) %>%
                    add_trace(x = ~YEAR, y = ~did_watch, color = I("#FFCC00"), name = "Watch", hoverinfo = ~watch_hover, hovertemplate = ~watch_hover) %>%
                    add_trace(x = ~YEAR, y = ~did_reserve, color = I("#E30614"), name = "Reserve", hoverinfo = ~reserve_hover, hovertemplate = ~reserve_hover) %>%
                    add_trace(x = ~YEAR, y = ~did_na, color = I("#9A9A9A"), name = "Not classified/Not recommended", hoverinfo = ~na_hover, hovertemplate = ~na_hover) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, mirror = TRUE, fixedrange = TRUE,
                            linecolor = "black",
                            title = list(text = "DDD/1000 inh./day", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY)
                        ),
                        hoverlabel = list(align = "left")
                    ) %>%
                    config(displayModeBar = FALSE)

                fig
            }

            awarePercentagePlot <- function(download = FALSE, isPDF = FALSE) {
                data <- amcConsuptionAWaReClass()

                # mutate data into cols based on groups, generate hover template
                plotdat <- data.frame(YEAR = unique(data$YEAR)) %>%
                    left_join(select(filter(data, AWR_NAME == "Access"), YEAR, "prop_access" = PROP, "did_access" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Reserve"), YEAR, "prop_reserve" = PROP, "did_reserve" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Watch"), YEAR, "prop_watch" = PROP, "did_watch" = DID), by = "YEAR") %>%
                    left_join(select(filter(data, AWR_NAME == "Not classified/Not recommended"), YEAR, "prop_na" = PROP, "did_na" = DID), by = "YEAR") %>%
                    mutate(
                        access_hover = hoverPropDIDformat(YEAR, "Access", prop_access, "antibiotics", did_access),
                        reserve_hover = hoverPropDIDformat(YEAR, "Reserve", prop_reserve, "antibiotics", did_reserve),
                        watch_hover = hoverPropDIDformat(YEAR, "Watch", prop_watch, "antibiotics", did_watch),
                        na_hover = hoverPropDIDformat(YEAR, "Not classified/Not recommended", prop_na, "antibiotics", did_na)
                    )

                # graph ranges
                yearMin <- min(g_yearRange) - 0.5
                yearMax <- max(g_yearRange) + 0.5

                TICK_FONTSIZE <- ifelse(download, P_DL_TICK_FONTSIZE, P_TICK_FONTSIZE)
                AXES_TITLE_FONTSIZE <- ifelse(download, P_DL_AXES_TITLE_FONTSIZE, P_AXES_TITLE_FONTSIZE)

                plot_height <- NULL
                plot_width <- NULL
                if (isPDF) {
                    plot_height <- P_PDF_PLOT_H
                    plot_width <- P_PDF_PLOT_W
                    TICK_FONTSIZE <- P_PDF_PLOT_FONT_SIZE
                    AXES_TITLE_FONTSIZE <- P_PDF_AMC_PLOT_TITLE_SIZE
                }

                line_70 <- list(
                    color = "#2D7712",
                    width = 2,
                    dash = "dash"
                )
                line_70_layer <- "above"

                yAxisGridList <- list(
                    list(
                        type = "line",
                        y0 = 70,
                        y1 = 70,
                        xref = "paper",
                        x0 = 0,
                        x1 = 1,
                        line = line_70,
                        layer = "below"
                    )
                )

                for (yVal in c(20, 40, 60, 80, 100)) {
                    yaxisGridLine <- list(
                        type = "line",
                        y0 = yVal,
                        y1 = yVal,
                        xref = "paper",
                        x0 = 0,
                        x1 = 1,
                        line = list(
                            color = "#eee",
                            width = 1
                        ),
                        layer = "below"
                    )

                    yAxisGridList <- append(yAxisGridList, list(yaxisGridLine))
                }

                # generate graph
                fig <- plot_ly(plotdat,
                    x = ~YEAR, y = ~prop_access, color = I("#53AF32"), name = "Access", type = "bar", height = plot_height, width = plot_width,
                    hoverinfo = ~access_hover, hovertemplate = ~access_hover, hoverlabel = list(bgcolor = "white", color = "black", font = list(family = P_FONT_FAMILY, size = TICK_FONTSIZE - 2))
                ) %>%
                    add_trace(x = ~YEAR, y = ~prop_watch, color = I("#FFCC00"), name = "Watch", hoverinfo = ~watch_hover, hovertemplate = ~watch_hover) %>%
                    add_trace(x = ~YEAR, y = ~prop_reserve, color = I("#E30614"), name = "Reserve", hoverinfo = ~reserve_hover, hovertemplate = ~reserve_hover) %>%
                    add_trace(x = ~YEAR, y = ~prop_na, color = I("#9A9A9A"), name = "Not classified/Not recommended", hoverinfo = ~na_hover, hovertemplate = ~na_hover) %>%
                    layout(
                        barmode = "stack", showlegend = FALSE,
                        bargap = 0.6,
                        xaxis = list(showline = TRUE, mirror = TRUE, fixedrange = TRUE, linecolor = "black", title = list(text = "Year", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)), tickmode = "linear", tickvals = ~YEAR, ticktext = ~YEAR, tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY), range = list(yearMin, yearMax)),
                        yaxis = list(
                            showline = TRUE, showgrid = FALSE, mirror = TRUE, fixedrange = TRUE,
                            linecolor = "black",
                            title = list(text = "Percentage (%)", font = list(family = P_FONT_FAMILY, size = AXES_TITLE_FONTSIZE)),
                            tickfont = list(size = TICK_FONTSIZE, family = P_FONT_FAMILY),
                            dtick = 20, tick0 = 0,
                            tickmode = "linear",
                            range = c(0, 100)
                        ),
                        hoverlabel = list(align = "left"),
                        shapes = yAxisGridList
                    ) %>%
                    config(displayModeBar = FALSE)

                fig
            }

            # Read more JS ---------------------------------------------------------
            descriptionJSAware <- readmoreJSGeneration(
                init_text = "This section shows the use of antibiotics by AWaRe categories expressed as relative use (percentage) of each category as a proportion of the total antibiotic use. <strong>WHO introduced the AWaRe (Access, Watch, Reserve) classification in 2017</strong> as part of the WHO Model List of Essential Medicines (WHO EML), to guide the selection of antibiotics for common infections based on their spectrum of activity and their potential to contribute to antimicrobial resistance. In 2022, WHO complemented the classification with the <a href='https://iris.who.int/handle/10665/365237' target='_blank'>AWaRe antibiotic book</a>, which provides practical, evidence-based guidance on the empirical use of antibiotics listed in the WHO EML. The AWaRe framework also underpins the only globally endorsed target for antibiotic use: that at least <strong>70% of antibiotics used globally belong to the WHO AWaRe Access group</strong> (the \\\"70% Access target\\\"). This section of the dashboard presents antibiotic use by AWaRe category. Use is first shown as the relative proportion (%) of each category over the total volume reported (Figure 1). It is then presented by CTA, either as a proportion of total antibiotic use (%) or as Defined Daily Doses (DDDs) per 1,000 inhabitants per day (DID), and displayed as CTA distribution (Figure 2) and by CTA (Figure 3). A time series covering the 2016-2023 period is provided at the bottom of the page. Any known data incompleteness or deviations from monitoring total use are described in the footnotes.",
                more_text = paste0(
                    "WHO introduced the AWaRe (Access, Watch, Reserve) classification, in association with the WHO Model List of Essential Medicines (WHO EML), to assist CTAs in optimizing antibiotic use. Since its initial publication in 2017, the classification has been updated every two years, most recently in July 2023. Antibiotics are grouped into three main categories based on their impact on antimicrobial resistance and their activity against multidrug-resistant organisms:",
                    "<ul>",
                    "<li><b style='color:#53AF32;'>Access antibiotics</b> such as amoxicillin and amoxicillin/clavulanate, typically have a narrow spectrum of activity, are generally low-cost, have a good safety profile, and carry a low resistance potential. They are often recommended as first- or second-choice empiric treatments for common infections in the WHO AWaRe antibiotic book. At the 2024 UN General Assembly High-Level Meeting on AMR, countries committed to ensuring that Access antibiotics account for at least 70% of global antibiotic use by 2030.</li>",
                    "<li><b style='color:#FFCC00;'>Watch antibiotics</b> such as ciprofloxacin and ceftriaxone, have a broader spectrum of activity and are generally more expensive. In the WHO AWaRe antibiotic book, they are recommended only as first-choice options for patients with more severe clinical presentations or for infections where pathogens are more likely to be resistant to Access antibiotics - such as upper urinary tract infections (UTIs). Limiting the use of Watch antibiotics to when they are truly necessary is a key target of antibiotic stewardship interventions.</li>",
                    "<li><b style='color:#E30614;'>Reserve antibiotics</b> such as colistin and cefiderocol, are last-resort options used to treat multidrug-resistant infections. While essential Reserve antibiotics should be available in countries where multidrug-resistant organisms are prevalent, avoiding unnecessary or inappropriate use is a critical stewardship priority.</li>",
                    "</ul>",
                    "<br>The analysis presented here includes only substances classified as antibiotics , which are classified according to the ATC code and, where relevant, the route of administration. Since the AWaRe classification does not yet systematically associate Not Recommended antibiotics with ATC codes, all substances not classified as Access, Watch, or Reserve are grouped under \\\"<b style='color:#9A9A9A;'>Not Recommended or Not Classified</b>.\\\" <b style='color:#9A9A9A;'>Not Recommended or Not Classified</b> are combinations of broad-spectrum agents whose use is not supported by evidence or high-quality international guidelines and their use should be minimized."
                ),
                class_name = "ctaAmcAwareMore"
            )

            # Main output block ----------------------------------------------------

            output$antibiotics_section <- renderUI({
                shiny::validate(errorClass = "no-data-plot no-data-plot-padding", need(
                    ((cta_select() %in% data_AMU$COUNTRY) & (cta_select() %in% amu_summary$COUNTRY)),
                    "No Antibiotics data for selected country, territory or area"
                ))

                tagList(
                    generateAMCSectionLayout(
                        "plot-cta-amc-overallconsumption",
                        "Overall use",
                        HTML("
                    <p>GLASS collects AMU data for:
                    <ul><li><strong>Antibiotics:</strong> ATC class J01 <em>Antibacterials for systemic use</em> (excluding methenamine [J01XX05]); ATC class A07AA <em>Intestinal anti-infectives</em> (excluding nystatin [A07AA02], natamycin [A07AA03], and amphotericin B [A07AA07]); and ATC class P01AB <em>Nitroimidazole derivatives</em>.</li></ul>
                    GLASS also invites CTAs to report AMU data for other antimicrobials, notably:
                    <ul>
                    <li><strong>Antifungals:</strong> ATC class J02 <em>Antimycotics for systemic use</em>, ATC class D01B <em>Antifungals for systemic use</em>, and ATC class A07AA <em>Intestinal anti-infectives</em> (only nystatin [A07AA02], natamycin [A07AA03], and amphotericin B [A07AA07]);</li>
                    <li><strong>Antivirals:</strong> ATC class J05 <em>Antivirals for systemic use</em>;</li>
                    <li><strong>Antituberculosis medicines:</strong> ATC class J04A <em>Drugs for the treatment of tuberculosis</em>;</li>
                    <li><strong>Antimalarials:</strong> ATC class P01B <em>Antimalarials</em>.</li>
                    </ul>
                    This section shows the total use by antimicrobial class expressed as DDD per 1,000 inhabitants per day. It showcases the latest available data in the table and the 2016 to 2023 time series graph. Any disruptions in the line indicate incomparability across years due to changes in the national data collection system.</p>
                "),
                        ns("plot_cta_amc_overall_consumption_dl"),
                        uiOutput(ns("overallconsumption"))
                    ),
                    div(
                        class = "cta-tabs amc-nav-tabs",
                        tabsetPanel(
                            id = ns("tabs"),
                            tabPanel(
                                title = "Antibiotics",
                                uiOutput(ns("antibiotics_tab"))
                            ),
                            tabPanel(
                                title = "Other antimicrobial use by ATC4",
                                uiOutput(ns("other_atc4_tab"))
                            )
                        )
                    )
                )
            })

            output$antibiotics_tab <- renderUI({
                shiny::validate(errorClass = "no-data-plot", need(
                    ((cta_select() %in% data_AMU$COUNTRY) & (cta_select() %in% amu_summary$COUNTRY)),
                    "No Antibiotics data for selected country, territory or area"
                ))

                tagList(
                    tags$script(HTML(descriptionJSAware)),
                    generateAMCSectionLayout(
                        "plot-cta-amc-awareclass",
                        "Use by AWaRe classification",
                        tags$span(class = "ctaAmcAwareMore"),
                        ns("plot_cta_amc_aware_class_dl"),
                        uiOutput(ns("consumptionAWaReClass"))
                    ),
                    generateAMCSectionLayout(
                        "plot-cta-amc-atc3",
                        "Use by pharmacological subgroup (ATC3)",
                        HTML("The
                        <a class = 'page-header-links' href='https://www.who.int/tools/atc-ddd-toolkit/atc-classification' target='_blank'>
                        Anatomical Therapeutic Chemical (ATC) classification system</a>
                        organizes drugs into different groups based on their therapeutic use and chemical composition.
                        <br><br>
                        For antibiotics, the ATC3 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.
                        <br><br>
                        This section shows use of antibiotics (ATC J01, A07AA, P01A) by ATC level 3 subgroup expressed as DDD per 1,000 inhabitants per day and as relative use (percentage) over total antibiotics use."),
                        ns("plot_cta_amc_atc3_dl"),
                        uiOutput(ns("consumptionAntiBSubGroups"))
                    ),
                    generateAMCSectionLayout(
                        "plot-cta-amc-rotueofadmin",
                        "Use by route of administration",
                        HTML("Oral formulations of antibiotics are the preferred formulations used in primary care and account for over 90% of the total use in many countries. Use of oral formulations is a surrogate for use in the community (i.e., outside hospitals). Most non-severe infections can be safely treated with oral antibiotics and this approach is encouraged as it has several advantages, for example avoidance of risks associated with vascular access lines (infections, thrombosis) and avoidance of hospitalization. Countries with a high relative use of parenteral antibiotics (e.g., >15-20%) should investigate the underlying reasons since it may reflect inappropriate use of parenteral antibiotics which could be a target for antibiotic stewardship interventions.
                         <br><br>
                         This section shows the use of antibiotics by route of administration expressed as DDD per 1 000 inhabitants per day and as relative use (percentage) over total antibiotics use."),
                        ns("plot_cta_amc_route_admin_dl"),
                        uiOutput(ns("consumptionAdministration"))
                    ),
                    generateAMCSectionLayout(
                        "plot-cta-amc-du75",
                        "Antibiotics substances that made up 75% (DU75) of use",
                        "This section lists the antibiotic substances that account for 75% (DU75) of the national oral and parenteral antibiotic use. Use is expressed as relative use (percentage). Substances are sorted from the most used and the text is colour-coded according to the AWaRe classification: Access (green), Watch (yellow), Reserved (red) and Not classified / Not recommended (grey).",
                        ns("plot_cta_amc_du75_dl"),
                        uiOutput(ns("consumptionDU75")),
                        has_img_dl = FALSE,
                        select_ns = ns("du75select")
                    ),
                    generateAMCSectionLayout(
                        "plot-cta-amc-atc4",
                        "Use by pharmacological subgroup (ATC4)",
                        HTML("The
                        <a class = 'page-header-links' href='https://www.who.int/tools/atc-ddd-toolkit/atc-classification' target='_blank'>
                        Anatomical Therapeutic Chemical (ATC) classification system</a>
                        organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC4 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.
                        <br><br>
                            For antibiotics, the ATC4 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action."),
                        ns("plot_cta_amc_antibiotic_atc4_dl"),
                        uiOutput(ns("AntibioticATC4Outputs"))
                    )
                )
            })

            output$other_atc4_tab <- renderUI({
                shiny::validate(errorClass = "no-data-plot", need(
                    ((cta_select() %in% data_AMU$COUNTRY) & (cta_select() %in% amu_summary$COUNTRY) & nrow(amcFiltered()) > 0),
                    "No data for selected country, territory or area"
                ))

                tagList(
                    generateAMCSectionLayout(
                        "plot-cta-amc-atc4",
                        "Use by pharmacological subgroup (ATC4)",
                        HTML("The
                        <a class = 'page-header-links' href='https://www.who.int/tools/atc-ddd-toolkit/atc-classification' target='_blank'>
                        Anatomical Therapeutic Chemical (ATC) classification system</a>
                        organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC4 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.
                        <br><br>
                            For antibiotics, the ATC4 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action."),
                        ns("plot_cta_amc_other_atc4_dl"),
                        uiOutput(ns("otherATC4Section"))
                    )
                )
            })

            # Outputs --------------------------------------------------------------

            output$headerName <- renderUI({
                paste0("Antibiotic use in ", stri_enc_toutf8(country()), ", for the period ", min(g_yearRange), " to ", max(g_yearRange))
            })

            output$contextualInformationBody <- renderText({
                HTML("
                CTAs can retrieve annual AMU data from one or more data sources at different levels of the medicines value chain.<br>
                CTAs are invited to report the complete volume of the targeted antimicrobial substances used at the community and hospital levels and in the private and public sectors. This table provides the availability, the type of data, the levels and sectors of health and the % of the UN population covered by the data and disclaims known data incompleteness elements throughout the 2016 to 2023 period")
            })

            output$summarytable <- renderUI({
                data <- amcTableData()

                # Generate data for table

                data <- data %>%
                    mutate(
                        health = ifelse(AMC_DAT_SOURCE == "", "", paste0(
                            "<b>Level:</b> ", H.LEVELS, "<br>",
                            "<b>Sector:</b> ", H.SECTORS
                        )),
                        pop = ifelse(AMC_DAT_SOURCE == "", "", COVERAGE),
                        classesreported = ifelse(AMC_DAT_SOURCE == "", "", paste0(
                            "<b>Antibiotics:</b> ", AB, "<br>",
                            "<b>Antifungal and antimycotics:</b> ", AFM, "<br>",
                            "<b>Antivirals:</b> ", AV, "<br>",
                            "<b>TB drugs:</b> ", AT, "<br>",
                            "<b>Antimalarials:</b> ", AM
                        )),
                        AMC_DAT_SOURCE = ifelse(AMC_DAT_SOURCE == "", "No AMU data reported", AMC_DAT_SOURCE)
                    ) %>%
                    mutate(
                        AMC_DAT_SOURCE = ifelse(Disclaimer_text == "", AMC_DAT_SOURCE, paste0('<span style="white-space: nowrap; width: 20px !important; display: block;">', Disclaimer_text, "</span>")),
                        health = ifelse(Disclaimer_text == "", health, ""),
                        pop = ifelse(Disclaimer_text == "", pop, ""),
                        classesreported = ifelse(Disclaimer_text == "", classesreported, "")
                    )

                years_combining <- function(years) {
                    if (is.null(years) || length(years) == 0) {
                        ""
                    } else if (length(years) == 1) {
                        as.character(years)
                    } else if ((min(years) + length(years) - 1) == max(years)) {
                        paste0(min(years), " - ", max(years))
                    } else {
                        paste(years, sep = ", ", collapse = ", ")
                    }
                }

                data <- data %>%
                    group_by(AMC_DAT_SOURCE, health, pop, classesreported, Disclaimer_i) %>%
                    mutate(year_str = years_combining(YEAR)) %>%
                    select(
                        "Year" = year_str,
                        "Type of data" = LEVEL,
                        "Healthcare<sup>a,b</sup>" = health,
                        "Population coverage" = pop,
                        "Antibiotic classes reported" = classesreported,
                        "Disclaimer" = Disclaimer_i
                    ) %>%
                    distinct() %>%
                    rename("Sources of data" = AMC_DAT_SOURCE)

                table_description <- "<i>
            <sup>a</sup> <b>Healthcare level:</b> Com=Community; Hos=Hospital; Tot=community and hospital aggregated
            <br>
            <sup>b</sup> <b>Healthcare sector:</b> Pub=Public; Priv=Private; Tot=public and private aggregated;
            </i>" %>% HTML()

                # Output
                div(
                    class = "map-table-solo-font",
                    datatable(
                        data,
                        options = list(
                            dom = "t",
                            ordering = FALSE
                        ),
                        rownames = FALSE,
                        selection = "none",
                        width = "100%",
                        height = "auto",
                        escape = FALSE
                    ),
                    table_description
                )
            })

            # Overall use
            output$overallconsumption <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(amcOverallConsumption()) != 0),
                    "No data for selected filters"
                ))

                # Legend list
                legendCategory <- c(
                    "#4574C7" = "Antibiotics",
                    "#EE7D31" = "Antifungals",
                    "#00B050" = "Antivirals",
                    "#FF0000" = "Antituberculosis medicines",
                    "#9467BD" = "Antimalarials"
                )
                legendicons <- c("square", "circle", "diamond", "triangle", "x")
                legendElements <- generateHorizontalLegends(legendCategory, "Antibiotic classes", legendWrap = TRUE, legendSplit = TRUE, icons = legendicons)

                max_year <- max(g_yearRange)
                min_year <- min(g_yearRange)
                data <- amcOverallConsumption()
                last_year <- max(data$YEAR)

                # Output
                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use by antibiotic classes in ", last_year)),
                        dataTableOutput(ns("overallconsumptionTable"))
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use by antibiotic classes, ", min_year, "-", max_year)),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            legendElements
                        ),
                        plotlyOutput(ns("overallconsumptionPlot"), height = 300)
                    )
                )
            })

            output$overallconsumptionTable <- renderDataTable({
                data <- amcOverallConsumption()
                maxYear <- data$YEAR %>% max()

                data <- data %>%
                    filter(YEAR == maxYear) %>%
                    group_by(am_groups) %>%
                    dplyr::summarize(DID = sum(DID)) %>%
                    ungroup() %>%
                    mutate(
                        DID = formatDecimalAsText(DID)
                    )

                data$am_groups[data$am_groups == "Antimycotics and antifungals for systemic use (J02, D01B)"] <- "Antimycotics and antifungals for systemic use (ATC J02, D01B)"
                data$am_groups[data$am_groups == "Antibacterials (ATC J01, A07AA, P01AB)"] <- "Antibiotics (ATC J01, A07AA, P01AB)"

                groups <- data.frame(
                    am_groups = c(
                        "Antibiotics (ATC J01, A07AA, P01AB)",
                        "Antimycotics and antifungals for systemic use (ATC J02, D01B)",
                        "Antivirals for systemic use (ATC J05)",
                        "Drugs for the treatment of tuberculosis (ATC J04A)",
                        "Antimalarials (ATC P01B)"
                    )
                )

                tabledata <- left_join(groups, data, by = "am_groups")
                tabledata[is.na(tabledata)] <- "Not reported"

                # Output
                datatable(
                    tabledata,
                    colnames = c("Antibiotic classes", "DDD/1000 inh./day"),
                    options = list(
                        dom = "t",
                        columnDefs = list(list(className = "dt-center", targets = 1:(ncol(tabledata) - 1)))
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            output$overallconsumptionPlot <- renderPlotly({
                overallConsuptionPlot()
            })

            # Use by pharmacological subgroup (ATC3)

            consumptionATC3TableData <- reactive({
                maxYear <- amcConsuptionAtc3()$YEAR %>% max()
                data <- amcConsuptionAtc3() %>%
                    filter(YEAR == maxYear) %>%
                    select(ATC_NAME, DID, PROP) %>%
                    mutate(
                        DID = case_when(DID < 0 ~ 0, TRUE ~ DID),
                        PROP = case_when(PROP < 0 ~ 0, TRUE ~ PROP)
                    ) %>%
                    mutate( # Handle text formatting
                        DID = formatDecimalAsText(DID),
                        PROP = formatDecimalAsText(PROP, 1)
                    )

                # Order, handle missing
                groups <- data.frame(ATC_NAME = c(
                    "Intestinal antiinfectives (A07AA)", # NR case
                    "Tetracyclines (J01A)",
                    "Amphenicols (J01B)",
                    "Beta-lactam antibacterials, penicillins (J01C)", # antibiotics
                    "Other beta-lactam antibacterials (J01D)", # antibiotics
                    "Sulfonamides and trimethoprim (J01E)",
                    "Macrolides, lincosamides and streptogramins (J01F)",
                    "Aminoglycoside antibacterials (J01G)", # antibiotics
                    "Quinolone antibacterials (J01M)", # antibiotics
                    "Combinations of antibacterials (J01R)", # antibiotics
                    "Other antibacterials (J01X)", # antibiotics
                    "Agents against amoebiasis and other protozoal diseases (P01A)" # NR case
                ))
                data <- left_join(groups, data, by = "ATC_NAME")

                data <- data %>% mutate(
                    DID = case_when(
                        !(is.na(data$DID)) ~ DID,
                        ATC_NAME %in% c("Intestinal antiinfectives (A07AA)", "Agents against amoebiasis and other protozoal diseases (P01A)") ~ " NR",
                        TRUE ~ " 0.00"
                    ),
                    PROP = case_when(
                        !(is.na(data$PROP)) ~ PROP,
                        ATC_NAME %in% c("Intestinal antiinfectives (A07AA)", "Agents against amoebiasis and other protozoal diseases (P01A)") ~ " NR",
                        TRUE ~ " 0.0"
                    )
                )

                groups$ATC_NAME <- gsub("antibacterials", "antibiotics", groups$ATC_NAME)

                data
            })

            output$consumptionAntiBSubGroups <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(amcConsuptionAtc3()) != 0),
                    "No data for selected filters"
                ))

                # Legend list
                legendCategory <- c(
                    "#EE30A7" = "Intestinal antiinfectives (A07AA)",
                    "#A6418E" = "Tetracyclines (J01A)",
                    "#FFD700" = "Amphenicols (J01B)",
                    "#7CBDC1" = "Beta-lactam antibacterials, penicillins (J01C)",
                    "#007295" = "Other beta-lactam antibacterials (J01D)",
                    "#BED898" = "Sulfonamides and trimethoprim (J01E)",
                    "#00AC8B" = "Macrolides, lincosamides and streptogramins (J01F)",
                    "#F0E68C" = "Aminoglycoside antibacterials (J01G)",
                    "#F08080" = "Quinolone antibacterials (J01M)",
                    "#B8860B" = "Combinations of antibacterials (J01R)",
                    "#D2B48C" = "Other antibacterials (J01X)",
                    "#650D0E" = "Agents against amoebiasis and other protozoal diseases (P01A)"
                )
                legendElements <- generateHorizontalLegends(legendCategory, "Antibiotic subgroups (ATC3)", legendWrap = TRUE, legendSplit = TRUE)

                max_year <- max(g_yearRange)
                data <- amcConsuptionAtc3()
                last_year <- max(data$YEAR)

                tableFootnoteText <- ""
                if (" NR" %in% consumptionATC3TableData()$DID) {
                    tableFootnoteText <- "NR: Not reported"
                }

                # Output
                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by subgroup (ATC3) in ", last_year)),
                        dataTableOutput(ns("consumptionAntiBSubGroupsTable")),
                        tags$p(tableFootnoteText)
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by subgroup (ATC3), ", min(g_yearRange), "-", max_year)),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            legendElements
                        ),
                        div("Fig.a DDD per 1000 inhabitants per day"),
                        plotlyOutput(ns("consumptionAntiBSubGroupsPlot"), height = 300),
                        div(style = "padding-bottom: 30px;"),
                        div("Fig.b Relative use (%) over total antibiotic use"),
                        plotlyOutput(ns("consumptionAntiBSubGroupsPercentage"), height = 300)
                    )
                )
            })

            output$consumptionAntiBSubGroupsTable <- renderDataTable({
                data <- consumptionATC3TableData()

                # Output
                datatable(
                    data,
                    colnames = c("Antibiotic subgroups (ATC3)", "DDD/1000 inh./day", "Percentage (%)"),
                    options = list(
                        dom = "t",
                        ordering = FALSE,
                        pageLength = nrow(data),
                        columnDefs = list(list(className = "dt-center", targets = 1:(ncol(data) - 1)))
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            output$consumptionAntiBSubGroupsPlot <- renderPlotly({
                atc3Plot()
            })

            output$consumptionAntiBSubGroupsPercentage <- renderPlotly({
                atc3PercentagePlot()
            })

            # Use by route of administration

            output$consumptionAdministration <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(amcConsuptionAdministration()) != 0),
                    "No data for selected filters"
                ))

                # Legend list
                legendCategory <- c(
                    "#89B9E1" = "Oral",
                    "#869876" = "Parenteral",
                    "#D37F58" = "Inhalation",
                    "#DFDD79" = "Rectal"
                )
                legendElements <- generateHorizontalLegends(legendCategory, "Routes of administration")

                # Output
                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by route of administration in ", max(amcConsuptionAdministration()$YEAR))),
                        dataTableOutput(ns("consumptionAdministrationTable"))
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", sprintf("Relative use of antibiotics by route of administration, %s-%s", min(g_yearRange), max(g_yearRange))),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            legendElements
                        ),
                        div("Fig.a DDD per 1000 inhabitants per day"),
                        div(style = "padding-bottom: 30px;"),
                        plotlyOutput(ns("consumptionAdministrationPlot"), height = 300),
                        div("Fig.b Relative use (%) over total antibiotic use"),
                        plotlyOutput(ns("consumptionAdministrationPlotPercentage"), height = 300),
                    )
                )
            })

            output$consumptionAdministrationTable <- renderDataTable({
                maxYear <- amcConsuptionAdministration()$YEAR %>% max()
                data <- amcConsuptionAdministration() %>%
                    filter(YEAR == maxYear) %>%
                    select(ROA_NAME, DID, PROP)

                # Handle order, missing values
                groups <- data.frame(ROA_NAME = c("Oral", "Parenteral", "Inhalation", "Rectal"))
                tabledata <- left_join(groups, data, by = "ROA_NAME")
                tabledata[is.na(tabledata)] <- 0

                # Handle number formatting
                tabledata <- tabledata %>%
                    mutate(
                        DID = formatDecimalAsText(DID),
                        PROP = formatDecimalAsText(PROP, 1)
                    )

                # Output
                datatable(
                    tabledata,
                    colnames = c("Route of administration", "DDD/1000 inh./day", "Percentage (%)"),
                    options = list(
                        dom = "t",
                        columnDefs = list(list(className = "dt-center", targets = 1:(ncol(tabledata) - 1)))
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            output$consumptionAdministrationPlot <- renderPlotly({
                routeofAdminPlot()
            })

            output$consumptionAdministrationPlotPercentage <- renderPlotly({
                routeofAdminPercentagePlot()
            })

            # Use by AWaRe classification

            output$consumptionAWaReClass <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(amcConsuptionAWaReClass()) != 0),
                    "No data for selected filters"
                ))

                # Legend list
                legendCategory <- c("#53AF32" = "Access", "#FFCC00" = "Watch", "#E30614" = "Reserve", "#9A9A9A" = "Not classified/Not recommended")
                legendElements <- generateHorizontalLegends(legendCategory, "AWaRe categories")

                line_70_legend <- tagList(
                    div(
                        class = "d-flex align-items-center",
                        div(class = "simple-legend-indicator", style = "color: #2D7712; padding-right: 5px; height: 50%; font-weight: bolder;", "- - -"),
                        div(class = "simple-legend-text", "70% Access target")
                    )
                )

                data <- amcConsuptionAWaReClass()
                last_year <- max(data$YEAR)

                # Output
                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by AWaRe classification in ", last_year)),
                        dataTableOutput(ns("consumptionAWaReClassTable"))
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by AWaRe classification, ", min(g_yearRange), "-", max(g_yearRange))),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            legendElements,
                            line_70_legend
                        ),
                        div("Fig.a DDD per 1000 inhabitants per day"),
                        plotlyOutput(ns("consumptionAWaReClassPlot"), height = 300),
                        div(style = "padding-bottom: 30px;"),
                        div("Fig.b Relative use (%) over total antibiotic use"),
                        plotlyOutput(ns("consumptionAWaReClassPlotPercentage"), height = 300)
                    )
                )
            })

            output$consumptionAWaReClassTable <- renderDataTable({
                maxYear <- amcConsuptionAWaReClass()$YEAR %>% max()
                data <- amcConsuptionAWaReClass() %>%
                    filter(YEAR == maxYear) %>%
                    select(AWR_NAME, DID, PROP)

                # Order, handle missing values
                groups <- data.frame(AWR_NAME = c("Access", "Watch", "Reserve", "Not classified/Not recommended"), AWR_ORDER = 1:4)
                tabledata <- left_join(groups, data, by = "AWR_NAME")
                tabledata[is.na(tabledata)] <- 0

                # Handle number formatting
                tabledata <- tabledata %>%
                    mutate(
                        DID = formatDecimalAsText(DID),
                        PROP = formatDecimalAsText(PROP, 1)
                    )

                # Handle ordering for AWR column
                colDefs <- list(
                    list(orderData = 1, targets = 0),
                    list(visible = FALSE, targets = 1),
                    list(className = "dt-center", targets = 1:(ncol(tabledata) - 1))
                )

                # Output
                datatable(
                    tabledata,
                    colnames = c("AWaRe category", "ordering for category", "DDD/1000 inh./day", "Percentage (%)"),
                    options = list(
                        dom = "t",
                        columnDefs = colDefs
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            output$consumptionAWaReClassPlot <- renderPlotly({
                awarePlot()
            })

            output$consumptionAWaReClassPlotPercentage <- renderPlotly({
                awarePercentagePlot()
            })


            # Antibacterials substances that made up 75% (DU75) of use

            output$consumptionDU75 <- renderUI({
                div(
                    uiOutput(ns("du75tablewrapper"), width = "100%")
                )
            })

            output$du75tablewrapper <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(amcConsuptionDU75()) != 0),
                    "No data for selected filters"
                ))
                # Output
                div(
                    class = "du75-table map-table map-table-font",
                    dataTableOutput(ns("du75table"), width = "100%")
                )
            })

            output$du75table <- renderDataTable({
                data <- amcConsuptionDU75()

                sketch <- htmltools::withTags(table(
                    class = "display amc-cta-du75-table",
                    thead(
                        tr(
                            th("Year", width = "10%"),
                            th("All", width = "30%"),
                            th("Oral", width = "30%"),
                            th("Parenteral", width = "30%")
                        )
                    )
                ))

                datatable(
                    data,
                    options = list(
                        dom = "t",
                        ordering = FALSE,
                        order = list(list(0, "desc")),
                        scrollY = "450px",
                        scroller = TRUE
                    ),
                    rownames = FALSE,
                    selection = "none",
                    container = sketch,
                    escape = FALSE
                ) %>%
                    formatStyle(1:4, "vertical-align" = "top")
            })

            # --- ATC4 SHARED FUNCTIONS

            get_atc4_table_data <- function(atc4_data) {
                atc4_data %>%
                    filter(YEAR == max(atc4_data$YEAR)) %>%
                    select(ATC_NAME, DID, PROP) %>%
                    mutate(
                        DID = case_when(DID < 0 ~ 0, TRUE ~ DID),
                        PROP = case_when(PROP < 0 ~ 0, TRUE ~ PROP)
                    ) %>%
                    arrange(desc(DID)) %>%
                    mutate( # Handle text formatting
                        DID = formatDecimalAsTextLessThan(DID),
                        PROP = formatDecimalAsTextLessThan(PROP, 1)
                    )
            }

            # Antibiotic ATC4 section

            AntibioticATC4ColourData <- reactive({
                req(nrow(AntibioticATC4PlotData()) > 0)
                baseDF <- AntibioticATC4PlotData() %>% left_join(atc_colors, by = c("ATC4" = "ATC"))
                baseDF[!duplicated(baseDF$ATC4), ] %>%
                    arrange(ATC4)
            })

            AntibioticATC4PlotData <- reactive({
                num_top_atc4 <- 10

                least_common_atcs <- antibioticATC4Data() %>%
                    group_by(ATC_NAME) %>%
                    summarise(DID = sum(DID), PROP = sum(PROP)) %>%
                    ungroup() %>%
                    arrange(desc(DID)) %>%
                    mutate(id = row_number()) %>%
                    filter(id > num_top_atc4) %>%
                    pull(ATC_NAME)

                data <- antibioticATC4Data() %>%
                    mutate(
                        ATC_NAME = ifelse(ATC_NAME %in% least_common_atcs, "Other", ATC_NAME),
                        ATC4 = ifelse(ATC_NAME == "Other", "Other", ATC4)
                    )

                data
            })

            output$AntibioticATC4Outputs <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(antibioticATC4Data()) != 0),
                    "No data for selected filters"
                ))

                data <- antibioticATC4Data()
                last_year <- max(data$YEAR)
                max_year <- max(g_yearRange)

                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by subgroup (ATC4) in ", last_year)),
                        dataTableOutput(ns("AntibioticATC4Table"))
                        # tags$p(tableFootnoteText)
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of antibiotics by subgroup (ATC4), ", min(g_yearRange), "-", max_year)),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            uiOutput(ns("AntibioticATC4Legend"))
                        ),
                        div("Fig.a DDD per 1000 inhabitants per day"),
                        plotlyOutput(ns("AntibioticATC4Plot"), height = 300),
                        div(style = "padding-bottom: 30px;"),
                        div("Fig.b Relative use (%) over total antibiotic use"),
                        plotlyOutput(ns("AntibioticATC4PercentagePlot"), height = 300)
                    )
                )
            })

            output$AntibioticATC4Table <- renderDataTable({
                data <- AntibioticATC4TableData()

                # Output
                datatable(
                    data,
                    colnames = c("Subgroups (ATC4)", "DDD/1000 inh./day", "Percentage (%)"),
                    options = list(
                        dom = "t",
                        ordering = FALSE,
                        pageLength = nrow(data),
                        columnDefs = list(list(className = "dt-center", targets = 1:(ncol(data) - 1))),
                        scrollY = if (nrow(data) >= 15) "800px" else NULL,
                        scroller = TRUE
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            AntibioticATC4Legend <- reactive({
                legendCategory <- AntibioticATC4ColourData()$ATC_NAME
                names(legendCategory) <- AntibioticATC4ColourData()$COLOR

                generateHorizontalLegends(legendCategory, "Antibiotic subgroups (ATC4)", legendWrap = TRUE, legendSplit = TRUE)
            })

            output$AntibioticATC4Legend <- renderUI({
                AntibioticATC4Legend()
            })

            output$AntibioticATC4Plot <- renderPlotly({
                atc4Plot(AntibioticATC4PlotData, AntibioticATC4ColourData)
            })

            output$AntibioticATC4PercentagePlot <- renderPlotly({
                atc4PercentagePlot(AntibioticATC4PlotData, AntibioticATC4ColourData)
            })


            # Other ATC4 tab

            OtherATC4TableData <- reactive({
                get_atc4_table_data(otherATC4Data())
            })

            AntibioticATC4TableData <- reactive({
                get_atc4_table_data(antibioticATC4Data())
            })

            OtherATC4ColourData <- reactive({
                req(nrow(OtherATC4PlotData()) > 0)
                baseDF <- OtherATC4PlotData() %>% left_join(atc_colors, by = c("ATC4" = "ATC"))
                baseDF[!duplicated(baseDF$ATC4), ] %>%
                    arrange(ATC4)
            })

            OtherATC4PlotData <- reactive({
                otherATC4Data()
            })

            other_atc4_groups <- amGroupsAvailable[amGroupsAvailable != "Antibacterials (ATC J01, A07AA, P01AB)"]
            output$otherATC4Section <- renderUI({
                div(
                    class = "plot-controls",
                    selectInput(
                        ns("antimicrobial_select"),
                        "Antimicrobial class",
                        names(other_atc4_groups)
                    ),
                    uiOutput(ns("OtherATC4Outputs")),
                )
            })

            output$OtherATC4Outputs <- renderUI({
                # Handle no data display
                shiny::validate(errorClass = "no-data-plot", need(
                    (nrow(otherATC4Data()) != 0),
                    "No data for selected filters"
                ))

                data <- otherATC4Data()
                last_year <- max(data$YEAR)
                max_year <- max(g_yearRange)

                antimicrobial_class <- input$antimicrobial_select %>% tolower()

                div(
                    class = "d-flex justify-content-between map-table map-table-font", style = "padding-top: 20px;",
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of ", antimicrobial_class, " by subgroup (ATC4) in ", last_year)),
                        dataTableOutput(ns("OtherATC4Table"))
                    ),
                    div(
                        style = "width: 47%;",
                        div(class = "section-head-sub", paste0("Use of ", antimicrobial_class, " by subgroup (ATC4), ", min(g_yearRange), "-", max_year)),
                        div(
                            class = "mt-5", style = "padding-bottom: 20px;",
                            uiOutput(ns("OtherATC4Legend"))
                        ),
                        div("Fig.a DDD per 1000 inhabitants per day"),
                        plotlyOutput(ns("OtherATC4Plot"), height = 300),
                        div(style = "padding-bottom: 30px;"),
                        div(paste0("Fig.b Relative use (%) over total ", antimicrobial_class, " use")),
                        plotlyOutput(ns("OtherATC4PercentagePlot"), height = 300)
                    )
                )
            })

            output$OtherATC4Table <- renderDataTable({
                data <- OtherATC4TableData()

                # Output
                datatable(
                    data,
                    colnames = c("Subgroups (ATC4)", "DDD/1000 inh./day", "Percentage (%)"),
                    options = list(
                        dom = "t",
                        ordering = FALSE,
                        pageLength = nrow(data),
                        columnDefs = list(list(className = "dt-center", targets = 1:(ncol(data) - 1))),
                        scrollY = if (nrow(data) >= 15) "800px" else NULL,
                        scroller = TRUE
                    ),
                    rownames = FALSE,
                    selection = "none"
                )
            })

            OtherATC4Legend <- reactive({
                legendCategory <- OtherATC4ColourData()$ATC_NAME
                names(legendCategory) <- OtherATC4ColourData()$COLOR

                generateHorizontalLegends(legendCategory, "Antibiotic subgroups (ATC4)", legendWrap = TRUE, legendSplit = TRUE)
            })

            output$OtherATC4Legend <- renderUI({
                OtherATC4Legend()
            })

            output$OtherATC4Plot <- renderPlotly({
                atc4Plot(OtherATC4PlotData, OtherATC4ColourData, tolower(input$antimicrobial_select))
            })

            output$OtherATC4PercentagePlot <- renderPlotly({
                atc4PercentagePlot(OtherATC4PlotData, OtherATC4ColourData, tolower(input$antimicrobial_select))
            })


            # Download handling - data ---------------------------------------------

            amc_data_dl_helper <- function(con, dat, extraFilters = "") {
                filters <- list(
                    "Country selected" = country()
                )

                if (extraFilters == "route_filter") {
                    filters <- filters %>% c("Administration route filter" = input$du75)
                } else if (extraFilters == "antimicrobial") {
                    filters <- filters %>% c("Antimicrobial class filter" = input$antimicrobial_select)
                }

                data_dl_helper(con, dat, filters = filters, fn_df = NULL)
            }

            output$plot_cta_amu_summary_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amu_summary_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcSummary() %>%
                        select(-footnotes_2024)

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_overall_consumption_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_overall-consumption_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcOverallConsumption() %>%
                        select(
                            COUNTRY, YEAR,
                            "ANTIBIOTIC CLASS" = am_groups,
                            DID
                        )

                    dat$`ANTIBIOTIC CLASS`[dat$`ANTIBIOTIC CLASS` == "Antimycotics and antifungals for systemic use (J02, D01B)"] <- "Antimycotics and antifungals for systemic use (ATC J02, D01B)"
                    col_order <- c("COUNTRY", "YEAR", "ANTIBIOTIC CLASS", "DID")

                    dat <- dat[, col_order]

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_atc3_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_antibiotic-subgroups_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcConsuptionAtc3() %>%
                        select(
                            COUNTRY, YEAR, ATC3, ATC_NAME, DID, PROP
                        )

                    col_order <- c("COUNTRY", "YEAR", "ATC3", "ATC_NAME", "DID", "PROP")
                    dat <- dat[, col_order]

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_route_admin_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_route-of-administration_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcConsuptionAdministration() %>%
                        select(
                            COUNTRY, YEAR,
                            "ROA" = ROA_NAME,
                            DID, PROP
                        )

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_aware_class_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_AWaRe_classification_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcConsuptionAWaReClass() %>%
                        select(
                            COUNTRY, YEAR,
                            "AWARE" = AWR_NAME,
                            DID, PROP
                        )

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_du75_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_substances-DU75-consumption_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- amcConsuptionDU75Handling(amcFiltered()) %>%
                        select(-ATC_DID, -ATC_DU75)

                    route_filter <- paste0("Administration route filter: ", input$du75, "\n")

                    amc_data_dl_helper(con, dat, extraFilters = route_filter)
                }
            )

            output$plot_cta_amc_antibiotic_atc4_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_antibiotic_atc4_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- antibioticATC4Data() %>%
                        select(
                            COUNTRY, YEAR, ATC4, ATC_NAME, DID, PROP
                        )

                    col_order <- c("COUNTRY", "YEAR", "ATC4", "ATC_NAME", "DID", "PROP")
                    dat <- dat[, col_order]

                    amc_data_dl_helper(con, dat)
                }
            )

            output$plot_cta_amc_other_atc4_dl_data <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_Antimicrobial-subgroups_", country(), "_", as.numeric(Sys.time()), ".csv"))
                },
                content = function(con) {
                    dat <- otherATC4Data() %>%
                        select(
                            COUNTRY, YEAR, ATC4, ATC_NAME, DID, PROP
                        )

                    col_order <- c("COUNTRY", "YEAR", "ATC4", "ATC_NAME", "DID", "PROP")
                    dat <- dat[, col_order]

                    amc_data_dl_helper(con, dat, extraFilters = "antimicrobial")
                }
            )

            # Download handling - image --------------------------------------------

            output$plot_cta_amc_overall_consumption_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_overall-consumption_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    fig <- overallConsuptionPlot(download = TRUE)

                    legendCategory <- c(
                        "#4574C7" = "Antibiotics",
                        "#EE7D31" = "Antifungals",
                        "#00B050" = "Antivirals",
                        "#FF0000" = "Antituberculosis medicines",
                        "#9467BD" = "Antimalarials"
                    )
                    legendicons <- c("square", "circle", "diamond", "triangle", "x")
                    legendElements <- generateHorizontalLegends(legendCategory, "Antibiotic classes", legendWrap = TRUE, icons = legendicons)

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName("Overall use"),
                        fn = fn_add_index_version(),
                        filters = NULL, width = 1000, height = 400, legend = legendElements
                    )
                }
            )

            output$plot_cta_amc_atc3_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_antibiotic-subgroups_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    atc3Plot <- atc3Plot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.a DDD per 1000 inhabitants per day",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    atc3PercentagePlot <- atc3PercentagePlot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.b Relative use (%) over total antibiotics use",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    fig <- subplot(atc3Plot, atc3PercentagePlot, titleX = TRUE, titleY = TRUE, margin = c(0.04, 0.04, 0, 0))

                    legendCategory <- c(
                        "#EE30A7" = "Intestinal antiinfectives (A07AA)",
                        "#A6418E" = "Tetracyclines (J01A)",
                        "#FFD700" = "Amphenicols (J01B)",
                        "#7CBDC1" = "Beta-lactam antibacterials, penicillins (J01C)",
                        "#007295" = "Other beta-lactam antibacterials (J01D)",
                        "#BED898" = "Sulfonamides and trimethoprim (J01E)",
                        "#00AC8B" = "Macrolides, lincosamides and streptogramins (J01F)",
                        "#F0E68C" = "Aminoglycoside antibacterials (J01G)",
                        "#F08080" = "Quinolone antibacterials (J01M)",
                        "#B8860B" = "Combinations of antibacterials (J01R)",
                        "#D2B48C" = "Other antibacterials (J01X)",
                        "#650D0E" = "Agents against amoebiasis and other protozoal diseases (P01A)"
                    )

                    legendElements <- generateHorizontalLegends(legendCategory, "Pharmacological subgroups", legendWrap = TRUE)

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName("Use by pharmacological subgroup (ATC3)"),
                        fn = fn_add_index_version(),
                        filters = NULL, width = 1500, height = 400, legend = legendElements
                    )
                }
            )


            output$plot_cta_amc_route_admin_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_route-of-administration_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    adminPlot <- routeofAdminPlot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.a DDD per 1000 inhabitants per day",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    adminPercentagPlot <- routeofAdminPercentagePlot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.b Relative use (%) over total antibiotics use",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    fig <- subplot(adminPlot, adminPercentagPlot, titleX = TRUE, titleY = TRUE, margin = c(0.04, 0.04, 0, 0))

                    legendCategory <- c(
                        "#89B9E1" = "Oral",
                        "#869876" = "Parenteral",
                        "#D37F58" = "Inhalation",
                        "#DFDD79" = "Rectal"
                    )

                    legendElements <- generateHorizontalLegends(legendCategory, "Routes of administration")

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName("Use by route of administration"),
                        fn = fn_add_index_version(),
                        filters = NULL, width = 1500, height = 400, legend = legendElements
                    )
                }
            )

            output$plot_cta_amc_aware_class_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_AWaRe-classification_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    awarePlot <- awarePlot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.a DDD per 1000 inhabitants per day",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    awarePercentagePlot <- awarePercentagePlot(download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.b Relative use (%) over total antibiotics use",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    fig <- subplot(awarePlot, awarePercentagePlot, titleX = TRUE, titleY = TRUE, margin = c(0.04, 0.04, 0, 0))

                    legendCategory <- c("#53AF32" = "Access", "#FFCC00" = "Watch", "#E30614" = "Reserve", "#9A9A9A" = "Not classified/Not recommended")
                    legendElements <- generateHorizontalLegends(legendCategory, "AWaRe categories")

                    line_70_legend <- tagList(
                        div(
                            class = "d-flex align-items-center",
                            div(class = "simple-legend-indicator", style = "color: #2D7712; padding-right: 5px; font-weight: bolder;", "- - -"),
                            div(class = "simple-legend-text", "70% Access target")
                        )
                    )
                    legendElements <- tagList(legendElements, line_70_legend)

                    awareFN <- rbind(fn_add_index_version(), c("", "", "AWaRe classification version 2021<br>"))

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName("Consumption by AWaRe classification"),
                        fn = awareFN,
                        filters = NULL, width = 1500, height = 400, legend = legendElements
                    )
                }
            )

            output$plot_cta_amc_antibiotic_atc4_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_antibiotic_atc4_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    atc4Plot <- atc4Plot(AntibioticATC4PlotData, AntibioticATC4ColourData, download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.a DDD per 1000 inhabitants per day",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    atc4PercentagePlot <- atc4PercentagePlot(AntibioticATC4PlotData, AntibioticATC4ColourData, download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.b Relative use (%) over total antimicrobial use",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    fig <- subplot(atc4Plot, atc4PercentagePlot, titleX = TRUE, titleY = TRUE, margin = c(0.04, 0.04, 0, 0))

                    legendElements <- AntibioticATC4Legend()

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName("Use by pharmacological subgroup (ATC4) - Antibiotics"),
                        fn = fn_add_index_version(),
                        filters = NULL, width = 1500, height = 400, legend = legendElements
                    )
                }
            )

            output$plot_cta_amc_other_atc4_dl_img <- downloadHandler(
                filename = function() {
                    return(paste0("plot-cta-amc_antimicrobial-subgroups_", country(), "_", as.numeric(Sys.time()), ".png"))
                },
                content = function(con) {
                    atc4Plot <- atc4Plot(OtherATC4PlotData, OtherATC4ColourData, tolower(input$antimicrobial_select), download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = "Fig.a DDD per 1000 inhabitants per day",
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    atc4PercentagePlot <- atc4PercentagePlot(OtherATC4PlotData, OtherATC4ColourData, tolower(input$antimicrobial_select), download = TRUE) %>%
                        add_annotations(
                            x = -0.09,
                            y = 1.05,
                            xref = "paper",
                            yref = "paper",
                            align = "left",
                            xanchor = "left",
                            yanchor = "bottom",
                            text = paste0("Fig.b Relative use (%) over total ",  tolower(input$antimicrobial_select), " use"),
                            showarrow = FALSE,
                            font = list(
                                size = P_GRAPH_TITLE_FONTSIZE,
                                family = P_FONT_FAMILY
                            )
                        ) %>%
                        layout(
                            margin = list(t = 75)
                        )

                    fig <- subplot(atc4Plot, atc4PercentagePlot, titleX = TRUE, titleY = TRUE, margin = c(0.04, 0.04, 0, 0))

                    legendElements <- OtherATC4Legend()

                    g_getImageDownloader(fig, con,
                        plotTitle = appendLocName(paste0("Use by pharmacological subgroup (ATC4) - ", input$antimicrobial_select)),
                        fn = fn_add_index_version(),
                        filters = NULL, width = 1500, height = 400, legend = legendElements
                    )
                }
            )



            # Download handling - pdf -------------------------------------------------

            output$cta_amc_dl_pdf <- downloadHandler(
                filename = function() {
                    return(paste0("CTA-AMU-report-", stri_trans_general(filter(EI_Countrydta, Iso3 == cta_select())$CountryTerritoryArea, id = "Latin-ASCII"), ".html"))
                },
                content = function(con) {
                    # Generate inputs - data, plots
                    select_year <- max(g_yearRange)
                    select_country <- cta_select()

                    data_list <- list(
                        content_info = amcSummary(),
                        overall_consuption = amcOverallConsumption(),
                        consuption_atc3 = amcConsuptionAtc3(),
                        consuption_admin = amcConsuptionAdministration(),
                        consuption_aware = amcConsuptionAWaReClass(),
                        du75 = amcConsuptionDU75()
                    )

                    plot_list <- list(
                        overall_consuption = overallConsuptionPlot(isPDF = TRUE),
                        consuption_atc3 = atc3Plot(isPDF = TRUE),
                        consuption_atc3_percentage = atc3PercentagePlot(isPDF = TRUE),
                        consuption_admin = routeofAdminPlot(isPDF = TRUE),
                        consuption_admin_percentage = routeofAdminPercentagePlot(isPDF = TRUE),
                        consuption_aware = awarePlot(isPDF = TRUE),
                        consuption_aware_percentage = awarePercentagePlot(isPDF = TRUE)
                    )

                    # Prepare data for template
                    pdfInfo <- cta_amc_generate_pdf_dl(
                        select_year = select_year,
                        select_country = select_country,
                        data_list = data_list,
                        plot_list = plot_list,
                        hasDataAndSummary = ((cta_select() %in% data_AMU$COUNTRY) & (cta_select() %in% amu_summary$COUNTRY))
                    )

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
        }
    )
}
