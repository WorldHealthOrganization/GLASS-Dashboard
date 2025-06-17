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

# Text lists --------------------------------------------------------------

cta_amc_subsection_title <- list(
    "Contextual information",
    "Overall use",
    "", # Antibiotics header
    "Use by AWaRe classification",
    "Use by antibiotic subgroups (ATC level 3)",
    "Use by antimicrobial subgroups (ATC level 4)",
    "Use by route of administration",
    "Antibiotics substances that made up 75% (DU75) of use"
    # "Use of penicillins",
    # "Use of non-penicillins beta-lactam antibiotics"
)

cta_amc_subsection_text <- list(
    "CTAs can retrieve annual AMU data from one or more data sources at different levels of the medicines value chain.<br>CTAs are invited to report the complete volume of the targeted antimicrobial substances used at the community and hospital levels and in the private and public sectors. This table provides the availability, the data sources, the levels and sectors of health and the % of the UN population covered by the data and disclaims known data incompleteness elements  throughout the 2016 to 2021 period.",
    "<div>GLASS collects AMU data for antibiotics (J01, A07AA, P01AB). GLASS also invites CTAs to report AMU data for other antimicrobials, notably: <br><ul>
        <li>antifungals (ATC class J02 'antimycotics for systemic use' and ATC class D01B 'antifungals for systemic use'), </li>
        <li>antivirals (ATC class J05 'antivirals for systemic use'), </li>
        <li>antituberculosis medicines (ATC class J04A 'drugs for the treatment of tuberculosis'), and </li>
        <li>antimalarials (ATC class P01AB)</li></ul>
        This section shows the total use by antimicrobial class expressed as DDD per 1,000 inhabitants per day. It showcases the latest available data in the table and the 2016 to 2023 time series graph. Any disruptions in the line indicate incomparability across years due to changes in the national data collection system.</div>",
    "", # Antibiotics header
    "WHO introduced the AWaRe classification as part of the 2017 update of the WHO Model List of Essential Medicines (EML) to assist CTAs in optimizing their antibiotic use. Antibiotics are classified into three main groups - Access, Watch and Reserve - according to their impact on antimicrobial resistance and activity against multidrug-resistant organisms. WHO proposes a target of at least 70% of total national antibiotic use being Access group antibiotics.
        <br>This section shows the use of antibiotics (ATC classes J01, A07AA, P01AB) by AWaRe categories expressed as DDD per 1 000 inhabitants per day and as relative use (percentage) of each category as a proportion of the total antibiotic use. Substances not assigned to an AWaRe category are classified as 'Not classified/not recommended'.",
    "The <a class = 'page-header-links' href='https://www.who.int/tools/atc-ddd-toolkit/atc-classification' target='_blank'>Anatomical Therapeutic Chemical (ATC) classification system</a> organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC3 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action. This section shows use of antibiotics (ATC J01, A07AA, P01A) by ATC level 3 subgroup expressed as DDD per 1,000 inhabitants per day and as relative use (percentage) over total antibiotics use.",
    "",
    "Oral formulations of antibiotics are the preferred formulations used in primary care and account for over 90% of the total use in many countries. Most non-severe infections can be safely treated with oral antibiotics and this approach is encouraged as it has several advantages. High relative use of parenteral antibiotics (e.g., >15-20%) may investigated and could be a target for antibiotic stewardship interventions. This section shows the use of antibiotics (ATC J01, A07AA, P01AB) by route of administration expressed as DDD per 1 000 inhabitants per day and as relative use (percentage) over total antibiotics use.",
    "This section lists the antibiotic substances (ATC J01, A07AA, P01AB) that account for 75% (DU75) of the national oral and parenteral antibiotic use. Use is expressed as relative use (percentage). Substances are sorted from the most used and the text is colour-coded according to the AWaRe classification: Access (green), Watch (yellow), Reserved (red) and Not classified / Not recommended (grey)."
)


# Table sketch containers -------------------------------------------------

getCtaAmcPdfTableContainer <- function(firstColName, hasPercentageCol = TRUE) {
    if (hasPercentageCol) {
        sketch <- htmltools::withTags(table(
            class = "display",
            thead(
                tr(
                    th(width = "60%", firstColName),
                    th(width = "20%", "DDD/1000 inh./day"),
                    th(width = "20%", "Percentage (%)")
                )
            )
        ))
    } else {
        sketch <- htmltools::withTags(table(
            class = "display",
            thead(
                tr(
                    th(width = "70%", firstColName),
                    th(width = "20%", "DDD/1000 inh./day")
                )
            )
        ))
    }

    return(sketch)
}

# Subsection functions ----------------------------------------------------

cta_amc_fig_subection_functions <- list(
    # contextual info (table)
    function(data_list, maxYear, ...) {
        data <- data_list$content_info

        # Num formattng
        data <- data %>% mutate(POPULATION = formatBigNumber_V(POPULATION))

        # Handle data avail for previous years
        years <- data.frame(
            YEAR = maxYear:min(g_yearRange)
        )

        # Adjust data to include missing years
        data <- left_join(years, data, by = "YEAR") %>% mutate(
            DATA_AVAIL = case_when(
                is.na(COVERAGE) ~ "No",
                TRUE ~ "Yes"
            )
        )
        data[is.na(data)] <- ""

        # Generate data for table
        data <- data %>%
            mutate(
                health = ifelse(AMC_DAT_SOURCE == "", "", paste0(
                    "<b>Level:</b> ", H.LEVELS, "<br>",
                    "<b>Sector:</b> ", H.SECTORS
                )),
                pop = ifelse(AMC_DAT_SOURCE == "", "", COVERAGE),
                AMC_DAT_SOURCE = ifelse(AMC_DAT_SOURCE == "", "No AMU data reported", AMC_DAT_SOURCE)
            ) %>%
            mutate(
                AMC_DAT_SOURCE = ifelse(Disclaimer_text == "", AMC_DAT_SOURCE, Disclaimer_i),
                health = ifelse(Disclaimer_text == "", health, ""),
                pop = ifelse(Disclaimer_text == "", pop, "")
            )

        years_combining <- function(years) {
            if (is.null(years) || length(years) == 0) {
                ""
            } else if (length(years) == 1) {
                as.character(years)
            } else if ((min(years) + length(years) - 1) == max(years)) {
                paste0(min(years), " - ", max(years))
            } else {
                paste(years, sep = ",<br>", collapse = ",<br>")
            }
        }

        data <- data %>%
            group_by(LEVEL, health, pop, Disclaimer_i) %>%
            mutate(year_str = years_combining(YEAR)) %>%
            select(
                "Year" = year_str,
                "Type of data" = LEVEL,
                "Healthcare<sup>a,b</sup>" = health,
                "Population coverage" = pop,
                "Disclaimer" = Disclaimer_i
            ) %>%
            distinct()

        table <- datatable(
            data,
            class = "cta-amc-table",
            options = list(
                dom = "t", ordering = FALSE,
                columnDefs = list(list(targets = "_all", className = "dt-left"))
            ),
            rownames = FALSE,
            selection = "none",
            width = "100%",
            height = "auto",
            escape = FALSE
        )

        page_break_fn <- div(class = ifelse(nrow(data) > 1, "page-break", ""))


        table_description <- HTML("<i class='report-footnote %s'>
            <sup>a</sup> <b>Healthcare level:</b> Com=Community; Hos=Hospital; Tot=community and hospital aggregated
            <br>
            <sup>b</sup> <b>Healthcare sector:</b> Pub=Public; Priv=Private; Tot=public and private aggregated;
            </i>")

        # Output
        list(
            table,
            table_description,
            page_break_fn
        )
    },
    # overall use (table + graph)
    function(data_list, plot_list, maxYear, ...) {
        legendCategory <- c(
            "#4574C7" = "Antibiotics",
            "#EE7D31" = "Antifungals",
            "#00B050" = "Antivirals",
            "#FF0000" = "Antituberculosis medicines",
            "#9467BD" = "Antimalarials"
        )
        legendicons <- c("square", "circle", "diamond", "triangle", "x")
        legendElements <- generateHorizontalLegends(legendCategory, "Antimicrobial classes", legendWrap = TRUE, legendSplit = TRUE, icons = legendicons)

        data <- data_list$overall_consuption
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
                "Antibiotics (ATC J01, A07AA, P01AB)", # "Antibiotics (ATC J01, A07AA, P01AB)",
                "Antimycotics and antifungals for systemic use (ATC J02, D01B)",
                "Antivirals for systemic use (ATC J05)",
                "Drugs for the treatment of tuberculosis (ATC J04A)",
                "Antimalarials (ATC P01B)"
            )
        )
        tabledata <- left_join(groups, data, by = "am_groups")
        tabledata[is.na(tabledata)] <- "Not reported"

        tabledata <- tabledata %>% mutate(
            am_groups = ifelse(am_groups == "Antibacterials (ATC J01, A07AA, P01AB)", "Antibiotics (ATC J01, A07AA, P01AB)", am_groups)
        )

        # Output
        table <- datatable(
            tabledata,
            options = list(
                dom = "t",
                ordering = FALSE
            ),
            rownames = FALSE,
            container = getCtaAmcPdfTableContainer("Antimicrobial classes", hasPercentageCol = FALSE),
            selection = "none"
        )

        plot <- plot_list$overall_consuption

        list(
            div(
                div(class = "section-head-sub", sprintf("Use by antimicrobial classes in %s", maxYear)),
                div(
                    style = "padding-right: 30%;",
                    table
                )
            ),
            div(
                class = "page-break",
                div(class = "section-head-sub", sprintf("Use by antimicrobial classes, %s-%s", min(g_yearRange), max(g_yearRange))),
                legendElements,
                plot
            )
        )
    },
    # Antibiotics header
    NULL,
    # Use by AWaRe classification (table + graph)
    function(data_list, plot_list, maxYear, ...) {
        legendCategory <- c("#53AF32" = "Access", "#FFCC00" = "Watch", "#E30614" = "Reserve", "#9A9A9A" = "Not classified/Not recommended")
        legendElements <- generateHorizontalLegends(legendCategory, "AWaRe categories")
        line_60_legend <- tagList(
            div(
                class = "d-flex align-items-center mx-5",
                div(class = "simple-legend-indicator", style = "color: #2D7712; padding-right: 5px; font-weight: bolder; width: 2.5%; margin-right: 3px; margin-bottom: 3px;", "- - -"),
                div(class = "simple-legend-text", "70% Access target")
            )
        )
        legendElements <- tagList(legendElements, line_60_legend)

        data <- data_list$consuption_aware

        maxYear <- data$YEAR %>% max()
        minYear <- data$YEAR %>% min()

        data <- data %>%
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
            ) %>%
            select(-AWR_ORDER)

        # Output
        table <- datatable(
            tabledata,
            options = list(
                dom = "t",
                ordering = FALSE,
                columnDefs = list(list(className = "dt-center", targets = 1:(ncol(tabledata) - 1)))
            ),
            rownames = FALSE,
            container = getCtaAmcPdfTableContainer("AWaRe category"),
            selection = "none"
        )

        plot <- plot_list$consuption_aware
        plot_percentage <- plot_list$consuption_aware_percentage

        list(
            div(
                div(class = "section-head-sub", sprintf("Use of antibiotics by AWaRe classification in %s", maxYear)),
                div(
                    style = "padding-right: 30%;",
                    table
                )
            ),
            div(
                class = "page-break",
                div(class = "section-head-sub", sprintf("Use of antibiotics by AWaRe classification,  %s-%s", minYear, max(g_yearRange))),
                legendElements,
                plot_percentage,
                plot
            )
        )
    },
    # Use by pharmacological subgroup (ATC3) (table + graph)
    function(data_list, plot_list, maxYear, ...) {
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

        data <- data_list$consuption_atc3

        maxYear <- data$YEAR %>% max()
        data <- data %>%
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

        # Output
        table <- datatable(
            data,
            options = list(
                dom = "t",
                pageLength = nrow(data),
                ordering = FALSE,
                columnDefs = list(list(className = "dt-center", targets = 1:(ncol(data) - 1)))
            ),
            rownames = FALSE,
            container = getCtaAmcPdfTableContainer("Antibiotic subgroups (ATC3)"),
            selection = "none"
        )

        tableFootnoteText <- div()
        if (" NR" %in% data$DID) {
            tableFootnoteText <- tags$p("NR: Not reported")
        }

        plot <- plot_list$consuption_atc3
        plot_percentage <- plot_list$consuption_atc3_percentage
        list(
            div(
                div(class = "section-head-sub", sprintf("Use of antibiotics by pharmacological subgroup (ATC3) in %s", maxYear)),
                div(
                    style = "padding-right: 15%;",
                    table,
                    tableFootnoteText
                )
            ),
            div(
                class = "page-break",
                div(class = "section-head-sub", sprintf("Use of antibiotics by pharmacological subgroup (ATC3), %s-%s", min(g_yearRange), max(g_yearRange))),
                legendElements,
                plot,
                plot_percentage
            )
        )
    },
    # Use by route of administration (table + graph)
    function(data_list, plot_list, maxYear, ...) {
        legendCategory <- c(
            "#89B9E1" = "Oral",
            "#869876" = "Parenteral",
            "#D37F58" = "Inhalation",
            "#DFDD79" = "Rectal"
        )
        legendElements <- generateHorizontalLegends(legendCategory, "Routes of administration")

        data <- data_list$consuption_admin
        maxYear <- data$YEAR %>% max()
        data <- data %>%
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
        table <- datatable(
            tabledata,
            options = list(
                dom = "t",
                ordering = FALSE,
                columnDefs = list(list(className = "dt-center", targets = 1:(ncol(tabledata) - 1)))
            ),
            rownames = FALSE,
            container = getCtaAmcPdfTableContainer("Route of administration"),
            selection = "none"
        )

        plot <- plot_list$consuption_admin
        plot_percentage <- plot_list$consuption_admin_percentage

        list(
            div(
                div(class = "section-head-sub", sprintf("Use of antibiotics by route of administration in %s", maxYear)),
                div(
                    style = "padding-right: 30%;",
                    table
                )
            ),
            div(
                div(class = "section-head-sub", sprintf("Relative use of antibiotics by route of administration, %s-%s", min(g_yearRange), max(g_yearRange))),
                legendElements,
                plot,
                plot_percentage
            )
        )
    },
    # Antibiotics substances that made up 75% (DU75) of use (table)
    function(data_list, ...) {
        data <- data_list$du75
        max_year <- max(data$YEAR)
        data <- data %>% filter(YEAR == max_year)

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

        table <- datatable(
            data,
            options = list(
                dom = "t",
                ordering = FALSE
            ),
            rownames = FALSE,
            selection = "none",
            container = sketch,
            escape = FALSE
        )

        list(
            table
        )
    },
    # Use by pharmacological subgroup (ATC4) (table + graph)
    function(data_list, plot_list, maxYear, ...) {
        data <- data_list$amu_atc4

        table <- datatable(
            data,
            colnames = c("Subgroups (ATC4)", "DDD/1000 inh./day", "Percentage (%)"),
            options = list(
                dom = "t",
                ordering = FALSE,
                pageLength = nrow(data),
                columnDefs = list(list(className = "dt-center", targets = 1:(ncol(data) - 1)))
            ),
            rownames = FALSE,
            selection = "none"
        )

        legendElements <- plot_list$amu_atc4_legend
        plot <- plot_list$amu_atc4
        plot_percentage <- plot_list$amu_atc4_percentage

        list(
            p(sprintf("Antimicrobial class: %s", data_list$atc4_select)),
            div(
                div(class = "section-head-sub", sprintf("Use of Antimicrobial by subgroup (ATC4) in %s", maxYear)),
                div(
                    style = "padding-right: 15%;",
                    table
                )
            ),
            div(
                class = "page-break",
                div(class = "section-head-sub", sprintf("Use of Antimicrobial by subgroup (ATC4), %s-%s", min(g_yearRange), maxYear)),
                legendElements,
                plot,
                plot_percentage
            )
        )
    }
    # Not included
    # Use of penicillins (table + graph)
    # Use of non-penicillins beta-lactam antibiotics (table + graph)
)

# Generation function -----------------------------------------------------

cta_amc_generate_pdf_dl <- function(select_year, select_country, data_list, plot_list, hasDataAndSummary = TRUE) {
    year_lower <- min(g_yearRange)

    country <- filter(EI_Countrydta, Iso3 == select_country)$CountryTerritoryArea

    description_text <- HTML("
        This downloadable version of the GLASS-AMU country, territory, and area (CTA) profile provides an overview of the antimicrobial use annual data reported by the CTA to GLASS by the end of 2024. The comprehensive CTA profile is available in the online version of the GLASS dashboard<sup>1</sup>, where Individual images and the underlying data can be downloaded.
        <br><br>
        The profile begins by providing a few contextual information inherent to the national system for the reader to consider when interpreting the results. After presenting the total use by antimicrobial classes, the profile focuses on the use of antibiotics. For most sections, the profile provides a table summarizing the latest annual data and displays the 2016-2022 time series as plot(s).
        <br><br>
        Antimicrobials are classified according to the Anatomical Therapeutic Chemical (ATC) classification system, and the use volume is expressed in the number of Defined Daily Doses (DDDs)<sup>2</sup>.
        Use is reported for the total care (community and hospital level and public and private sector, aggregated) if else indicated, and expressed as number of DDDs per 1000 inhabitants per day and as relative use.
        The population is obtained from the <a class = 'page-header-links' href = 'https://population.un.org/wpp/' target = '_blank'>World Population Prospects 2024</a> (mid-year population estimates)<sup>3</sup>
        and adjusted by the level of coverage of the system indicated by the CTA, when this is below 95% of the UN population.
        To get the relative use of antibiotics by AWaRe categories (%), the 2023 version of the AWaRe classification<sup>4</sup> is applied. A detailed description of GLASS methods is provided in the 'GLASS methodology for surveillance of national antimicrobial use'<sup>5</sup>.
        <br><br><hr>

        <i class='report-footnote'>
        <sup>1</sup> GLASS dashboard. Available at:
        <a class = 'page-header-links' href='https://worldhealthorg.shinyapps.io/glass-dashboard/' target='_blank'>
        https://worldhealthorg.shinyapps.io/glass-dashboard/
        </a><br>
        <sup>2</sup> WHO Collaborating Centre for Drug Statistics Methodology, ATC classification index with DDDs 2022 Oslo, Norway 2021. Available at:
        <a class = 'page-header-links' href='https://www.whocc.no/atc_ddd_index/' target='_blank'>
        https://www.whocc.no/atc_ddd_index/
        </a><br>
        <sup>3</sup> United Nations, Department of Economic and Social Affairs, Population Division (2024). World Population Prospects 2024, Online Edition. <em>Available at:
        <a class = 'page-header-links' href='https://population.un.org/wpp/Download/Standard/MostUsed/' target='_blank'>
        https://population.un.org/wpp/Download/Standard/MostUsed/
        </a></em><br>
        <sup>4</sup> Web Annex C. WHO AWaRe (access, watch, reserve) classification of antibiotics for evaluation and monitoring of use, 2023. In: The selection and use of essential medicines 2023: Executive summary of the report of the 24th WHO Expert Committee on the Selection and Use of Essential Medicines, 24 - 28 April 2023. Geneva: World Health Organization; 2023 (WHO/MHP/HPS/EML/2023.04). Licence: CC BY-NC-SA 3.0 IGO. Available at:
        <a class = 'page-header-links' href='https://www.who.int/publications/i/item/WHO-MHP-HPS-EML-2023.04' target='_blank'>
        https://www.who.int/publications/i/item/WHO-MHP-HPS-EML-2023.04
        </a><br>
        <sup>5</sup> Global antimicrobial resistance and use surveillance system (GLASS) report 2022. Geneva: World Health Organization; 2022. Licence: CC BY-NC-SA 3.0 IGO. Available at:
        <a class = 'page-header-links' href='https://www.who.int/publications/i/item/9789240062702' target='_blank'>
        https://www.who.int/publications/i/item/9789240062702
        </a></i>
    ")

    inputs_list <- list(
        type = "CTA AMU",
        year = select_year,
        subtitle = sprintf("Antimicrobial use, for the period %s to %s", year_lower, select_year),
        description = description_text,
        title_country = country
    )

    # Loop through all available sections
    fig_len <- ifelse(hasDataAndSummary, length(cta_amc_subsection_title), 1)
    fig_list <- lapply(1:fig_len, function(idx) {
        if (is.null(cta_amc_fig_subection_functions[[idx]])) {
            return(list(
                title = "<h1>Antibiotics</h1>",
                text = "",
                sections = list(tags$div())
            ))
        }

        list(
            title = cta_amc_subsection_title[[idx]],
            text = HTML(cta_amc_subsection_text[[idx]]),
            sections = do.call(
                cta_amc_fig_subection_functions[[idx]],
                list(data_list = data_list, plot_list = plot_list, maxYear = as.numeric(select_year))
            )
        )
    })

    pdf_figs <- list("inputs" = inputs_list, "contents" = fig_list)

    return(pdf_figs)
}
