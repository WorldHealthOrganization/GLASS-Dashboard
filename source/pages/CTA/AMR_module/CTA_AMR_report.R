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

cta_amr_subsection_text <- list(
    # blank as subsection text already displayed through subsection functions
    "", "", "", "", "", ""
)

# Subsection functions ----------------------------------------------------

cta_amr_fig_subection_functions <- list(
    # Contextual information
    function(select_country, select_year, ...) {
        # Population section
        popDF <- EI_Popdta %>% filter(Iso3 == select_country, Year == select_year)

        population <- div(
            class = "info-box d-flex align-items-center gap-1",
            div(
                class = "info-box-label info-box-label-small-font", style = "font-weight:bold",
                sprintf("Population %s (%s): ", select_year, popDF$PopulationSource)
            ),
            div(
                formatBigNumber_V(popDF$TotalPopulation)
            )
        )

        surveillanceDF <- EI_SurveillanceSites %>% filter(Iso3 == select_country, Year == as.numeric(select_year))
        implementationDF <- EI_Implementationdta %>%
            filter(Iso3 == select_country, Year == as.numeric(select_year)) %>%
            mutate(
                AMR_NCC = case_when(
                    AMR_NCC == "Not reported" ~ "No data",
                    AMR_NCC == "Established" ~ "Available",
                    AMR_NCC == "Establishment in progress" ~ "In progress",
                    TRUE ~ "Not available"
                ),
                AMR_NRL = case_when(
                    AMR_NRL == "Established" ~ "Available",
                    AMR_NRL == "Not reported" ~ "No data",
                    TRUE ~ "Not available"
                ),
                EQA_to_NRL = case_when(
                    EQA_to_NRL == "Provided" ~ "Available",
                    EQA_to_NRL == "Not reported" ~ "No data",
                    TRUE ~ "Not available"
                ),
                AMR_EQA_GLASS_labs = case_when(
                    AMR_EQA_GLASS_labs == "Provided to all laboratories" ~ "Available",
                    AMR_EQA_GLASS_labs == "Provided to some laboratories" ~ "Available",
                    AMR_EQA_GLASS_labs == "Not reported" ~ "No data",
                    TRUE ~ "Not available"
                ),
                AMR_AST_standards = case_when(
                    AMR_AST_standards == "CLSI" ~ "CLSI",
                    AMR_AST_standards == "CLSI|EUCAST" ~ "CLSI and EUCAST",
                    AMR_AST_standards == "EUCAST|CLSI" ~ "CLSI and EUCAST",
                    AMR_AST_standards == "CLSI|EUCAST|O" ~ "CLSI, EUCAST and other",
                    AMR_AST_standards == "EUCAST" ~ "EUCAST",
                    AMR_AST_standards == "EUCAST|O" ~ "EUCAST and other",
                    AMR_AST_standards == "O" ~ "Other than CLSI or EUCAST",
                    AMR_AST_standards == "Not reported" ~ "No data",
                    TRUE ~ "Not available"
                )
            )
        implementationDF[implementationDF == "Not_Enrolled"] <- "Not Enrolled"

        if (nrow(surveillanceDF) == 0) {
            GLASS_Num_Acute_HCF <- "-"
            GLASS_Num_Hospitals <- "-"
            GLASS_Percentage_EQA_Labs <- "-"
        } else {
            surveillanceDF[is.na(surveillanceDF)] <- "-"
            GLASS_Num_Acute_HCF <- surveillanceDF$GLASS_Num_Acute_HCF
            GLASS_Num_Hospitals <- surveillanceDF$GLASS_Num_Hospitals
            GLASS_Num_Labs <- surveillanceDF$GLASS_Num_Labs
            GLASS_Num_Labs_With_EQA <- surveillanceDF$GLASS_Num_Labs_With_EQA

            if (GLASS_Num_Labs == "-") {
                GLASS_Percentage_EQA_Labs <- "-"
            } else if (GLASS_Num_Labs_With_EQA == "-") {
                GLASS_Percentage_EQA_Labs <- "0%"
            } else {
                GLASS_Percentage_EQA_Labs <- round(
                    as.numeric(GLASS_Num_Labs_With_EQA) * 100 / as.numeric(GLASS_Num_Labs),
                    digits = 1
                ) |> paste0("%")
            }
        }

        NCC_data <- implementationDF$AMR_NCC
        NRL_data <- implementationDF$AMR_NRL
        EQA_NRL_data <- implementationDF$EQA_to_NRL
        AST_data <- implementationDF$AMR_AST_standards
        EQA_GLASS_data <- implementationDF$AMR_EQA_GLASS_labs

        system_indicators <- div(
            class = "data-availability-section",
            div(class = "section-header", "National AMR Surveillance System Indicators"),
            div(
                class = "data-participation-table",
                div(
                    div(style = "width: 75%;", "National coordination centre"),
                    div(style = "width: 25%;", NCC_data)
                ),
                div(
                    div(style = "width: 75%;", "National reference laboratory"),
                    div(style = "width: 25%;", NRL_data)
                ),
                div(
                    div(style = "width: 75%;", "External quality assurance of national reference laboratory"),
                    div(style = "width: 25%;", EQA_NRL_data)
                ),
                div(
                    div(style = "width: 75%;", "International standards for AST"),
                    div(style = "width: 25%;", AST_data)
                ),
                div(
                    div(style = "width: 75%;", span(HTML("External quality assurance (EQA) provided <strong>to all</strong> laboratories reporting AST to GLASS"))),
                    div(style = "width: 25%;", EQA_GLASS_data)
                ),
                div(
                    div(style = "width: 75%;", "Percentage of laboratories reporting to GLASS, where EQA is provided"),
                    div(style = "width: 25%;", GLASS_Percentage_EQA_Labs)
                )
            )
        )

        surveillance_sites <- div(
            class = "data-availability-section",
            div(class = "section-header", "Numbers of Surveillance Sites Reporting Data to GLASS-AMR"),
            div(
                class = "data-participation-table",
                div(
                    div(style = "width: 75%;", "Total health facilites"),
                    div(style = "width: 25%;", GLASS_Num_Acute_HCF)
                ),
                div(
                    div(style = "width: 75%;", "Hospitals"),
                    div(style = "width: 25%;", GLASS_Num_Hospitals)
                )
            ),
            div(
                style = "margin-top: 15px;",
                tags$p("Total health facilities comprise from standalone facilities delivering outpatient (ambulatory) care only to hospitals (facilities that deliver inpatient care). Counts refer to facilities that can deliver acute care. Facilities delivering long-term care only (e.g., nursing homes, rehabilitation centres) are excluded from the counts.")
            )
        )

        list(
            population,
            system_indicators,
            surveillance_sites
        )
    },
    # Total bacteriologically confirmed infections in Year
    function(function_list, data_list, specimen, select_year, ...) {
        list(
            function_list$getSpecimenInfobox(
                df = data_list$allCaseDF(),
                popDF = data_list$popDF(),
                specimen = specimen,
                year = select_year, isPDF = TRUE
            )
        )
    },
    # Sustainable Development Goals (SDG) AMR Indicators (Year range)
    function(function_list, data_list, ...) {
        list(
            function_list$getSDGIndicatorSection(
                df = data_list$ageDF(), specimen = "BLOOD", isPDF = TRUE,
                pathogenName = "Escherichia coli",
                antibioticGroup = "Third-generation cephalosporins",
                tableFootnote = HTML("<p style='margin-bottom: 5px;'>The table shows AST coverage for third-generation cephalosporins in <i>E. coli</i> overall, and the distribution of BCIs with AST by patient age group. Testing coverage is calculated by taking the maximum number of BCIs with AST results for any of the third-generation cephalosporins under surveillance. Percentages displayed in the \"total\" column, are calculated as the number of BCIs with AST results each year out of the total BCIs due to <i>E. coli</i> in the same year. Total BCIs with AST include observations where the age of the patient is unknown.</p>"),
                chartFootnote = HTML("<p>Resistance to third-generation cephalosporins is calculated by taking the maximum resistance value identified from individual antibiotics, where more than one antibiotic was tested. The denominator of the resistance percentage calculation may thus differ from the number displayed in the testing coverage table.</p><p>Percentages are calculated considering total BCIs with AST for the relevant antibiotic/s. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown).</p>")
            ),
            function_list$getSDGIndicatorSection(
                df = data_list$ageDF(), specimen = "BLOOD", isPDF = TRUE,
                pathogenName = "Staphylococcus aureus",
                antibioticGroup = "Methicillin",
                tableFootnote = HTML("<p style='margin-bottom: 5px;'>The table shows AST coverage for methicillin-resistance in <i>S. aureus</i> overall, and the distribution of BCIs with AST by patient age group. Testing coverage is calculated by taking the maximum number of BCIs with AST results for oxacillin and/or second-generation cephalosporins (that is, cefoxitin). Percentages displayed in the \"total\" column, are calculated as the number of BCIs with AST results each year out of the total BCIs due to <i>S. aureus</i> in the same year. Total BCIs with AST include observations where the age of the patient is unknown.</p>"),
                chartFootnote = HTML("<p>Methicillin-resistance in <i>S. aureus</i> has been calculated by considering AST results for both oxacillin and/or cefoxitin and by taking the maximum resistance value where both antibiotics were tested. The denominator of the resistance percentage calculation may thus differ from the number displayed in the testing coverage table.</p><p>Percentages are calculated considering total BCIs with AST for the relevant antibiotic/s. Observations based on < 10 BCIs with AST, are excluded from the plot (not shown).</p>")
            )
        )
    },
    # Resistance to individual antimicrobials (Year)
    function(function_list, data_list, specimen, resist_year = 2021, ...) {
        data <- data_list$ageDF()

        pathogen_list <- (data %>% filter(Specimen == specimen))$PathogenName %>%
            unique()

        fig_list <- lapply(pathogen_list, function_list$getResistanceAntimicrobialSection, df = data, specimen = specimen, isPDF = TRUE, year = resist_year)

        fig_list <- fig_list[!sapply(fig_list, is.null)]

        fig_list
    },
    # Frequency of drug-resistant BCIs (Year)
    function(function_list, data_list, specimen, freq_year = 2021, ...) {
        list(
            function_list$getFrequencySection(df = data_list$allCaseDF(), specimen = specimen, isPDF = TRUE, year = freq_year)
        )
    },
    # Frequency of drug-resistant BCIs by patient demographics and infection origin (Year)
    function(function_list, data_list, specimen, freq_origin_year = 2021, ...) {
        if (specimen == "BLOOD") {
            list(
                function_list$getFrequencyDemographicOriginSection(df = data_list$SDGDemographicsDF, specimen = specimen, isSDG = TRUE, isPDF = TRUE, year = freq_origin_year),
                function_list$getFrequencyDemographicOriginSection(df = data_list$selectedDemographicsDF_Blood, specimen = specimen, isPDF = TRUE, year = freq_origin_year)
            )
        } else { # specimen == "URINE"

            freq_demo <- function_list$getFrequencyDemographicOriginSection(df = data_list$selectedDemographicsDF_Urine, specimen = specimen, isPDF = TRUE, year = freq_origin_year)



            list(
                freq_demo,
                if (!is.null(freq_demo)) {
                    div(class = "bottom-plot-padding")
                }
            )
        }
    }
)

# Generation function -----------------------------------------------------
cta_amr_generate_pdf_dl <- function(select_year, select_country, data_list, function_list, resist_year = 2021, freq_year = 2021, freq_origin_year = 2021) {
    country_df <- EI_Countrydta %>% filter(Iso3 == select_country)
    incomeInfo <- country_df$IncomeWorldBankJune2023
    enrollmentAMCData <- as.Date(country_df$EnrollmentDateAMC, format = "%d/%m/%Y") %>% year()
    enrollmentAMCData <- ifelse(!is.na(enrollmentAMCData) && enrollmentAMCData != "2023", enrollmentAMCData, "Not enrolled")

    enrollmentAMRData <- as.Date(country_df$EnrollmentDateAMR, format = "%d/%m/%Y") %>% year()
    enrollmentAMRData <- ifelse(!is.na(enrollmentAMRData) && enrollmentAMRData != "2023", enrollmentAMRData, "Not enrolled")

    cta_amr_subsection_title <- list(
        "Contextual information", # Unique
        "",
        "Sustainable Development Goals (SDG) AMR Indicators", # Blood
        sprintf("Resistance to individual antibiotics (%s)", resist_year), # Blood, Gastro, Gono, Urine
        sprintf("Frequency of drug-resistant BCIs (%s)", freq_year), # Blood, Gastro, Gono, Urine
        sprintf("Frequency of drug-resistant BCIs by patient demographics and infection origin (%s)", freq_origin_year) # Blood, Urine
    )

    description_text <- HTML("
                             The GLASS-AMR profile begins by describing the status of the national AMR surveillance system in 2022 (see contextual information). Summary", freq_origin_year, "AMR data for bacteriologically confirmed infections (BCIs) due to bacterial pathogens under surveillance, are then shown by infectious syndrome in separate data tabs. Under the bloodstream tab,", paste0("2016-", freq_origin_year), "AMR time series are also presented, where available, for Sustainable Development Goal (SDG) AMR indicators.
                             <br><br>
                             Several summary statistics are presented. First, percentage resistance to individual antibiotics is calculated for each infectious syndrome and bacterial pathogen combination as the number of BCIs with resistant or non-susceptible antibiotic susceptibility test (AST) results, out of the total BCIs with interpretable AST. Second, bacterial pathogen frequencies per 100 000 tested patients are calculated for each combination as (number of BCIs / number of sampled patients) *100 000. Third, the frequency of drug-resistant bacterial pathogens is calculated as (number of resistant BCIs / number of sampled patients) *100 000.
                             <br><br>
                             Frequency data are available only if numbers of patients sampled in 2022 were reported to GLASS-AMR in addition to reporting microbiology test results (that is, BCIs). 95% confidence intervals (CIs) for percentage and frequency estimates have been calculated using the Wilson method. The frequency of selected drug-resistant pathogens by patient age and sex, and by infection origin (that is, either community or hospital origin, depending on the likely onset of the identified BCI), are shown subject to the availability of data.
                             <br><br>")

    inputs_list <- list(
        type = "CTA AMR",
        year = select_year,
        subtitle = "Antibiotic resistance",
        description = description_text,
        country = country_df$CountryTerritoryArea,
        who_region = country_df$WHORegionName,
        income_group = incomeInfo,
        amc_enroll_yr = enrollmentAMCData,
        amr_enroll_yr = enrollmentAMRData
    )

    subsection_table <- data.frame(
        idx = c(1, 2:6, 2, 4:5, 2, 4:5, 2, 4:6),
        specimen = c(
            "NA",
            "BLOOD", "BLOOD", "BLOOD", "BLOOD", "BLOOD",
            "STOOL", "STOOL", "STOOL",
            "UROGENITAL", "UROGENITAL", "UROGENITAL",
            "URINE", "URINE", "URINE", "URINE"
        )
    )

    fig_list <- lapply(1:nrow(subsection_table), function(row_idx) {
        idx <- subsection_table$idx[[row_idx]]
        specimen <- subsection_table$specimen[[row_idx]]

        amr_sections <- cta_amr_fig_subection_functions[[idx]](
            function_list = function_list,
            data_list = data_list,
            specimen = specimen,
            select_country = select_country,
            select_year = select_year,
            resist_year = resist_year,
            freq_year = freq_year,
            freq_origin_year = freq_origin_year
        )

        specimen_name <- which(specimen == g_specimen_lookup, g_specimen_lookup) %>% names()
        if (idx == 2) {
            title <- sprintf("<h1>%s</h1>", specimen_name)
            specimen_name <- NULL
        } else {
            title <- cta_amr_subsection_title[[idx]]
        }

        amr_list <- list(
            title = title,
            text = cta_amr_subsection_text[[idx]],
            syndrome = specimen_name,
            sections = amr_sections
        )

        return(amr_list)
    })

    # remove any items without sections
    fig_list <- fig_list[sapply(fig_list, function(fig) {
        s <- fig$sections
        s <- s[!sapply(s, is.null)]
        length(s) != 0
    })]

    pdf_figs <- list("inputs" = inputs_list, "contents" = fig_list)

    return(pdf_figs)
}
