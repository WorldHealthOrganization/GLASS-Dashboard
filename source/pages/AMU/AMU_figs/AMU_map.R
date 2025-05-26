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

amu_map <- function(selectedYear = "2021", selectedRegion, isDtDl = FALSE) {
    country_data <- EI_Countrydta %>% mutate(EnrollmentYearAMC = substr(EnrollmentDateAMC, nchar(EnrollmentDateAMC) - 3, nchar(EnrollmentDateAMC)))

    finalmap <- list()

    WhoColours <- c("#00205C", "#3399FF", "white")
    ALLCategories <- c("Enrolled and data provided", "Enrolled but no data provided", "In selected region")

    year_country_dat <- data_AMU %>%
        filter(YEAR == selectedYear)
    year_summary_dat <- amu_summary %>%
        filter(YEAR == selectedYear)

    subMap <- country_data %>%
        mutate(
            EnAMC = (!is.na(EnrolledAMC) & EnrolledAMC == "Yes" & EnrollmentYearAMC <= (max(g_yearRange) + 1)),
            amcData = (Iso3 %in% year_country_dat$COUNTRY | Iso3 %in% year_summary_dat$COUNTRY)
        )

    if (selectedRegion == "All") {
        subMap <- subMap
    } else {
        subMap <- subMap %>% filter(WHORegionName == selectedRegion)
    }

    if (isDtDl) {
        subMap$var <- case_when(
            subMap$EnAMC & subMap$amcData ~ ALLCategories[1],
            subMap$EnAMC & !subMap$amcData ~ ALLCategories[2],
            TRUE ~ "Not enrolled"
        )

        subMap <- subMap %>%
            select(Iso3, CountryTerritoryArea, WHORegionName, EnrolledAMC, "HasAMCData" = amcData, "Label" = var)

        return(subMap)
    }

    subMap$var <- case_when(
        subMap$EnAMC & subMap$amcData ~ ALLCategories[1],
        subMap$EnAMC & !subMap$amcData ~ ALLCategories[2],
        TRUE ~ ALLCategories[3]
    )

    subMap$var[is.na(subMap$var)] <- NA
    subMap <- data.frame(iso3 = subMap$Iso3, var = subMap$var)

    mapColours <- WhoColours[sort(match(unique(subMap$var), ALLCategories))]
    finalmap <- whomap(subMap,
        colours = mapColours,
        legend.pos = "none",
        water.col = "white",
        na.col = "#BFBFBF",
        line.width = 0.5
    )

    return(finalmap)
}
