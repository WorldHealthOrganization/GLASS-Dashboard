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

amu_table <- function(summary_dat, country_dat, year) {
    dat <- summary_dat %>%
        # Handle country mapping
        left_join(country_dat, by = c("COUNTRY" = "Iso3")) %>%
        filter(YEAR == year, !is.na(CountryTerritoryArea)) %>%
        # Get required cols
        select(
            "Country" = CountryTerritoryArea,
            "Type of data" = LEVEL,
            "Sources of data" = AMC_DAT_SOURCE,
            "Health level" = H.LEVELS,
            "Health sector" = H.SECTORS,
            "Population coverage (%)" = COVERAGE,
            AB, AFM, AV, AT, AM,
            Disclaimer_text,
            Disclaimer_i,
            "WHOCountryCode" = COUNTRY
        ) %>%
        mutate(cta_sort_format = gsub("^o", "O", Country)) %>% # Handle 'occupied Palestinian territory...'
        arrange(cta_sort_format)

    return(dat)
}

amu_table_handle_disclaimer <- function(data) {
    data <- data %>%
        mutate(
            health = paste0(
                "<b>Level:</b> ", `Health level`, "<br>",
                "<b>Sector:</b> ", `Health sector`
            )
        ) %>%
        mutate(
            health = ifelse(Disclaimer_text == "", health, ""),
            `Population coverage (%)` = ifelse(Disclaimer_text == "", `Population coverage (%)`, "")
        )

    data %>%
        select(Country, "Type of data", health, "Population coverage (%)")
}
