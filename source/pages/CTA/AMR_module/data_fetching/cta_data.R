get_data_availability <- function(Iso3) {
    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '",
            Iso3,
            "'",
            "and IND_CODE eq 'IMPLEMENTATION_ENROLLEDAMR'",
            " and IND_GRP_CODE in ('AMR_CTA_NASS_IND')"
        ),
        columns = c("VALUE_LABEL")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(FALSE)
    }

    if (
        is.null(xm_data$VALUE_LABEL) ||
            is.na(xm_data$VALUE_LABEL) ||
            length(xm_data$VALUE_LABEL) != 1
    ) {
        return(FALSE)
    }

    return(xm_data$VALUE_LABEL == "Yes")
}


# Currently not needed.
# Country data is fetched from EI_Countrydta.RDS, which is required
# for AMU dashboards.
get_who_cta_data <- function(Iso3) {
    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '", Iso3, "'",
            " and IND_GRP_CODE in ('AMR_CTA_COUNTRY_IND')"
        ),
        columns = c("IND_UUID", "VALUE_NUMERIC", "DIM_TIME")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    all_indicators <- c(
        "WHORegionName" = "WHOREGIONNAME",
        "IncomeWorldBankJune2023" = "IncomeWorldBankJune2023",
        "WHOLegalStatus" = "WHOLEGALSTATUS"
    )

    xm_data <- xm_data %>%
        distinct() %>%
        as.data.table() %>%
        dcast(. ~ IND_CODE) %>%
        safe_rename_columns(all_indicators) %>%
        distinct()


    xm_data <- xm_data %>%
        dplyr::select("Population" = VALUE_NUMERIC, "Year" = DIM_TIME) %>%
        dplyr::distinct()

    return(xm_data)
}

get_population_data <- function(Iso3) {
    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = sprintf(
            "DIM_GEO_CODE_ISO3 eq '%s' and IND_GRP_CODE in ('AMR_CTA_POP_IND')",
            Iso3
        ),
        columns = c("IND_UUID", "VALUE_NUMERIC", "DIM_TIME")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(data.frame(Population = c(0), Year = c(NA)))
    }

    xm_data <- xm_data %>%
        dplyr::select("Population" = VALUE_NUMERIC, "Year" = DIM_TIME) %>%
        dplyr::distinct()

    return(xm_data)
}



get_surveillance_data <- function(Iso3) {
    chart_indicator_code <- "('AMR_CTA_NASS_IND', 'AMR_CTA_NSSRG_IND')"

    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '", Iso3, "'",
            " and IND_GRP_CODE in ", chart_indicator_code
        ),
        columns = c("IND_CODE", "VALUE_LABEL")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    all_indicators <- c(
        "NCC_data" = "IMPLEMENTATION_NCC_ESTABLISHED",
        "NRL_data" = "IMPLEMENTATION_NRL_DESIGNATED",
        "EQA_NRL_data" = "IMPLEMENTATION_NRL_PARTICIPATE_EQA",
        "AST_data" = "IMPLEMENTATION_AST_STANDARDS",
        "EQA_GLASS_data" = "IMPLEMENTATION_AMR_EQA_GLASS_LABS",
        "GLASS_Percentage_EQA_Labs" = "GLASS_PER_LABS",
        "GLASS_Num_Acute_HCF" = "GLASS_NUM_ACUTE_HCF",
        "GLASS_Num_Hospitals" = "GLASS_NUM_HOSPITALS"
    )

    xm_data <- xm_data %>%
        distinct() %>%
        as.data.table() %>%
        dcast(. ~ IND_CODE) %>%
        safe_rename_columns(all_indicators) %>%
        distinct()

    return(xm_data)
}
