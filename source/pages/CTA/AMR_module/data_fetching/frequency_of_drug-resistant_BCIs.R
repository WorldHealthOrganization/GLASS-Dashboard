getFrequencyPathogenXMartData <- function(Iso3, specimen, year = g_max_year) {
    chart_indicator_code <- "AMR_CTA_FREQBCI_IND"

    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '", Iso3, "'",
            " and IND_GRP_CODE in ('", chart_indicator_code, "')",
            " and DIM_TIME eq '", year, "'",
            " and DIM_MEMBER_1_CODE eq '", specimen, "'"
        ),
        columns = c("DIM_GEO_CODE_ISO3", "DIM_TIME", "IND_CODE", "DIM_MEMBER_2_CODE", "VALUE_NUMERIC")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    # "RESITANCE" is how the value is recorded in XMart
    required_indicators <- c(
        "NumSampledPatients" = "NUMSAMPLEDPATIENTS",
        "InterpretableAST" = "INTERPRETABLEAST",
        "Resistant" = "RESISTANT",
        "percentFrequency" = "RESITANCEFREQUENCY",
        "upper" = "RESITANCEFREQUENCYUPPER",
        "lower" = "RESITANCEFREQUENCYLOWER"
    )

    if (has_missing_indicators(xm_data, required_indicators, chart_indicator_code)) {
        return(NULL)
    }

    xm_data <- xm_data %>%
        dplyr::rename(
            "Iso3" = DIM_GEO_CODE_ISO3,
            "Year" = DIM_TIME,
            "value_name" = IND_CODE,
            "value" = VALUE_NUMERIC,
            "PathogenName" = DIM_MEMBER_2_CODE
        ) %>%
        as.data.table() %>%
        dcast(PathogenName + Iso3 + Year ~ value_name, value.var = "value") %>%
        safe_rename_columns(required_indicators) %>%
        dplyr::distinct()

    return(xm_data)
}

getFrequencyResistantXMartData <- function(Iso3, specimen, year = g_max_year) {
    chart_indicator_code <- "AMR_CTA_FREQBCIPATH_IND"

    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '",
            Iso3,
            "'",
            " and IND_GRP_CODE in ('",
            chart_indicator_code,
            "')",
            " and DIM_TIME eq '",
            year,
            "'",
            " and DIM_MEMBER_1_CODE eq '",
            specimen,
            "'"
        ),
        columns = c(
            "DIM_GEO_CODE_ISO3",
            "IND_CODE",
            "DIM_MEMBER_2_CODE",
            "DIM_MEMBER_5_CODE",
            "VALUE_NUMERIC"
        )
    )

    xm_data <- xm_retrieve_data_from_URL(query)
    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    required_indicators <- c(
        "NumSampledPatients" = "NUMSAMPLEDPATIENTS",
        "InterpretableAST" = "INTERPRETABLEAST",
        "Resistant" = "RESISTANT",
        "percentFrequency" = "RESITANCEFREQUENCY",
        "upper" = "RESITANCEFREQUENCYUPPER",
        "lower" = "RESITANCEFREQUENCYLOWER"
    )

    if (
        has_missing_indicators(
            xm_data,
            required_indicators,
            chart_indicator_code
        )
    ) {
        return(NULL)
    }

    xm_data <- xm_data %>%
        dplyr::rename(
            "Iso3" = DIM_GEO_CODE_ISO3,
            "value_name" = IND_CODE,
            "value" = VALUE_NUMERIC,
            "PathogenName" = DIM_MEMBER_2_CODE,
            "AntibioticGroup" = DIM_MEMBER_5_CODE
        ) %>%
        dplyr::filter(AntibioticGroup != "Third-generation cephalosporins") %>%
        distinct() %>%
        as.data.table() %>%
        dcast(
            PathogenName + AntibioticGroup + Iso3 ~ value_name,
            value.var = "value"
        ) %>%
        safe_rename_columns(required_indicators) %>%
        dplyr::distinct()

    return(xm_data)
}
