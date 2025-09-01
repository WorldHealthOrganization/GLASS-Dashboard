getResistanceXMartData <- function(
    Iso3,
    specimen,
    pathogenName,
    year = g_max_year
) {
    chart_indicator_code <- "AMR_CTA_RESISTANT_IND"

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
            "'",
            " and DIM_MEMBER_2_CODE eq '",
            pathogenName,
            "'"
        ),
        columns = c(
            "DIM_GEO_CODE_ISO3",
            "IND_CODE",
            "DIM_MEMBER_3_CODE",
            "DIM_MEMBER_4_CODE",
            "DIM_MEMBER_5_CODE",
            "VALUE_NUMERIC"
        )
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    required_indicators <- c(
        "InterpretableAST" = "INTERPRETABLEAST",
        "Resistant" = "PERCENTAGERESISTANT",
        "TotalPathogenIsolates" = "TOTALPATHOGENISOLATES",
        "percentage" = "PERCENTAGERESISTANCE",
        "percentageTotal" = "PERCENTAGETOTALN"
    )

    all_indicators <- c(
        required_indicators,
        "lower" = "PERCENTAGERESISTANCELOWER",
        "upper" = "PERCENTAGERESISTANCEUPPER"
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
            "antibiotic" = DIM_MEMBER_3_CODE,
            "AgeGrouping" = DIM_MEMBER_4_CODE,
            "AntibioticGroup" = DIM_MEMBER_5_CODE
        ) %>%
        as.data.table() %>%
        dcast(
            AntibioticGroup + antibiotic + AgeGrouping + Iso3 ~ value_name,
            value.var = "value"
        ) %>%
        safe_rename_columns(
            all_indicators,
            populate_missing_columns = as.numeric(NA)
        ) %>%
        dplyr::distinct()

    return(xm_data)
}
