getSDGIndicatorsXMartData <- function(Iso3, specimen, year = g_max_year, pathogenName = c("Escherichia coli", "Staphylococcus aureus")) {
    chart_indicator_code <- "AMR_CTA_SDG_IND"
    pathogenFilter <- paste0(
        "('", paste0(pathogenName, collapse = "', '"), "')"
    )

    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '", Iso3, "'",
            " and IND_GRP_CODE in ('", chart_indicator_code, "')",
            " and DIM_MEMBER_1_CODE eq '", specimen, "'",
            " and DIM_MEMBER_2_CODE in ", pathogenFilter
        ),
        columns = c("DIM_GEO_CODE_ISO3", "IND_CODE", "DIM_TIME", "DIM_MEMBER_3_CODE", "DIM_MEMBER_4_CODE", "VALUE_NUMERIC")
    )

    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(NULL)
    }

    required_indicators <- c(
        "Resistant" = "PERCENTAGERESISTANT",
        "DenominatorResistant" = "PERCENTAGEINTERPRETABLEAST",
        "InterpretableAST" = "INTERPRETABLEAST",
        "PercentResistant" = "PERCENTAGERESISTANCE",
        "lower" = "PERCENTAGERESISTANCELOWER",
        "upper" = "PERCENTAGERESISTANCEUPPER",
        "TotalPathogenAntibiotic" = "TOTALASTPATHOGENANTIBIOTIC",
        "percentageTotal" = "PERCENTAGETOTALN",
        "TotalBCI" = "TOTALBCIALL"
    )

    # "NUMSAMPLEDPATIENTS",
    if (has_missing_indicators(xm_data, required_indicators, chart_indicator_code)) {
        return(NULL)
    }

    xm_data <- xm_data %>%
        dplyr::rename(
            "Iso3" = DIM_GEO_CODE_ISO3,
            "Year" = DIM_TIME,
            "value_name" = IND_CODE,
            "value" = VALUE_NUMERIC,
            "AntibioticGroup" = DIM_MEMBER_3_CODE,
            "AgeGrouping" = DIM_MEMBER_4_CODE,
        ) %>%
        as.data.table() %>%
        dcast(AntibioticGroup + AgeGrouping + Iso3 + Year ~ value_name, value.var = "value") %>%
        safe_rename_columns(required_indicators) %>%
        mutate(Year = as.numeric(Year)) %>%
        dplyr::distinct()

    return(xm_data)
}
