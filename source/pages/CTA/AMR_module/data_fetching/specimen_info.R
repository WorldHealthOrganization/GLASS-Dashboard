getSpecimenInfoDF <- function(Iso3) {
    chart_indicator_code <- "AMR_CTA_SDG_IND"

    query <- XMART_REMOTE_URL(
        table = "RELAY_GLASS_AMR_CTA",
        filters = paste0(
            "DIM_GEO_CODE_ISO3 eq '", Iso3, "'",
            " and IND_GRP_CODE in ('", chart_indicator_code, "')",
            " and IND_CODE in ('TOTALBCIS', 'TOTALBCISPERMILLION')"
        ),
        columns = c("DIM_GEO_CODE_ISO3", "IND_CODE", "DIM_TIME", "DIM_MEMBER_1_CODE", "VALUE_NUMERIC")
    )


    xm_data <- xm_retrieve_data_from_URL(query)

    if (is.null(nrow(xm_data)) || nrow(xm_data) == 0) {
        return(data.frame(Specimen = c(NA)))
    }

    all_indicators <- c(
        "totalBCIs" = "TOTALBCIS",
        "totalBCIsPerMillion" = "TOTALBCISPERMILLION"
    )

    xm_data <- xm_data %>%
        dplyr::rename(
            "Iso3" = DIM_GEO_CODE_ISO3,
            "Year" = DIM_TIME,
            "Specimen" = DIM_MEMBER_1_CODE,
            "value_name" = IND_CODE,
            "value" = VALUE_NUMERIC,
        ) %>%
        as.data.table() %>%
        dcast(Iso3 + Year + Specimen ~ value_name, value.var = "value") %>%
        safe_rename_columns(all_indicators) %>%
        dplyr::distinct()

    return(xm_data)
}
