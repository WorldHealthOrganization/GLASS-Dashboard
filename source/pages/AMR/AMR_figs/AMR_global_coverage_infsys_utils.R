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


# XMART data retrieval / processing ---------------------------------------


# NOTE we need to filter infsys later
xm_get_global_coverage_infsys_data <- function(year) {
    ind_grp <- "AMR_POPULATION"

    # columns to retrieve from the relay table
    columns <- c(
        "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49", "DIM_MEMBER_1_CODE",
        "IND_CODE", "VALUE_NUMERIC", "VALUE_COMMENTS"
    )

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    year_filter <- sprintf("DIM_TIME eq '%s'", year)

    filter <- paste(ind_grp_filter, year_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}


xm_process_global_coverage_infsys_data <- function(xm_data) {
    xm_processed_data <- xm_data |>
        as.data.table() |>
        data.table::dcast(DIM_GEO_CODE_ISO3 + DIM_GEO_CODE_M49 + DIM_MEMBER_1_CODE + VALUE_COMMENTS ~ IND_CODE,
            value.var = "VALUE_NUMERIC"
        ) |>
        dplyr::select(
            "iso3" = "DIM_GEO_CODE_ISO3", "m49" = "DIM_GEO_CODE_M49",
            "Specimen" = "DIM_MEMBER_1_CODE",
            "TotalSpecimenIsolates" = "POP_TOTALSPECIMENISOLATES",
            "BCIsPerMillion" = "POP_BCISPERMILLION",
            "TotalSpecimenIsolatesWithAST" = "POP_TOTALSPECIMENISOLATESWITHAST",
            "TotalPopulation" = "POP_TOTALPOPULATION",
            "ASTResult" = "POP_ASTRESULT",
            "IsolsPerMillion" = "POP_ISOLSPERMILLION", "Bins8q" = "POP_BINS8Q",
            legend = "VALUE_COMMENTS"
        )

    xm_processed_data <- xm_processed_data |>
        dplyr::mutate(var = legend, bin = Bins8q)

    return(xm_processed_data)
}


xm_filter_global_coverage_infsys_data <- function(xm_processed_data, infsys) {
    xm_processed_data <- xm_processed_data %>% filter(Specimen == infsys)

    return(xm_processed_data)
}


xm_process_global_coverage_infsys_table <- function(data, region = g_globalRegionVal) {
    region_mapping <- g_region_mapping |>
        mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

    # Join with the region mapping data by m49
    data <- left_join(data, region_mapping, by = c("m49" = "GEO_CODE_M49"))

    # if the region is not "001" (g_globalRegionVal), filter the data to keep only records with a GROUP_CODE that matches the region
    if (region != g_globalRegionVal) {
        data <- data |>
            filter(GROUP_CODE == region)
    }

    # select important data to show on the table, order matters
    data <- data |>
        dplyr::select(
            CountryTerritoryArea = GEO_NAME_SHORT, BCIsPerMillion,
            TotalSpecimenIsolates, IsolsPerMillion,
            TotalSpecimenIsolatesWithAST, ASTResult
        )

    # format value of the numeric data on table
    data <- data |>
        mutate(
            BCIsPerMillion = as.numeric(sprintf("%.1f", BCIsPerMillion)),
            IsolsPerMillion = as.numeric(sprintf("%.1f", IsolsPerMillion)),
            ASTResult = as.numeric(sprintf("%.1f", ASTResult * 100))
        ) |>
        arrange(CountryTerritoryArea)

    return(data)
}


xm_get_global_coverage_infsys_legend <- function() {
    ind_grp <- "AMR_POPULATION"

    # columns to retrieve from the relay table
    columns <- c("DIM_GEO_CODE_ISO3", "IND_CODE", "VALUE_NUMERIC", "VALUE_COMMENTS")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    ind_code_filter <- "IND_CODE eq 'POP_BINS8Q'"
    region_filter <- "DIM_GEO_CODE_TYPE ne 'WHOREGION'"

    filter <- paste(ind_grp_filter, ind_code_filter, region_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    legend_data <- xm_data |>
        as.data.table() |>
        dplyr::distinct() |>
        dplyr::select(
            "iso3" = "DIM_GEO_CODE_ISO3",
            "Bins8q" = "VALUE_NUMERIC",
            "legend" = "VALUE_COMMENTS"
        ) |>
        dplyr::mutate(var = legend, bin = Bins8q)

    legend <- getWhoLegends(legend_data)

    return(legend)
}



# ---------------------------------------------------------------------------------------------


# method to produce who map
create_global_coverage_infsys_map <- function(data) {
    mapColours <- g_amr_whoColours[sort(unique(data$bin))]

    map <- whomap(data,
        colours = mapColours, water.col = "transparent", na.col = "white",
        legend.pos = "none",
        line.width = 0.5
    )

    return(map)
}

# table header template
global_coverage_table_header <- function() {
    sketch <- htmltools::withTags(table(
        thead(
            tr(
                th(class = "table-header", width = "15%", tags$div("Country")),
                th(class = "table-header", tags$div("Total BCIs per"), tags$div("million population")),
                th(class = "table-header", tags$div("Absolute number"), tags$div("of BCIs")),
                th(class = "table-header", tags$div("Total BCIs with AST per"), tags$div("million population")),
                th(class = "table-header", tags$div("Absolute number"), tags$div("of BCIs with AST")),
                th(class = "table-header", tags$div("% of BCIs with AST"))
            )
        )
    ))
}
