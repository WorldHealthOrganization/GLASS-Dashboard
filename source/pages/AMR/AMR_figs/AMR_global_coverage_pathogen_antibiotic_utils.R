# Code developed by Epi-interactive -----------------------------------------------------------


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


# ---------------------------------------------------------------------------------------------


# XMART data retrieval / processing ---------------------------------------


xm_get_global_coverage_pathogen_antibiotic_data <- function(year, infsys, pathogen, antibiotic) {
    ind_grp <- "AMR_POPULATION_BACT_ANTI"

    # columns to retrieve from the relay table
    columns <- c(
        "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49",
        "DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE",
        "IND_CODE", "VALUE_NUMERIC", "VALUE_COMMENTS"
    )

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    region_filter <- "DIM_GEO_CODE_TYPE ne 'WHOREGION'"
    year_filter <- sprintf("DIM_TIME eq '%s'", year)

    pathogen_filter <- sprintf("DIM_MEMBER_2_CODE eq '%s'", pathogen)
    antibiotic_filter <- sprintf("DIM_MEMBER_3_CODE eq '%s'", antibiotic)

    filter <- paste(ind_grp_filter, infsys_filter, region_filter, year_filter, pathogen_filter, antibiotic_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}


xm_process_global_coverage_pathogen_antibiotic_data <- function(xm_data) {
    if (nrow(xm_data) == 0) {
        return(NULL)
    }

    xm_processed_data <- xm_data |>
        as.data.table() |>
        dplyr::distinct() |>
        data.table::dcast(DIM_GEO_CODE_ISO3 + DIM_GEO_CODE_M49 + VALUE_COMMENTS ~ IND_CODE, value.var = "VALUE_NUMERIC") |>
        dplyr::select(
            "iso3" = "DIM_GEO_CODE_ISO3", "m49" = "DIM_GEO_CODE_M49",
            "TotalPathogenIsolates" = "POP_BACT_ANTI_TOTALPATHOGENISOLATES",
            "BCIsPerMillion" = "POP_BACT_ANTI_BCISPERMILLION",
            "TotalSpecimenIsolatesWithAST" = "POP_BACT_ANTI_TOTALANTIBIOTICISOLATESWITHAST",
            "ASTResult" = "POP_BACT_ANTI_ASTRESULT",
            "TotalPopulation" = "POP_BACT_ANTI_TOTALPOPULATION",
            "IsolsPerMillion" = "POP_BACT_ANTI_ISOLSPERMILLION",
            "Bins8q" = "POP_BACT_ANTI_BINS8Q", "legend" = "VALUE_COMMENTS"
        ) |>
        dplyr::mutate(var = legend, bin = Bins8q)

    return(xm_processed_data)
}


xm_process_global_coverage_pathogen_antibiotic_table <- function(data, region) {
    region_mapping <- g_region_mapping |>
        mutate(GEO_CODE_M49 = as.integer(GEO_CODE_M49))

    # Join with the region mapping data by m49
    data <- left_join(data, region_mapping, by = c("m49" = "GEO_CODE_M49"))

    # If region is not All ('001') then filter to keep only records where GROUP_CODE == region
    if (region != g_globalRegionVal) {
        data <- data |>
            dplyr::filter(GROUP_CODE == region)
    }

    # select important data to show on the table, order matters
    data <- data |>
        dplyr::select(
            CountryTerritoryArea = GEO_NAME_SHORT, BCIsPerMillion,
            TotalPathogenIsolates,
            IsolsPerMillion,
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


# data retrieval utility functions ------------------------------------------------------------


xm_get_global_coverage_pathogen_antibiotic_choices <- function(year, infsys) {
    ind_grp <- "AMR_POPULATION_BACT_ANTI"

    # columns to retrieve from the relay table
    columns <- c("DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    year_filter <- sprintf("DIM_TIME in ('%s')", paste(year, collapse = "','"))

    filter <- paste(ind_grp_filter, infsys_filter, year_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(
        filters = filter, columns = columns,
        format = "csv"
    )

    # url <- "https://xmart-api-public-uat.who.int/GLASS/RELAY_GLASS_AMR?&$apply=filter=IND_GRP_CODE%20in%20(%27AMR_RESISTANCE_ANTIBIOTIC_TIME%27)/groupby((DIM_MEMBER_1_CODE,DIM_MEMBER_2_CODE,DIM_MEMBER_3_CODE))/$format=csv"

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url) |>
        dplyr::select(
            "InfSys" = DIM_MEMBER_1_CODE,
            "Pathogen" = DIM_MEMBER_2_CODE,
            "Antibiotic" = DIM_MEMBER_3_CODE
        ) |>
        dplyr::distinct()

    return(xm_data)
}


xm_get_global_coverage_pathogen_antibiotic_report_choices <- function(years, infsys) {
    ind_grp <- "AMR_POPULATION_BACT_ANTI"

    # columns to retrieve from the relay table
    columns <- c("DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    year_filter <- sprintf("DIM_TIME in ('%s')", paste(years, collapse = "','"))

    filter <- paste(ind_grp_filter, infsys_filter, year_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(
        filters = filter, columns = columns,
        format = "csv"
    )

    # Get the data from the API
    choices <- xm_retrieve_data_from_URL(url) |>
        dplyr::select(
            "InfSys" = DIM_MEMBER_1_CODE,
            "Pathogen" = DIM_MEMBER_2_CODE,
            "Antibiotic" = DIM_MEMBER_3_CODE
        ) |>
        dplyr::distinct()

    return(choices)
}


xm_get_global_coverage_pathogen_antibiotic_report_data <- function(year, infsys) {
    ind_grp <- "AMR_POPULATION_BACT_ANTI"

    # columns to retrieve from the relay table
    columns <- c(
        "DIM_GEO_CODE_ISO3", "DIM_GEO_CODE_M49",
        "DIM_MEMBER_1_CODE", "DIM_MEMBER_2_CODE", "DIM_MEMBER_3_CODE",
        "IND_CODE", "VALUE_NUMERIC", "VALUE_COMMENTS"
    )

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    infsys_filter <- sprintf("DIM_MEMBER_1_CODE eq '%s'", infsys)
    region_filter <- "DIM_GEO_CODE_TYPE ne 'WHOREGION'"
    year_filter <- sprintf("DIM_TIME eq '%s'", year)

    filter <- paste(ind_grp_filter, infsys_filter, region_filter, year_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}


xm_get_global_coverage_pathogen_antibiotic_report_legend <- function() {
    ind_grp <- "AMR_POPULATION_BACT_ANTI"

    # columns to retrieve from the relay table
    columns <- c("DIM_GEO_CODE_ISO3", "IND_CODE", "VALUE_NUMERIC", "VALUE_COMMENTS")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    ind_code_filter <- "IND_CODE eq 'POP_BACT_ANTI_BINS8Q'"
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

# get who map
create_global_coverage_pathogen_antibiotic_map <- function(data) {
    mapColours <- g_amr_whoColours[sort(unique(data$bin))]
    map <- whomap(data,
        colours = mapColours, water.col = "transparent", na.col = "white",
        legend.pos = "none",
        line.width = 0.5
    )

    return(map)
}

# template for table header on gc pathogen antibiotic table
get_global_coverage_pathogen_antibiotic_table_sketch <- function(pathogenName, antibioticGroup) {
    # formatting pathogen name
    if (antibioticGroup == "Third-generation cephalosporins") {
        antibioticGroup <- "3GCs"
    }

    pathogenName <- setPathogenNameItalic(pathogenName)

    # create template
    sketch <- htmltools::withTags(table(
        thead(
            tr(
                th(class = "table-header", width = "15%", tags$div("Country")),
                th(class = "table-header", HTML(sprintf("<div>Total %s BCIs<br>per million population</div>", pathogenName))),
                th(class = "table-header", HTML(sprintf("Absolute number of<br>%s BCIs", pathogenName))),
                th(class = "table-header", HTML(sprintf("Total %s BCIs with<br>AST (%s) per million population", pathogenName, antibioticGroup))),
                th(class = "table-header", HTML(sprintf("Absolute number of<br>%s<br>BCIs with AST (%s)", pathogenName, antibioticGroup))),
                th(class = "table-header", HTML(sprintf("%% of %s<br>BCIs with AST", pathogenName)))
            )
        )
    ))
}
