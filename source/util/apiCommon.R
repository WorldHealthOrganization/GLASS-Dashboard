# API retrieval dependencies ----------------------------------------------

library(httr)
library(jsonlite)


# API retrieval functions -------------------------------------------------

#' @title xm_fetch
#'
#' @description Helper function to construct URL and fetch data from XMART API in one step.
#'
#' @param mart_code Character string - which mart should this query refer to. Default is "DATA_" based on DDI guidance
#' @param table Character string - which table should this query refer to. Default is emptyto allow for quickly checking mart metadata where needed.
#' @param filters Optional Character string - which filters should be applied to the query. Default is NA.
#' @param columns Optional Character string - which columns should be returned in the query. Default is NA.
#' @param format Optional Character string - which format should the query return. Default is NA. Options include csv, json, xml.
#'
#' @return The data frame returned from the XMART API query

xm_fetch <- function(
    ver = "uat",
    mart_code,
    table = "",
    filters = NA,
    columns = NA,
    format = NA
) {
    query_url <- XMART_REMOTE_URL(
        ver,
        mart_code,
        table,
        filters,
        columns,
        format
    )
    data <- xm_retrieve_data_from_URL(query_url)

    return(data)
}


#' @title XMART_REMOTE_URL
#'
#' @description Utility function to construct a URl for querying the XMART API end points.
#' Observations:
#' * format needs to be on the end of the query URL
#' * format should be after the object_code in URL with ?$format=XXX
#' * if the format is JSON (default), do not specify format=json, this will cause a 400 / 500 error code
#'
#' @param ver Character string - which XMART API version should this refer to. One of 'uat' or 'prod'
#' @param mart_code Character string - which mart should this query refer to.
#' For Production XMART API, mart_code should be DATA_. For UAT, this should be "GLASS"
#' @param table Character string - which table should this query refer to. Default is "RELAY_GLASS_AMR" based on DDI guidance
#' @param filters Optional Character string - which filters should be applied to the query. Default is NA.
#' Note that filters need to be constructed using OData API documentation (see https://extranet.who.int/xmart4/docs/xmart_api/use_API.html).
#' Encoding filters will be handled in the function.
#' @param query_param Optional Character string - which query parameters should be applied to the query. Default is NA. Options include count, metadata
#' @param format Optional Character string - which format should the query return. Default is NA. Options include csv, json, xml.
#' Note that if requesting a JSON return format, use "" instead as this is the XMART default, so format=json is not required.
#'
#' @return The formatted and encoded XMART query URL, to be used in xm_retrieve_data_from_URL function

XMART_REMOTE_URL <- function(
    ver = "prod",
    mart_code = "DATA_",
    table = "RELAY_GLASS_AMR",
    filters = NA,
    columns = NA,
    query_param = NA,
    format = NA
) {
    base_url <- case_when(
        ver == "uat" ~ "https://xmart-api-public-uat.who.int/",
        ver == "prod" ~ "https://xmart-api-public.who.int/",
        TRUE ~ "https://xmart-api-public-uat.who.int/"
    )

    # if the mart code doesn't end with a slash, add it to ensure a valid URL
    if (!endsWith(mart_code, suffix = "/")) {
        mart_code <- paste0(mart_code, "/")
    }

    # if we have a format, query_param or filters specified, then set the parameters_frag to ? and combine these together
    if (
        !is.null(query_param) ||
            !is.null(filters) ||
            !is.null(columns) ||
            format != ""
    ) {
        parameters_frag <- "?"

        if (all(!is.na(columns))) {
            # if columns is not a vector already, use paste with sep = "," to create a comma separated string
            if (length(columns) > 1) {
                columns <- paste(columns, collapse = ",")
            }
            columns <- paste0("$select=", columns)
        } else {
            columns <- NA
        }

        if (!is.na(filters)) {
            filters <- paste0("$filter=", filters)

            # encode the filter URL fragment to correct spaces and single quotes
            # need to do this manually, as the urlEncode function is a bit over eager
            filters <- gsub(" ", "%20", filters)
            filters <- gsub("'", "%27", filters)
        }

        if (!is.na(format)) {
            # verify that the format is one of csv, json, xml
            if (!format %in% c("", "csv", "json", "xml")) {
                stop(
                    "Error: format must be unspecified \"\" or one of csv, json, xml"
                )
            }

            if (format != "") {
                format <- paste0("$format=", format)
            } else {
                format <- NA
            }
        }

        # combine the filters, query_param and format together
        parameters_frag <- paste(
            parameters_frag,
            filters,
            columns,
            query_param,
            format,
            sep = "&"
        )
        # strip out any NA values that have been included in the parameters fragment
        parameters_frag <- gsub("NA&", "", parameters_frag)
        # edge case for format (the last value) being NA
        parameters_frag <- gsub("&NA$", "", parameters_frag)
    } else {
        parameters_frag <- ""
    }
    # construct the final query
    query_url <- paste0(base_url, mart_code, table, parameters_frag)

    return(query_url)
}


#' @title xm_retrieve_data_from_URL
#'
#' @description Utility function to retrieve data from a URL, based on the format of the data requested.
#'
#' @param url Character string - the URL to query for data. This should be generated by XMART_REMOTE_URL function.
#' @param extract_table Logical - should the data be extracted from the value field in the JSON response. Default is TRUE.
#'
#' @return The data frame returned from the XMART API query

xm_retrieve_data_from_URL <- function(url, extract_table = TRUE) {
    response <- httr::GET(url)

    if (response$status_code == 200) {
        content <- httr::content(response, as = "text")

        # if the response URL ends in $format=csv, then parse the data using read.csv
        if (grepl("\\$format=csv", url)) {
            data <- read.csv(text = content)
        } else if (grepl("\\$format=xml", url)) {
            stop(
                "XML format is not supported yet. Please use either JSON or CSV format for query."
            )
        } else {
            data <- jsonlite::fromJSON(content)
        }

        # for JSON format, check if we need to extract the data frame further
        if (extract_table && !is.null(data$value)) {
            data <- data$value
        }

        return(data)
    } else {
        stop("Error: ", response$status_code)
    }
}


# get required XMART reference data -----------------------------------------------------------

#' @title xm_get_region_mapping
#'
#' @description For utility / testing purposes, get a data frame of all available regions and their mappings
#' Some manual fixes have been included for Hong Kong and Kosovo, as these were not included in the original data
#'
#' @return The data frame of all available regions and their mappings

xm_get_region_mapping <- function() {
    regions <- xm_fetch(
        ver = "prod",
        mart_code = "REFMART",
        table = "REF_GROUPS_FULL",
        filter = "GROUP_TYPE_CODE in ('WHO_REGION')",
        columns = c(
            "GROUP_CODE",
            "GROUP_NAME",
            "GEO_CODE_M49",
            "GEO_NAME_SHORT"
        )
    )

    # Manually join Hong Kong
    regions <- rbind(
        regions,
        data.frame(
            GEO_CODE_M49 = 344,
            GROUP_CODE = 958,
            GEO_NAME_SHORT = "China, Hong Kong SAR",
            GROUP_NAME = "Western Pacific"
        )
    )

    # Manually join Kosovo
    regions <- rbind(
        regions,
        data.frame(
            GEO_CODE_M49 = 412,
            GROUP_CODE = 956,
            GEO_NAME_SHORT = "Kosovo",
            GROUP_NAME = "Europe"
        )
    )

    return(regions)
}


# Other test functions ----------------------------------------------------

#' @title xm_get_available_tables
#'
#' @description  For utility / testing purposes, get a data frame of all available tables under the provided mart code
#'
#' @param mart_code Character string - which mart should this query refer to. Default is "GLASS", as this is the mart we should most often be using
#'
#' @return The data frame of all available tables under the mart code

xm_get_available_tables <- function(mart_code = "GLASS") {
    glass_URL <- XMART_REMOTE_URL(mart_code)
    tables_metadata <- xm_retrieve_data_from_URL(
        glass_URL,
        extract_table = TRUE
    )

    return(tables_metadata)
}


#' @title xm_get_all_AMR_data
#'
#' @description For utility / testing purposes, get a data frame of all available tables under the GLASS mart code
#' using this to check if any new data has been uploaded to relay table
#'
#' @return The data frame of all available data under the GLASS/RELAY_GLASS_AMR table

xm_get_all_AMR_data <- function() {
    test_url <- XMART_REMOTE_URL(
        "uat",
        "GLASS",
        "RELAY_GLASS_AMR",
        format = "csv"
    )

    test_data <- xm_retrieve_data_from_URL(test_url)
}


#' @title xm_get_all_AMR_groups
#'
#' @description For utility / testing purposes, get a data frame of all available IND_GRP_CODEs under the GLASS/RELAY_GLASS_AMR table
#'
#' @return The data frame of all available IND_GRP_CODEs under the GLASS/RELAY_GLASS

xm_get_all_AMR_groups <- function() {
    test_url <- XMART_REMOTE_URL(
        "uat",
        "GLASS",
        "RELAY_GLASS_AMR",
        columns = "IND_GRP_CODE",
        format = "csv"
    )

    test_data <- xm_retrieve_data_from_URL(test_url) |>
        distinct(IND_GRP_CODE)

    return(test_data)
}


#' @title xm_get_all_codes_by_group
#'
#' @description For utility / testing purposes, get a data frame of all available IND_CODEs for a specific group code
#'
#' @param group_code Character string - which group code should this query refer to.
#'
#' @return The data frame of all available IND_CODEs for the specified group code

xm_get_all_codes_by_group <- function(group_code) {
    group_filter <- sprintf("IND_GRP_CODE eq '%s'", group_code)

    test_url <- XMART_REMOTE_URL(
        "uat",
        "GLASS",
        "RELAY_GLASS_AMR",
        filters = group_filter,
        columns = "IND_CODE",
        format = "csv"
    )

    test_data <- xm_retrieve_data_from_URL(test_url) |>
        distinct(IND_CODE)

    return(test_data)
}


#' @title xm_get_group_data
#'
#' @description For utility / testing purposes, get a data frame of all available data under the GLASS/RELAY_GLASS
#' table for a specific group code
#'
#' @param ind_grp Character string - which group code should this query refer to.
#' @param all_cols Logical - should all columns be returned in the query. Default is FALSE.
#'
#' @return The data frame of all available data under the GLASS/RELAY_GLASS_AMR table for the specified group code

xm_get_group_data <- function(ind_grp, all_cols = FALSE) {
    # columns to retrieve from the relay table
    columns <- c(
        "DIM_GEO_CODE_M49",
        "DIM_MEMBER_1_CODE",
        "DIM_MEMBER_2_CODE",
        "DIM_MEMBER_3_CODE",
        "IND_CODE",
        "VALUE_NUMERIC",
        "VALUE_LABEL"
    )

    if (all_cols) {
        columns <- NA
    }

    # filter values
    ind_grp_filter <- sprintf(
        "IND_GRP_CODE in ('%s')",
        paste(ind_grp, collapse = "','")
    )

    # construct the API query URL
    url <- XMART_REMOTE_URL(
        filters = ind_grp_filter,
        columns = columns,
        format = "csv"
    )

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}
