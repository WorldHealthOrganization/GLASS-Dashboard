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


#' @title xm_get_enrollment_map_data
#'
#' @description Retrieve AMR / AMU enrollment data from the XMART relay table for the specified year
#'
#' @param year Optional. Cut-off year for the data retrieval. Default is NULL.
#' If provided, only data up to / including this year will be retrieved.
#'
#' @return A data frame containing the retrieved data


xm_get_enrollment_map_data <- function(year = NULL) {
    # columns to retrieve from the relay table
    columns <- c("IND_CODE", "DIM_GEO_CODE_ISO3", "DIM_TIME", "VALUE_NUMERIC", "VALUE_LABEL")

    ind_grp <- "AMR_ENROLLED"

    # filter values
    filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "%27,%27"))
    if (!is.null(year)) {
        year_range <- 2016:year
        year_filter <- sprintf(" and DIM_TIME in ('%s')", paste(year_range, collapse = "%27,%27"))

        filter <- paste0(filter, year_filter)
    }

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    data <- xm_retrieve_data_from_URL(url)

    return(data)
}


#' @title xm_process_enrollment_map_data
#'
#' @description Process the data retrieved from the XMART relay table for the enrollment map
#'
#' @param data The data frame containing the retrieved data from xm_get_enrollment_map_data
#'
#' @return A data frame containing the processed data ready to use in generate_enrollment_map function

xm_process_enrollment_map_data <- function(data) {
    # If we have no available data for that year, we cannot generate the map image
    # We stop for this instead of returning an empty data frame, as this output is pre-processed
    stopifnot("No data available for the selected year." = nrow(data) > 0)

    processed_data <- data |>
        as.data.table() |>
        dplyr::mutate(across(c("VALUE_NUMERIC", "VALUE_LABEL"), as.character)) |>
        dplyr::mutate(VALUE = dplyr::coalesce(VALUE_NUMERIC, VALUE_LABEL)) |>
        data.table::dcast(DIM_GEO_CODE_ISO3 ~ IND_CODE, value.var = "VALUE") |>
        dplyr::select(
            DIM_GEO_CODE_ISO3,
            ENROLLEDAMR, ENROLLMENTYEARAMR,
            ENROLLEDAMC, ENROLLMENTYEARAMC
        ) |>
        dplyr::mutate(across(c("ENROLLMENTYEARAMR", "ENROLLMENTYEARAMC"), ~ dplyr::na_if(., "")))

    return(processed_data)
}



# ---------------------------------------------------------------------------------------------


#' @title generate_enrollment_map
#' @description This function generates a map of countries, territories, and areas (CTAs) that were enrolled in GLASS by the end of a specified year. The map shows the enrollment status of each CTA in GLASS-AMR and GLASS-AMU. The map is coloured according to the enrollment status of each CTA.
#'
#' @param selectedYear Character string - the year for which the enrollment status should be displayed. Default is "2022".
#' @param save_img Logical - should the generated map be saved as an SVG file? Default is TRUE.
#' @param hidef Logical - should the map be generated in high definition? Default is FALSE. Included for testing purposes.
#'
#' @return A ggplot object containing the map of CTAs enrolled in GLASS-AMR and/or GLASS-AMU by the end of the specified year.

generate_enrollment_map <- function(selectedYear = "2023", save_img = TRUE, hidef = FALSE) {
    countryData <- xm_get_enrollment_map_data(selectedYear) |>
        xm_process_enrollment_map_data()

    # Initialize the final map object
    finalmap <- list()

    # Define the colours for the map in order so that the whomap function consumes them correctly
    # Note: this seems to have changed since the 2023 release
    WhoColours <- c("#9900CC", "#3399FF", "#FF9900")
    ALLCategories <- c("Enrolled in GLASS-AMU", "Enrolled in GLASS-AMR", "Enrolled in GLASS-AMR and GLASS-AMU")

    subMap <- countryData %>%
        mutate(EnAMR = (!is.na(ENROLLEDAMR) & ENROLLEDAMR == "Y" & ENROLLMENTYEARAMR <= selectedYear)) %>%
        mutate(EnAMC = (!is.na(ENROLLEDAMC) & ENROLLEDAMC == "Y" & ENROLLMENTYEARAMC <= selectedYear))

    # Map the enrollment in AMR and AMU to the available categories.
    subMap$var <- case_when(
        subMap$EnAMR & subMap$EnAMC ~ ALLCategories[3],
        subMap$EnAMR & !subMap$EnAMC ~ ALLCategories[2],
        !subMap$EnAMR & subMap$EnAMC ~ ALLCategories[1],
        !subMap$EnAMR & !subMap$EnAMC ~ NA
    )

    # keep only the columns that we need to generate the whomap and rename them
    subMap <- data.frame(iso3 = subMap$DIM_GEO_CODE_ISO3, var = subMap$var)

    # generate the whomap. Note that we are not using the legend, as we will generate it separately
    finalmap <- whomap(subMap,
        colours = WhoColours,
        legend.pos = "none",
        water.col = "white",
        na.col = "white",
        line.width = 0.5,
        hidef = hidef
    )

    # if the www/data/AMR directory does not exist, create it
    if (!dir.exists("www/data/AMR")) {
        dir.create("www/data/AMR")
    }

    filename <- sprintf("www/data/AMR/enrollment_map_%s.svg", selectedYear)

    ggsave(filename,
        device = "svg", plot = finalmap,
        height = 6, width = 10
    )

    message(sprintf("Created home page map for %s, saved to %s...", selectedYear, filename))


    return(finalmap)
}
