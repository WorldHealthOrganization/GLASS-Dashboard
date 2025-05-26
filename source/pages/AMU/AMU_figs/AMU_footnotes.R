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

#' Get the footnotes that are relevant to the data in the plot
#' @return tibble, 4 columns:
#'   COUNTRY --- (ISO code),
#'   fn -------- (string of footnote ids, comma separated if multiple)
#'   fn_split -- (character vector of footnote ids)
footnote_data_for_plot <- function(dat, country_dat) {
    summary_dat <- amu_summary

    # generate footnote table
    data <- dat %>%
        left_join(summary_dat, by = c("COUNTRY", "YEAR")) %>%
        select(COUNTRY, YEAR, "fn" = footnotes_2024) %>%
        filter(!is.na(fn)) %>%
        inner_join(country_dat, by = c("COUNTRY" = "Iso3")) %>%
        select(CountryTerritoryArea, WHORegionName, COUNTRY, YEAR, fn) %>%
        distinct() %>%
        mutate(fn_split = strsplit(fn, split = ", ")) %>%
        arrange(CountryTerritoryArea) %>%
        select(COUNTRY, fn, fn_split)

    return(data)
}

#' Get the footnotes that are relevant to the data in the plot
#' Similar to footnote_data_for_plot(), but called on data that has already been sorted
#' @return tibble, 4 columns:
#'   COUNTRY --- (ISO code),
#'   YEAR,
#'   fn -------- (string of footnote ids, comma separated if multiple)
#'   fn_split -- (character vector of footnote ids)
footnote_data_for_plot_by_year <- function(filtered_data) {
    summary_dat <- amu_summary

    # generate footnote table
    data <- filtered_data %>%
        left_join(summary_dat, by = c("COUNTRY", "YEAR")) %>%
        select(COUNTRY, YEAR, "fn" = footnotes_2024) %>%
        filter(fn != "") %>%
        distinct() %>%
        mutate(fn_split = strsplit(fn, split = ", ")) %>%
        select(COUNTRY, YEAR, fn, fn_split)

    return(data)
}

#' Creates the footnote text that is displayed below the plot
#' @return tibble, 5 columns:
#'   fn_split -- (character vector of footnote ids)
#'   fn -------- (string of footnote ids, comma separated if multiple)
#'   text_fn --- (footnote text associated with foonote id),
#'   fn_l ------ (Generated letter for the footnote),
#'   fnText ---- (HTML of footnote as it appears on plot, e.g. <sup>d</sup>Only consumption in the community reported)
get_footnote_text <- function(footnote_dat, group_years = FALSE, onlyAntibiotic = TRUE, exclude_footnotes = c("fn_l")) {
    fn_columns <- if (group_years) c("fn_split", "YEAR") else c("fn_split")
    fn_list <- footnote_dat %>%
        select(fn_columns) %>%
        unnest(fn_split) %>%
        mutate(fn = trimws(fn_split)) %>%
        distinct()

    all_footnotes <- amu_footnotes
    antimicrobialFootnotes <- c("fn_a", "fn_b", "fn_c", "fn_d", "fn_e", "fn_f", "fn_g", "fn_k")
    if (onlyAntibiotic) {
        exclude_footnotes <- append(
            exclude_footnotes,
            all_footnotes$Footnotes[!(all_footnotes$Footnotes %in% antimicrobialFootnotes)]
        )
        all_footnotes$text_fn <- sapply(all_footnotes$text_fn, str_replace, "^For antibiotics: o", "O")
    }

    if (length(exclude_footnotes) >= 1) {
        fn_list <- filter(fn_list, !(fn %in% exclude_footnotes))
    }

    data <- fn_list %>%
        left_join(all_footnotes, by = c("fn" = "Footnotes")) %>%
        mutate(fn_l = letters[1:n()]) %>%
        mutate(fnText = paste0("<sup>", fn_l, "</sup>", text_fn))

    return(data)
}

#' Assign filtered footnote letters to corresponding countries
#' @return tibble, 5 columns:
#'   COUNTRY --- (ISO code),
#'   YEAR,
#'   fn -------- (string of footnote ids, comma separated if multiple)
#'   fn_split -- (character vector of footnote ids)
#'   fn_l ------ (Generated letter for the footnote),
get_footnote_titles <- function(footnote_dat, footnote_text, group_years = FALSE) {
    # Map countrys to footnotes
    dat <- footnote_dat

    fn_get_l <- function(index) {
        fn_id <- dat$fn_split[[index]]
        year <- dat$YEAR[[index]]

        (footnote_text %>%
            {
                if (group_years) {
                    filter(., YEAR == year & fn %in% c(fn_id))
                } else {
                    filter(., fn %in% c(fn_id))
                }
            })$fn_l %>%
            paste(sep = "", collapse = ",")
    }

    dat$fn_l <- as.character(sapply(seq_along(dat$fn_split), fn_get_l))

    return(dat)
}


#' Wrapper that runs all footnote functions
get_footnote_info <- function(filtered_data, group_years = FALSE, onlyAntibiotic = TRUE, exclude_footnotes = c("fn_l")) {
    footnote_data <- footnote_data_for_plot_by_year(filtered_data)
    footnote_text <- get_footnote_text(footnote_data, group_years = group_years, onlyAntibiotic = onlyAntibiotic, exclude_footnotes = exclude_footnotes)
    footnote_titles <- get_footnote_titles(footnote_data, footnote_text, group_years = group_years)

    return(
        list(
            footnote_text = footnote_text,
            footnote_titles = footnote_titles
        )
    )
}
