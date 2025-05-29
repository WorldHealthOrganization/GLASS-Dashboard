source("source/util/utils.R")
source("source/pages/AMU/AMU_figs/AMU_footnotes.R")

blankFN <- data.frame(fn = c(""), fn_l = c(""), fnText = c(""))
blankFNC <- data.frame(COUNTRY = c(""), fn_l = c(""))

append_uk_footnote <- function(footnote) {
    footnote %>%
        add_row(
            fnText = "The United Kingdom: United Kingdom of Great Britain and Northern Ireland",
            fn_l = ""
        )
}

handle_img_uk_footnote_adjust <- function(footnote, includes_uk) {
    if (includes_uk) {
        footnote <- append_uk_footnote(footnote)
    }

    return(footnote)
}

handle_img_uk_footnote_adjust_ts <- function(footnote, input_cta_select) {
    if ("GBR" %in% input_cta_select) {
        footnote <- append_uk_footnote(footnote)
    }

    return(footnote)
}

fn_plot_html <- function(fn) {
    HTML(paste0(
        "<hr>",
        getFootnoteAnnotations(fn)
    ))
}

amc_data_dl_helper <- function(con, dat, input = NULL, footnote_text = NULL, extraFN = FALSE, filters_override = NULL, isTimeSeries = FALSE) {
    # Footnote and filters
    if (is.null(footnote_text)) {
        dat_fn <- NULL
    } else if (isTimeSeries) {
        dat_fn <- footnote_text %>%
            select(YEAR, "footnote" = fn_l, "note" = text_fn)
    } else {
        if ("text_fn" %in% colnames(footnote_text)) {
            dat_fn <- footnote_text %>%
                select("footnote" = fn_l, "note" = text_fn)
        } else {
            dat_fn <- footnote_text %>%
                select("footnote" = fn_l, "note" = fnText)
        }
        

        if (extraFN) {
            dat_fn <- dat_fn %>%
                add_row(footnote = "NR", note = "Not reported")
        }
    }

    filters <- list()
    if (!is.null(filters_override)) {
        filters <- filters_override
    } else if (!is.null(input)) {
        # compact will discard null values
        filters <- purrr::compact(list(
            "Year" = input$year_select,
            "Region" = input$region_select,
            "Income" = input$income_select,
            "ATC4 Class" = input$atc4_select
        ))
    }
    filters[["ATC/DDD index version"]] <- 2023

    # Use general dl helper
    data_dl_helper(con, dat, filters = filters, fn_df = dat_fn, isTimeSeries = isTimeSeries)
}

generateFilterBar <- function(ns, primary_filters = c("year", "region", "income"), 
                              has_switch = TRUE, sort_options = NULL, additional_filter = NULL, additional_filter_first = FALSE) {
  return(
        tagList(div(
            class = "filters-bar-inverted",
            if (!is.null(additional_filter)) {
                class <- ifelse(additional_filter_first, "", "order-2")
                div(
                  class = class,
                  additional_filter
                )
            },
            if ("year" %in% primary_filters) {
                selectInput(
                    ns("year_select"), "Year",
                    c(filter_years)
                )
            },
            if ("region" %in% primary_filters) {
                selectInput(
                    ns("region_select"), "WHO Region",
                    c("All", amu_filter_regions)
                )
            },
            if ("income" %in% primary_filters) {
                selectInput(
                    ns("income_select"), "Income Level",
                    c("All", filter_income)
                )
            },
            if (has_switch) {
                div(
                    class = "amu-relative-did-switch",
                    span(class = "switch-text on-label", "Relative use (%)"),
                    materialSwitch(ns("display_switch")),
                    span(class = "switch-text off-label", "DID")
                )
            },
            if (!is.null(sort_options)) {
                selectInput(
                    ns("sort_select"), "Sort",
                    sort_options
                )
            }
        ))
    )
}

amu_plot_subcontrols <- function(ns, with_download_controls = TRUE, with_switch = TRUE, sort_options = NULL) {
    subcontrols <- tagList(
        if (with_download_controls) {
            div(
                downloadLink(
                    ns("plot_amu_dl_img"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download image")
                    )
                ),
                downloadLink(
                    ns("plot_amu_dl_data"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download data")
                    )
                )
            )
        },
        if (with_switch) {
            div(
                class = "amu-relative-did-switch",
                span(class = "switch-text on-label", "Relative use (%)"),
                materialSwitch(ns("use_did")),
                span(class = "switch-text off-label", "DID")
            )
        },
        if (!is.null(sort_options)) {
            selectInput(
                ns("sort_select"), "Sort",
                sort_options
            )
        }
    )

    return(subcontrols)

}


generateTimeSeriesFilterBar <- function(ns, filterSelect) {
    return(
        tagList(div(
            class = "filters-bar-inverted", style = "margin-bottom: 40px;",
            filterSelect,
            div(
                class = "amu-relative-did-switch",
                span(class = "switch-text on-label", "Relative use (%)"),
                materialSwitch(ns("ts_display_switch")),
                span(class = "switch-text off-label", "DID")
            )
        ))
    )
}

amu_filter_reactive_values <- function(input, additional_filters = c(), data_filtered = NULL) {
    inputsReady <- reactive({
        (
            !is.na(input$year_select) &
                !is.na(input$region_select) &
                !is.na(input$income_select) &
                all(lapply(additional_filters, is.na) == FALSE)
        )
    })

    if (is.null(data_filtered)) {
        data_filtered <- reactive({
            # AMC data filtered by year
            data_AMU %>% filter(YEAR == input$year_select)
        })
    }

    DS <- reactive({
        # Create the list of countries-year for the report
        data_filtered() %>%
            arrange(desc(YEAR)) %>%
            group_by(COUNTRY) %>%
            dplyr::summarize(YEAR = first(YEAR))
    })

    country_filtered <- reactive({
        # Country data filtered to selected country
        EI_Countrydta %>%
            filter((input$region_select == "All" | WHORegionName == input$region_select) &
                (input$income_select == "All" | IncomeWorldBankJune2023 == input$income_select))
    })

    isData <- reactive({
        # Stores if there is any data for the filtered year, region
        nrow <- data_filtered() %>%
            left_join(country_filtered(), by = c("COUNTRY" = "Iso3")) %>%
            filter(!is.na(CountryTerritoryArea)) %>%
            nrow()
        (nrow != 0)
    })

    fn_data <- reactive({
        req(length(input$year_select) != 0)
        # Footnote
        footnote_data_for_plot(data_filtered(), country_filtered())
    })

    fn_text <- reactive({
        # No footnote case
        if (nrow(fn_data()) == 0) {
            return(blankFN)
        }

        get_footnote_text(fn_data())
    })

    fn_titles <- reactive({
        # No footnote case
        if (nrow(fn_data()) == 0) {
            return(blankFNC)
        }

        get_footnote_titles(fn_data(), fn_text())
    })

    # TODO: Possibly use a library to support destructuring
    return(
        list(
            inputsReady = inputsReady,
            data_filtered = data_filtered,
            DS = DS,
            country_filtered = country_filtered,
            isData = isData,
            fn_data = fn_data,
            fn_text = fn_text,
            fn_titles = fn_titles
        )
    )
}

append_hover_text_to_data <- function(df, column_name, without_PROP = FALSE) {
    df %>%
        mutate(hovertext = getHoverTemplate(
            CountryTerritoryArea,
            if (without_PROP) {
                paste0(trimws(!!sym(column_name)), ": ", format(round(DID, 2), nsmall = 2), " DDD/1000 inh./day")
            } else {
                paste0(
                    trimws(!!sym(column_name)), ": ", format(round(PROP, 2), nsmall = 2), "% of antibiotics use<br>",
                    "(", format(round(DID, 2), nsmall = 2), " DDD/1000 inh./day)"
                )
            }
        ))
}
