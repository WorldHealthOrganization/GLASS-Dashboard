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


# Static values -----------------------------------------------------------


# default sizes
MAP_WIDTH <- 3 # in in
MAP_HEIGHT <- 1.8
CIRCLE_WIDTH <- 360 # in pix
CIRCLE_HEIGHT <- 360
PLOT_WIDTH_BASE <- 700 # in pixels
WIN_WIDTH <- 2000 # width param for plots that require window$width (uses 2000 to assure width is large enough)


# Util functions ----------------------------------------------------------


amr_pdf_combine_lists <- function(input_list) {
    # Merges list of lists into single list (needed to get around accidentally merging plotly items together)
    return_list <- list()
    if (length(input_list) > 0) {
        for (i in 1:length(input_list)) {
            return_list <- append(return_list, input_list[[i]])
        }
    }
    return_list
}


gen_image_url <- function(fig, width = PLOT_WIDTH_BASE) {
    tryCatch(
        {
            width <- width * screenDims$devicePixelRatio # adjust width for device pixel ratio

            tmp_loc <- tempfile(fileext = ".png")
            tmp_html <- tempfile(fileext = ".html")

            # Use saveWidget to save the plotly object as a standalone html file
            tmp_widget <- htmlwidgets::saveWidget(
                widget = fig, file = tmp_html, selfcontained = TRUE,
                knitrOptions = list(fig.width = width)
            )

            # Replace backslashes with forward slashes in file path
            tmp_html <- gsub(pattern = "\\\\", replacement = "/", x = tmp_html)
            # Use webshot to save the HTML content to tmp_loc image
            webshot2::webshot(tmp_html, file = tmp_loc, delay = 0.5, zoom = 1, vwidth = width)

            # convert image into a base64 string
            img_url <- knitr::image_uri(tmp_loc)

            # clean up temp files
            unlink(tmp_loc)
            unlink(tmp_html)

            # clean up temp widget
            rm(tmp_widget)

            return(img_url)
        },
        error = function(e) {
            print(e)
            return(NULL)
        }
    )
}


# Subsection functions ----------------------------------------------------


# List of functions for handling main body of each section
amr_fig_subsection_functions <- list(
    # "GLASS-AMR implementation indicators"
    function(base_data, year_range, select_region, ...) {
        legendsElement <- base_data$implementation_ind()$legend
        data <- xm_get_implementation_ind_data(max(year_range), select_region)

        # Image generation helper function
        generate_circle_png <- function(data) {
            tmp_loc <- tempfile(fileext = ".png")
            png(filename = tmp_loc, width = CIRCLE_WIDTH, height = CIRCLE_HEIGHT)
            create_circular_graph(data, print = TRUE)
            dev.off()
            img_url <- knitr::image_uri(tmp_loc)
            unlink(tmp_loc)
            return(div(
                style = "overflow: hidden;",
                tags$img(style = "margin-top: -20px;", src = img_url)
            ))
        }

        # Format data for each circle
        ncc_data <- format_implementation_ind_data(
            data, "NCC_ESTABLISHED",
            c("Available", "In progress", "Not available", "No data")
        )

        nrl_data <- format_implementation_ind_data(
            data, "NRL_DESIGNATED",
            c("Available", "Not available", "No data")
        )

        eqa_nrl_data <- format_implementation_ind_data(
            data, "NRL_PARTICIPATE_EQA",
            c("Available", "Not available", "No data")
        )

        eqa_glass_labs_data <- format_implementation_ind_data(
            data, "EQA_GLASS_LABS",
            c("Available", "Not available", "No data")
        )

        asts_data <- format_implementation_ind_data(
            data, "AST_STANDARDS",
            c("Available", "Not available", "No data")
        )


        # Build section
        tagList(
            legendsElement,
            div(
                style = "display: flex; flex-direction: column;",
                div(
                    class = "eachRow",
                    div(
                        class = "eachCircle",
                        p("National Coordination Centre (NCC)", class = "circleTitle"),
                        generate_circle_png(ncc_data)
                    ),
                    div(
                        class = "eachCircle",
                        p("National Reference Laboratory (NRL)", class = "circleTitle"),
                        generate_circle_png(nrl_data)
                    )
                ),
                div(
                    class = "eachRow",
                    div(
                        class = "eachCircle",
                        p("External Quality Assurance (EQA) of NRL", class = "circleTitle"),
                        generate_circle_png(eqa_nrl_data)
                    ),
                    div(
                        class = "eachCircle",
                        p("EQA of all laboratories reporting AST to GLASS", class = "circleTitle"),
                        generate_circle_png(eqa_glass_labs_data)
                    )
                ),
                div(
                    class = "eachRow",
                    div(
                        class = "eachCircle",
                        p("International standards for AST", class = "circleTitle"),
                        generate_circle_png(asts_data)
                    )
                )
            ),
            div("Percentage of enrolled CTAs (%)", class = "circleBtmTitle")
        )
    },

    # "Numbers of CTAs reporting data to GLASS-AMR"
    function(base_data, year_range, select_region, ...) {
        # Legend
        legendsElement <- base_data$cta_reported()$legend

        # Get data for specified report region and generate chart
        data <- xm_get_cta_reported_data(select_region)
        fig <- amr_cta_reported_chart(data, select_region, windowWidth = WIN_WIDTH, print = TRUE, isPDF = TRUE)

        # convert plotly fig to image with webshot2
        img_url <- gen_image_url(fig)

        # Build section
        list(
            legendsElement,
            div(
                style = "overflow: hidden;",
                div(style = "margin-top: -15px;"),
                tags$img(style = "width: 100%;", src = img_url)
            )
        )
    },

    # "Testing coverage by infectious syndrome"
    function(base_data, year_range, select_region, syndromes, ...) {
        data <- xm_get_testing_coverage_infsys_data(region = select_region)

        region_data <- xm_process_testing_coverage_infsys_data(data, grouping = "region")
        country_data <- xm_process_testing_coverage_infsys_data(data, grouping = "country")

        # Build section
        list(
            testing_coverage_infsys_chart(region_data, country_data,
                select_region,
                yearRange = year_range,
                override_specimen = syndromes, print = TRUE, isPDF = TRUE,
                windowWidth = WIN_WIDTH
            ),
            div(style = "padding-bottom:15px;")
        )
    },

    # "Global maps of testing coverage by infectious syndrome"
    function(base_data, year_range, select_region, syndromes, ...) {
        # Get last 5 years
        max_year <- max(year_range)
        map_years <- c(max_year - 4, max_year - 2, max_year)

        # Build maps for each year (should be only one syndrome)
        # extract data first
        year_data <- lapply(map_years, function(year) {
            map_data <- xm_get_global_coverage_infsys_data(year) |>
                xm_process_global_coverage_infsys_data() |>
                xm_filter_global_coverage_infsys_data(syndromes)

            return(map_data)
        })

        maps <- lapply(seq_along(map_years), function(idx) {
            map_data <- year_data[[idx]]

            map <- create_global_coverage_infsys_map(map_data)

            tmp_loc <- tempfile(fileext = ".svg")
            ggsave(tmp_loc, map)
            img_url <- knitr::image_uri(tmp_loc)
            unlink(tmp_loc)

            content <- div(
                style = "display: flex; margin: 0 0 50px 0;",
                tags$strong(map_years[idx]),
                tags$img(style = "margin: -100px 0 -100px 80px; width:60%", src = img_url),
            )
            return(content)
        })

        # Build content
        content <- list(
            maps,
            div(
                tags$p(tags$strong("Note: "), "Data underlying these maps are available as part of the expanded content of the dashboard and can be downloaded separately.")
            ),
            div(
                style = "display: flex; margin-bottom: 100px;", class = "page-break",
                # Legends *should* be the same across years, so use latest year legend
                getWhoLegends(year_data[[length(map_years)]])
            )
        )

        names(content)[1] <- names(syndromes)

        return(content)
    },

    # "Testing coverage by infectious syndrome and bacterial pathogen"
    function(base_data, year_range, select_region, syndromes, ...) {
        data <- xm_get_testing_coverage_infsys_pathogen_data(infsys = syndromes, region = select_region)

        region_data <- xm_process_testing_coverage_infsys_pathogen_data(data, grouping = "region")
        country_data <- xm_process_testing_coverage_infsys_pathogen_data(data, grouping = "country")

        # Generate figure on filtered range
        content <- lapply(syndromes, function(syndrome) {
            testing_coverage_infsys_pathogen_chart(
                region_data = region_data,
                country_data = country_data,
                selected_region = selected_region,
                selected_syndrome = syndrome,
                yearRange = year_range,
                windowWidth = WIN_WIDTH, print = TRUE, isPDF = TRUE
            )
        })
        names(content) <- names(syndromes)
        content %>% append(list(div(style = "padding-bottom:15px", class = "page-break plotSecReducedPadding")))
    },

    # "Testing coverage by bacterial pathogen and antibiotics group"
    function(base_data, year_range, select_region, syndromes, ...) {
        # Generate figure on filtered range
        content <- lapply(syndromes, function(syndrome) {
            data <- xm_get_testing_coverage_infsys_pathogen_anti_data(infsys = syndromes, region = select_region)

            region_data <- xm_process_testing_coverage_infsys_pathogen_anti_data(data, grouping = "region")
            country_data <- xm_process_testing_coverage_infsys_pathogen_anti_data(data, grouping = "country")


            fig <- testing_coverage_infsys_pathogen_anti_chart(
                region_data = region_data,
                country_data = country_data,
                selectedRegion = select_region,
                selectedSyndrome = syndrome,
                yearRange = year_range,
                windowWidth = WIN_WIDTH, print = TRUE, isPDF = TRUE
            )

            # Splits into page breaks
            if (length(fig) > 0) {
                idxs <- 1:length(fig)
                pg_break_idx <- idxs[idxs %in% c(idxs, length(fig))]

                for (idx in 1:length(fig)) {
                    append_class <- sprintf(
                        "%s %s",
                        ifelse(idx != 1, "plotSecReducedPadding", ""),
                        ifelse(idx %in% pg_break_idx, "page-break", "")
                    )

                    fig[[idx]] <- fig[[idx]] %>%
                        tagAppendAttributes(class = append_class)
                }
            }

            fig
        })
        names(content) <- names(syndromes)
        content %>% append(list(div(style = "padding-bottom:15px")))
    },

    # "Global maps of testing coverage by bacterial pathogen and antibiotics group"
    function(base_data, year_range, select_region, syndromes, ...) {
        # Get last 5 years
        max_year <- max(year_range)
        map_years <- c(max_year - 4, max_year - 2, max_year)

        year_data <- lapply(map_years, function(year) {
            xm_get_global_coverage_pathogen_antibiotic_report_data(year, syndromes)
        })

        # Get drug / bug choices and shared legend for required maps
        choices <- xm_get_global_coverage_pathogen_antibiotic_report_choices(map_years, syndromes)
        legend <- base_data$global_coverage_pathogen_antibiotic()$legend

        # Get available pathogens from syndrome
        pathogens <- choices |>
            dplyr::pull(Pathogen) |>
            unique() |>
            sort()

        pathogen_list <- lapply(pathogens, function(pathogen) {
            # Get available antibiotics from pathogens
            antibiotics <- choices |>
                dplyr::filter(Pathogen == pathogen) |>
                dplyr::pull(Antibiotic) |>
                unique() |>
                sort()

            antibiotics_list <- lapply(antibiotics, function(antibiotic) {
                maps <- lapply(seq_along(map_years), function(idx) {
                    map_data <- year_data[[idx]] |>
                        # This is still using XMART col names as the processing requires filtering to already be completed
                        dplyr::filter(
                            DIM_MEMBER_2_CODE == pathogen,
                            DIM_MEMBER_3_CODE == antibiotic
                        ) |>
                        xm_process_global_coverage_pathogen_antibiotic_data()

                    # create map based on current data combination
                    map <- create_global_coverage_pathogen_antibiotic_map(map_data)

                    tmp_loc <- tempfile(fileext = ".svg")
                    ggsave(tmp_loc, map)
                    img_url <- knitr::image_uri(tmp_loc)
                    unlink(tmp_loc)

                    return(img_url)
                })

                return(maps)
            })

            # Reformat into grids of 2 cols where available for pathogen
            antibiotics_grids <- lapply(1:ceiling(length(antibiotics_list) / 2), function(idx) {
                index <- 2 * idx - 1 # for indexs: c(index, index + 1)

                isSingleCase <- (index >= length(antibiotics_list))

                # Handles content generation for both column and single column cases
                content <- list(
                    # antimicro map header text
                    div(
                        class = "sub",
                        style = "display: flex; justify-content: space-around; font-weight: bold; padding: 30px 0 10px 100px;",
                        span(antibiotics[[index]]),
                        if (!isSingleCase) {
                            span(antibiotics[[index + 1]])
                        }
                    ),
                    # year + map(s)
                    lapply(1:length(map_years), function(idx) {
                        div(
                            style = "display: flex; margin: 0 0 50px 0;",
                            tags$strong(map_years[idx]),
                            tags$img(
                                style = ifelse(isSingleCase,
                                    "width: 55%; margin: -100px 0 -100px 80px;",
                                    "width: 40%; margin: -50px 0 -50px 40px;"
                                ),
                                src = antibiotics_list[[index]][idx]
                            ),
                            if (!isSingleCase) {
                                tags$img(
                                    style = "margin: -50px 0 -50px 40px; width: 40%;",
                                    src = antibiotics_list[[index + 1]][idx]
                                )
                            }
                        )
                    }),
                    # footnote + legend
                    div(
                        tags$p(
                            tags$strong("Note: "),
                            "Data underlying these maps are available as part of the expanded content of the dashboard and can be downloaded separately."
                        )
                    ),
                    div(
                        style = "display: flex; margin-bottom: 100px;", class = "page-break",
                        legend
                    )
                )

                names(content)[1] <- div(class = "sub", "Bacterial pathogen: ", span(pathogen, style = "font-weight: normal;")) %>% paste0()

                return(content)
            })

            amr_pdf_combine_lists(antibiotics_grids)
        })

        amr_pdf_combine_lists(pathogen_list)
    },

    # "Resistance to antibacterials in selected calendar year"
    function(base_data, year_range, select_region, syndromes, resistance_boxplots_year_select, ...) {
        # Loop through selected syndromes (Should only be one - deprecated?)
        syndrome_list <- lapply(syndromes, function(syndrome) {
            # Get the available pathogen choices for current year, region, syndrome
            pathogen_choices <- xm_get_resistance_antibiotics_choices(
                resistance_boxplots_year_select,
                select_region, syndrome
            )

            # for each possible pathogen, retrieve the required data from XMART
            all_pathogen_data <- lapply(pathogen_choices, function(pathogen) {
                return(xm_get_resistance_antibiotics_year_data(
                    year = resistance_boxplots_year_select,
                    region = select_region, infsys = syndrome,
                    pathogen = pathogen
                ))
            })

            names(all_pathogen_data) <- pathogen_choices

            # Generate figs for each pathogen
            path_data_list <- lapply(pathogen_choices, function(pathogen) {
                # Extract current pathogen data and process out the required region / country data
                pathogen_data <- all_pathogen_data[[pathogen]]
                region_data <- pathogen_data |>
                    xm_process_resistance_antibiotics_year_data(grouping = "region")
                country_data <- pathogen_data |>
                    xm_process_resistance_antibiotics_year_data(grouping = "country")

                # Work-around to prevent issues with SDG
                sdg_pathogen_ab_mapping <- list(
                    "Escherichia coli" = c("Third generation cephalosporins resistance"),
                    "Staphylococcus aureus" = c("Methicillin resistance")
                )

                fig <- resistance_antibiotics_box_plots(
                    region_data = region_data, country_data,
                    sdg_pathogen_ab_mapping = sdg_pathogen_ab_mapping,
                    selectedRegion = select_region,
                    selectedSpecimen = syndrome,
                    selectedPathogen = pathogen,
                    print = TRUE,
                    isPDF = TRUE
                )

                if (!is.null(fig)) {
                    fig <- fig |>
                        gen_image_url()

                    tags$div(
                        style = "width: 100%; overflow: hidden;", class = "page-break-no-pad",
                        tags$div(
                            style = "width: 100%; margin-top: -20px;",
                            tags$img(style = "width: 100%", src = fig)
                        )
                    )
                } else {
                    tags$div(
                        style = "width: 100%; overflow: hidden;", class = "page-break-no-pad",
                        tags$div(
                            style = "width: 100%; margin-top: -20px;",
                            fig
                        )
                    )
                }
            })

            names(path_data_list) <- lapply(pathogen_choices, function(pa) {
                paste0(
                    "Bacterial pathogen: ", span(pa, style = "font-weight:normal;")
                )
            })

            return(path_data_list)
        })

        # Fix generation to single list
        return_list <- list()
        for (i in 1:length(syndrome_list)) {
            return_list <- append(return_list, syndrome_list[[i]])
        }

        # Add styling, return
        return_list <- append(return_list, list(div(style = "dl-html-padding")))
        return(return_list)
    },

    # "Time series of resistance to antibacterials (2018-2022)"
    function(base_data, year_range, select_region, syndromes, ...) {
        # get pathogen choice for current syndrome(s)
        choices <- xm_get_ts_resistance_antibiotics_choices(select_region)

        # Set up loop for each syndrome, pathogen
        syndrome_list <- lapply(syndromes, function(syndrome) {
            pathogens <- choices |>
                dplyr::filter(InfSys == syndrome) |>
                dplyr::pull(Pathogen) |>
                unique()

            pathogen_list <- lapply(pathogens, function(pathogen) {
                antibiotics <- choices |>
                    dplyr::filter(InfSys == syndrome, Pathogen == pathogen) |>
                    dplyr::pull(Antibiotic) |>
                    unique()

                # Get plot generation
                antibiotics_list <- lapply(antibiotics, function(antibiotic) {
                    # extract data for current syndrome, pathogen, antibiotic
                    data <- xm_get_ts_resistance_antibiotics_data(select_region, syndrome, pathogen, antibiotic)

                    # extract summary data and create chart elem if data available
                    summary_data <- data |>
                        xm_process_ts_resistance_antibiotics_data(type = "IQR")

                    if (nrow(summary_data) > 0) {
                        # Handle text for plot
                        CTAVal <- unique(summary_data$NumCTAs)
                        BCIVal <- unique(summary_data$TotalBCIsWithAST)
                        BCIVal <- ifelse(nchar(BCIVal) > 4, format(BCIVal, big.mark = " "), BCIVal)

                        summary_plot <- div(
                            style = "font-weight: normal;",
                            tags$span("CTAs: ", CTAVal),
                            tags$br(),
                            tags$span("BCIs: ", BCIVal)
                        )
                    } else {
                        summary_plot <- div()
                    }

                    # extract cta data and create chart elem if data available
                    cta_data <- data |>
                        xm_process_ts_resistance_antibiotics_data(type = "CTA")

                    # handle case where note enough data for cta plot
                    if (nrow(cta_data) > 0) {
                        cta_plot <- getCTAResistPercentagePlot(cta_data, print = TRUE, isPDF = TRUE) %>% plotly::config(displayModeBar = FALSE)
                    } else {
                        cta_plot <- div(class = "iqr no-data-plot", "Not available for selected filters")
                    }

                    # extract iqr data and create chart elem if data available
                    iqr_data <- data |>
                        xm_process_ts_resistance_antibiotics_data(type = "IQR")

                    # handle case where not enough data for iqr plot
                    if (max(iqr_data$NumCTAs) >= 5) {
                        iqr_plot <- getIQRResistPlot(iqr_data, print = TRUE, isPDF = TRUE) %>% plotly::config(displayModeBar = FALSE)
                    } else {
                        iqr_plot <- div(class = "iqr no-data-plot", "Not enough data for Median (IQR) plot")
                    }

                    # Generate plot for antim
                    content <- list(
                        summary_plot,
                        cta_plot,
                        iqr_plot
                    )
                    names(content)[1] <- sprintf(
                        "Bacterial pathogen: %s &nbsp; Antibiotic: %s",
                        tags$span(pathogen, style = "font-weight: normal;"),
                        tags$span(antibiotic, style = "font-weight: normal;")
                    )

                    return(content)
                })

                output_names <- character()
                output_list <- list()

                # Handle combining sections into output format
                for (idx in 1:length(antibiotics_list)) {
                    segment <- antibiotics_list[[idx]]
                    segment_name <- names(segment)[1]

                    info_segment <- segment[[1]]
                    segment_cta_url <- gen_image_url(segment[[2]], width = PLOT_WIDTH_BASE * 0.4)
                    segment_iqr_url <- gen_image_url(segment[[3]], width = PLOT_WIDTH_BASE * 0.4)

                    # handle errors / missing data edge cases
                    if (!is.null(segment_cta_url)) {
                        segment_cta <- tags$img(style = "width: 100%", src = segment_cta_url)
                    } else {
                        segment_cta <- segment[[2]]
                    }
                    if (!is.null(segment_iqr_url)) {
                        segment_iqr <- tags$img(style = "width: 100%", src = segment_iqr_url)
                    } else {
                        segment_iqr <- segment[[3]]
                    }

                    output_names <- c(output_names, segment_name)
                    output_list <- c(
                        output_list,
                        list(
                            div(
                                div(
                                    style = "display: flex; height: 175px;",
                                    div(class = "data-text-plot", info_segment),
                                    div(style = "width: 40%; max-height: 100%;", segment_cta),
                                    div(style = "width: 40%; max-height: 100%;", segment_iqr)
                                )
                            )
                        )
                    )
                }



                names(output_list) <- output_names

                return(output_list)
            })

            return(amr_pdf_combine_lists(pathogen_list))
        })

        return_list <- amr_pdf_combine_lists(syndrome_list)

        if (length(return_list) == 0) {
            # backup case - shouldn't occur
            return_list <- list(div("Not enough data found for time series (requires at least 5 CTAs)"))
        } else {
            # Add page breaks
            idxs <- 1:length(return_list)
            pg_break_idx <- idxs[idxs %in% c((4 * idxs - 1))]

            for (idx in pg_break_idx) {
                return_list[[idx]] <- return_list[[idx]] %>%
                    tagAppendAttributes(class = "page-break-no-pad")
            }
        }

        return(return_list)
    }
)

# Generation function -----------------------------------------------------

amr_generate_pdf_dl <- function(select_year, year_range, select_region, base_data, themes_list, syndromes_list, resistance_boxplots_year_select = 2022, progress = NULL) {
    # require(length(themes_idx) > 0 & length(syndromes_idx) > 0)
    themes_idx <- match(themes_list, g_amr_subsection)
    syndromes_idx <- match(syndromes_list, g_specimen_lookup)

    amr_subsection_text <- c(
        "Implementation status, quality assurance and standards of national surveillance systems for countries, territories and areas (CTAs) reporting to GLASS-AMR.",
        # Numbers of CTAs reporting data to GLASS-AMR
        "Countries, territories, and areas (CTAs) enrolled in GLASS-AMR, and CTAs reporting bacterial identification results or antibiotic susceptibility test results for \u2265 80% for bacteriologically confirmed infections each year.",
        # Testing coverage by infectious syndrome
        "<p>Progress in reporting of bacteriologically confirmed infections and their antibiotic susceptibility test results to GLASS-AMR, for infectious syndromes under surveillance.</p><p>IQR: Interquartile range</p>",
        # Global maps of testing coverage by infectious syndrome
        "Bacteriologically confirmed infections with antibiotic susceptibility test results reported to GLASS-AMR per one million population, for infectious syndromes under surveillance.",
        # Testing coverage by infectious syndrome and bacterial pathogen
        "<p>Progress in reporting of bacteriologically confirmed infections and their antibiotic susceptibility test results to GLASS-AMR, for infectious syndrom and bacterial pathogen combinations under surveillance.</p><p style = 'margin-bottom: -30px;'>IQR: Interquartile range</p>",
        # Testing coverage by bacterial pathogen and antibiotic group
        "<p>Progress in reporting of bacteriologically confirmed infections and their antibiotic susceptibility test results to GLASS-AMR, for infectious syndrome, bacterial pathogen, and antibiotic group combinations under surveillance.</p><p style = 'margin-bottom: -30px;'>IQR: Interquartile range</p>",
        # Global maps of testing coverage by bacterial pathogen and antibiotic group
        "Bacteriologically confirmed infections with antibiotic susceptibility test results reported to GLASS-AMR per one million population, for selected infectios syndrome, bacterial pathogen, and antibiotic group combinations under surveillance.",
        # Resistance to antibacterials in 2021
        "<div style = 'margin-bottom: -30px;'>Percentage resistance to antibiotics under surveillance in all countries, territories, and areas (CTAs) reporting \u2265 10 bacteriologically confirmed infections (BCIs) with antibiotic susceptibility test (AST) results, compared to in CTAs where the reported number per million population was above the 75th percentile. Percentage resistance is measured by the median (interquartile range) of the  percentages reported by individual CTAs. Median resistance considering CTAs above the 75th percentile is only shown if \u2265 4 CTAs reported \u2265 10 BCIs with AST in the selected year.</div>",
        # Time series of resistance to antibacterials (2017-2021)
        "<p>Percentage resistance to antibiotics is only shown for countries, territories, and areas (CTAs) reporting \u2265 10 bacteriologically confirmed infections (BCIs) with antimicrobial susceptibility test (AST) results each year without interruption. 2016 data are excluded due to few CTAs providing data for this calendar year.</p><p>Percentage resistance is summarized by the median and interquartile range of individual CTA observations over time if data were available from \u2265 5 CTAs.</p><p>IQR: Interquartile range</p></p>"
    )


    description_text <- HTML("
                             The global AMR data dashboard describes the implementation status, quality assurance, and standards of national AMR surveillance systems in 2022). It also describes the progress in global coverage of GLASS-AMR since its initiation (2016), and presents global antibiotic resistance estimates for the latest available calendar year (2022). Filters allow users to also access the estimates from the previous years (2020-2021). The main unit of observation for AMR data are bacteriologically confirmed infections (BCIs) with interpretable antibiotic susceptibility test (AST) results. The latter are presented for infectious syndromes, bacterial pathogens and antibiotics under surveillance. The reader is referred to previous report editions<sup>1</sup> and the manual for early implementation<sup>2</sup> for a detailed description of GLASS methods. The 2024 GLASS report uses mid-year population estimates of the United Nations World Population Prospects 2024<sup>3</sup>, to calculate testing coverage per million population each year.
                             <br>
                             The new <i>GLASS manual for antimicrobial resistance surveillance in common bacteria causing human infection</i><sup>4</sup> considers a broader list of pathogens under surveillance. The 2024 dashboard update does not yet consider the extended methods of the new manual edition.
                             <br><hr>

        <div style = 'text-align: left; font-style: italic;'>
        <sup>1</sup> Global antimicrobial resistance and use surveillance system (GLASS) report: 2022. Geneva: World Health Organization; 2022 <br>(
        <a class = 'page-header-links' href='https://www.who.int/publications/i/item/9789240062702' target='_blank'>
        https://www.who.int/publications/i/item/9789240062702
        </a>, accessed 18 September 2024).
        <br>
        <sup>2</sup> Global antimicrobial resistance surveillance system: manual for early implementation. Geneva: World Health Organization; 2015 <br>(
        <a class = 'page-header-links' href='https://apps.who.int/iris/handle/10665/188783' target='_blank'>
        https://apps.who.int/iris/handle/10665/188783
        </a>, accessed 18 September 2024).
        <br>
        <sup>3</sup> World Population Prospects 2024. United Nations, Department of Economic and Social Affairs, Population Division. Online Edition; 2024 (
        <a class = 'page-header-links' href='https://population.un.org/wpp/Download/Standard/MostUsed/' target='_blank'>
        https://population.un.org/wpp/Download/Standard/MostUsed/
        </a>, accessed 18 September 2024).
        <br>
        <sup>5</sup> GLASS manual for antimicrobial resistance surveillance in common bacteria causing human infection. Geneva: World Health Organization; 2023. (
        <a class = 'page-header-links' href='https://apps.who.int/iris/handle/10665/372741' target='_blank'>
        https://apps.who.int/iris/handle/10665/372741
        </a>, accessed 18 September 2024).
        </div>")

    inputs_list <- list(
        type = "AMR",
        year = resistance_boxplots_year_select, # uses instead of select_year
        region = select_region,
        syndromes = names(g_specimen_lookup[syndromes_idx]),
        description = description_text
    )

    names(syndromes_list) <- names(g_specimen_lookup[syndromes_idx])

    if (select_region == "All Combined") {
        select_region <- "All"
    }

    # Loop through the themes generate format required by pdf format
    fig_list <- lapply(themes_idx, function(idx) {
        # Title
        section_title <- g_amr_subsection[[idx]]
        if (section_title == "Resistance to antibiotics") {
            section_title <- sprintf("Resistance to antibiotics (%s)", resistance_boxplots_year_select)
        }

        # Update progress tracker
        if (!is.null(progress)) {
            progress$set(message = sprintf("Compiling report section %d/%d - %s...", idx, length(themes_idx), section_title), value = idx)
        }

        # Section
        amr_sections <- amr_fig_subsection_functions[[idx]](
            base_data = base_data,
            year_range = year_range,
            select_region = select_region,
            syndromes = syndromes_list,
            resistance_boxplots_year_select = resistance_boxplots_year_select
        )

        amr_list <- list(
            title = section_title,
            text = amr_subsection_text[[idx]],
            sections = amr_sections
        )

        return(amr_list)
    })



    pdf_figs <- list("inputs" = inputs_list, "contents" = fig_list)

    return(pdf_figs)
}


# Pre-generating R objects for report ---------------------------------------------------------


amr_generate_pdf_title <- function(inputPDF) {
    tagList(
        tags$h1(
            class = "report-title",
            "Global AMR data"
        ),
        tags$p(
            inputPDF$description
        )
    )
}


amr_generate_pdf_details <- function(inputPDF) {
    syndromes_div <- tags$div(
        class = "header",
        tags$p(class = "heading", "Infection syndrome: "),
        tags$p(
            paste(inputPDF$syndromes,
                sep = ", ", collapse = ", "
            )
        )
    )

    year_subtext <- tags$div(
        class = "yearText",
        paste0(
            "This selection shows ",
            inputPDF$year,
            " AMR data reported to GLASS during the ", as.numeric(inputPDF$year) + 1, " data call, and the status of the implementation of the surveillance system in each CTA at the time of reporting these data. The ",
            inputPDF$year,
            " AMR data was first published in ", as.numeric(inputPDF$year) + 2, "."
        )
    )

    note_div <- tags$div(
        tags$p(
            style = "margin: 0;",
            tags$b("Note:"), "Enrolment year reflects the enrolment status up to 31st December 2023"
        )
    )

    downloaded_on_div <- tags$div(
        class = "header",
        tags$p(
            style = "margin: 0;",
            tags$strong("Downloaded on:"),
            format(Sys.Date(), "%A, %d %B, %Y")
        )
    )

    out <- tagList(
        tags$div(
            style = "margin: 0;",
            downloaded_on_div,
            syndromes_div,
            note_div
        )
    )

    return(out)
}


amr_generate_pdf_toc <- function(inputPDF, contentPDF) {
    tagList(
        tags$table(
            class = sprintf("subsection toc subsection-%s %s", inputPDF$type, "page-break"),
            tags$tr(
                class = "contentHeader tocHeader",
                tags$td(
                    "Table of contents"
                ),
            ),
            # loop through each item in pdf to generate toc
            lapply(1:length(contentPDF), function(sub) {
                title <- contentPDF[[sub]][["title"]]
                row_class <- "row contentRow lineAddTop"
                if (grepl("<h1>", title, fixed = TRUE)) {
                    # bold styling for headers
                    title <- title %>%
                        gsub(pattern = "<h1>", replacement = "") %>%
                        gsub(pattern = "</h1>", replacement = "") %>%
                        sprintf(fmt = "<b>%s</b>") %>%
                        HTML()
                } else {
                    row_class <- "row contentRow lineAddTop"
                }

                tags$tr(
                    class = row_class,
                    tags$td(
                        a(
                            href = sprintf("#%s", sub),
                            title
                        )
                    )
                )
            })
        )
    )
}


amr_generate_pdf_content <- function(inputPDF, contentPDF) {
    tagList(
        tags$div(
            lapply(1:length(contentPDF), function(i) {
                # Generate figs sections
                sections <- contentPDF[[i]][["sections"]]
                subTitle <- names(sections)

                # Line styling
                section_class <- paste0("subsection subsection-", inputPDF$type)
                lineClass <- ""
                if (grepl("<h1>", contentPDF[[i]]$title, fixed = TRUE)) {
                    section_class <- paste0(section_class, " subsection-nopagebreak")
                    lineClass <- "headLine"
                }
                if (!is.null(contentPDF[[i]]$syndrome)) {
                    lineClass <- paste0(lineClass, contentPDF[[i]]$syndrome)
                }

                tags$div(
                    class = section_class,
                    id = sprintf("%s", i),
                    if (is.na(contentPDF[[i]]$title) | contentPDF[[i]]$title == "" | is.null(contentPDF[[i]]$title)) {
                        tags$div()
                    } else {
                        # Display title if available
                        tags$div(
                            class = lineClass,
                            if (!is.null(contentPDF[[i]]$syndrome)) {
                                tags$h3(class = "syndrome-tag-title", contentPDF[[i]]$syndrome)
                            },
                            tags$p(
                                class = sprintf(
                                    "contentTitle contentTitleNoBold %s",
                                    ifelse((is.null(contentPDF[[i]]$syndrome)), "contentTitleNoUnderline", "")
                                ),
                                style = ifelse(is.null(contentPDF[[i]]$syndrome), "", "margin-top: 0; margin-bottom: 5px;"),
                                HTML(contentPDF[[i]]$title)
                            )
                        )
                    },
                    # section description
                    tags$div(
                        class = "contentDesc",
                        HTML(contentPDF[[i]]$text)
                    ),
                    if (length(sections) == 1) {
                        # Handle section with only one part
                        tagList(
                            tags$div(
                                if (length(subTitle) > 0) {
                                    if (!is.na(subTitle) & subTitle != "") {
                                        tags$h4(
                                            HTML(subTitle),
                                            class = "contentSubtitle"
                                        )
                                    }
                                },
                                sections
                            )
                        )
                    } else {
                        # Loop through section with multiple parts
                        tagList(
                            lapply(1:length(sections), function(idx) {
                                subsections <- sections[[idx]]
                                title <- subTitle[[idx]]
                                tags$div(
                                    if (length(title) > 0) {
                                        if (!is.na(title) & title != "") {
                                            tags$h4(
                                                HTML(title),
                                                class = "contentSubtitle"
                                            )
                                        }
                                    },
                                    subsections
                                )
                            })
                        )
                    }
                )
            })
        )
    )
}
