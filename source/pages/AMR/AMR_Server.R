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


AMR_Server <- function(id, activated) {
    # UNCOMMENT THIS to re-enable the AMR report generation
    # source("source/pages/AMR/AMR_report.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns


        # PDF download ------------------------------------------------------------


        #' @title handle_amr_pdf_storage_single_case
        #'
        #' @description Handles the storage of a single AMR report case.
        #' The Global AMR reports are currenly generated as HTML files with embedded images, to get around memory limits for large reports.
        #' This is also prohibitively expensive time-wise, currently these reports take around 6-8 minutes to fully compile, which is prohibitive for a Shiny app.
        #' Note also that the content is generated up front as a separate HTML file, which is then inserted into the main report HTML file.
        #' This is also a workaround for memory limits, as the content generation can be done in a separate R process.
        #'
        #' @param amr_data The AMR data to be used in the report (pre-compiled where possible from current dashboard data)
        #' @param region The region for the report
        #' @param syndrome The syndrome for the report
        #' @param resistance_boxplots_year The year to use for the resistance boxplots
        #'
        #' @return The path to the compiled PDF

        handle_amr_pdf_storage_single_case <- function(amr_data, region, syndrome, resistance_boxplots_year = 2022,
                                                       progress) {
            # Generate PDF content per section
            pdfInfo <- amr_generate_pdf_dl(max(g_amr_year_range), g_yearRange, region, amr_data,
                g_amr_subsection, syndrome,
                resistance_boxplots_year_select = resistance_boxplots_year,
                progress = progress
            )

            # pre-compile HTML parts into variables for PDF generation
            progress$set(message = "Pre-generating R objects for report...", value = length(g_amr_subsection) + 1)

            # title element
            pdf_title_element <- amr_generate_pdf_title(pdfInfo$inputs)
            pdf_details_element <- amr_generate_pdf_details(pdfInfo$inputs)
            toc_element <- amr_generate_pdf_toc(pdfInfo$inputs, pdfInfo$contents)

            # time how long it takes to generate the content element
            content_element <- amr_generate_pdf_content(pdfInfo$inputs, pdfInfo$contents)


            # write the content element (the big one with all the stuff in it) to a file specifically
            writeLines(as.character(content_element), con = "source/reports/sections/content_element.html")

            file_name <- sprintf(
                "global-AMR-report-%s-%s-%s.html",
                region, syndrome, resistance_boxplots_year
            )

            progress$set(message = "Rendering report to HTML...", value = length(g_amr_subsection) + 2)
            # set start time of render
            start_time <- Sys.time()

            # render report
            storage_loc <- rmarkdown::render(
                input = "source/reports/amr-report-template-blank.Rmd",
                output_file = file_name,
                output_dir = tempdir(),
                envir = new.env(parent = globalenv()),
                params = list(
                    title = pdf_title_element,
                    details = pdf_details_element,
                    toc = toc_element
                ),
                clean = TRUE
            )

            # Read lines for the report (we want each line of html as a line in a character vector)
            report_lines <- readLines(storage_loc)
            # read the 'content lines' for the report
            content_lines <- readLines("source/reports/sections/content_element.html")

            # Find the index of the line where the content element should be inserted (CONTENT_PLACEHOLDER id)
            insert_index <- grep("CONTENT_PLACEHOLDER", report_lines)

            # Insert the content_lines into the report_lines after insert_index
            report_lines_with_content <- append(report_lines, content_lines, after = insert_index)

            # remove the line at insert_index
            report_lines_with_content <- report_lines_with_content[-insert_index]

            # write the report_lines_with_content to the storage_loc
            writeLines(report_lines_with_content, storage_loc)

            # set end time of render
            end_time <- Sys.time()
            message(sprintf(
                "Rendered report to HTML in %s seconds",
                round(as.numeric(difftime(end_time, start_time, units = "secs")), 2)
            ))
            progress$set(message = "Wrapping up...", value = length(g_amr_subsection) + 3)

            # remove the content file
            file.remove("source/reports/sections/content_element.html")

            return(storage_loc)
        }

        # Store path to compiled PDF for download handler to pick up
        compiled_pdf_loc <- reactiveVal(NULL)


        # When the user clicks confirm, the modal will close and the download will start
        # file will be saved to a temp dir
        observe({
            # Hide the modal once the PDF compilation starts
            runjs("$('#amr-reportModal').modal('hide');")

            message("Starting PDF content generation...")
            content_start_time <- Sys.time()

            # Set up progress indicator (+1 stage for rendering, +1 for wrapping up)
            progress <- shiny::Progress$new(min = 0, max = length(g_amr_subsection) + 3)
            on.exit(progress$close())

            future_promise({
                # Handles storing to project files for later use (ideally should only be handled locally)
                file_target <- handle_amr_pdf_storage_single_case(
                    amr_data = amr_base_data,
                    region = input$modal_region_select,
                    syndrome = input$modal_infsys_select,
                    resistance_boxplots_year = input$pdf_year_select,
                    progress
                )
                content_end_time <- Sys.time()
                message(sprintf(
                    "Generated content element in %s seconds",
                    round(as.numeric(difftime(content_end_time, content_start_time, units = "secs")), 2)
                ))
                # store file location into reactive val for download handler to use
                compiled_pdf_loc(file_target)
            }) %...>% {
                # fake a click event on the download button
                shinyjs::enable("amr-dl_complete")
                runjs("document.getElementById('amr-dl_complete').click();")
                shinyjs::disable("amr-dl_complete")
            }

            content_end_time <- Sys.time()
            message(sprintf(
                "Generated content element in %s seconds",
                round(as.numeric(difftime(content_end_time, content_start_time, units = "secs")), 2)
            ))
        }) |> bindEvent(input$confirm)



        output$dl_complete <- downloadHandler(
            filename = function() {
                specimen_name <- names(g_specimen_lookup)[g_specimen_lookup == input$modal_infsys_select]
                region_name <- ifelse(input$modal_region_select == g_globalRegionVal, "",
                    sprintf("(%s)", names(g_glassRegions)[g_glassRegions == input$modal_region_select])
                )

                return(gsub(
                    " ", "_",
                    sprintf(
                        "global-AMR-report-%s%s.html",
                        specimen_name,
                        region_name
                    )
                ))
            },
            content = function(file) {
                req(!is.null(compiled_pdf_loc()))
                file_target <- compiled_pdf_loc()
                compiled_pdf_loc(NULL)
                file.copy(file_target, file)
            }
        )


        # Base data  --------------------------------------------------------------

        amr_base_data <- reactiveValues(
            "implementation_ind" = NULL,
            "cta_reported" = NULL,
            "testing_coverage_infsys" = NULL,
            "global_coverage_infsys" = NULL,
            "testing_coverage_infsys_pathogen" = NULL,
            "testing_coverage_pathogen_antibiotic" = NULL,
            "global_coverage_pathogen_antibiotic" = NULL,
            "resistance_antibiotics_year" = NULL,
            "ts_resistance_antibiotics" = NULL
        )

        # Activate AMR modules on page load -----------------------------------------------------------

        obs <- observeEvent(activated(), {
            req(activated())
            message("Switching to Global AMR and activating module(s)...")

            # GLASS-AMR implementation indicators ----------------------------------------------------------
            amr_base_data$implementation_ind <- implementation_ind_server(
                "implementation_ind"
            )

            # Number of CTAs reporting data to GLASS-AMR ---------------------------------------------------
            amr_base_data$cta_reported <- cta_reported_server("cta_reported")

            # Testing coverage by infection type -----------------------------------------------------------
            amr_base_data$testing_coverage_infsys <- testing_coverage_infsys_server(
                "tc_infsys"
            )

            # Global maps of testing coverage by infection type --------------------------------------
            amr_base_data$global_coverage_infsys <- global_coverage_infsys_server(
                "gc_infsys"
            )

            # Testing coverage by infection type and bacterial pathogen ------------------------------
            amr_base_data$testing_coverage_infsys_pathogen <- testing_coverage_infsys_pathogen_server(
                "tc_infsys_pathogen"
            )

            # Testing coverage by bacterial pathogen and antibiotic group ---------------------------------
            amr_base_data$testing_coverage_infsys_pathogen_anti <- testing_coverage_infsys_pathogen_anti_server(
                "tc_infsys_pathogen_anti"
            )

            # Global maps of testing coverage by bacterial pathogen and antibiotic group ------------------
            amr_base_data$global_coverage_pathogen_antibiotic <- global_coverage_pathogen_antibiotic_server(
                "gc_pathogen_anti"
            )

            # Resistance to antibiotics in selected calendar year -----------------------------------------
            amr_base_data$resistance_antibiotics_year <- resistance_antibiotics_year_server(
                "resistance_antibiotics_year"
            )

            # Time series of resistance to antibiotics ----------------------------------------------------
            amr_base_data$ts_resistance_antibiotics <- ts_resistance_antibiotics_server(
                "ts_resistance_antibiotics"
            )

            # destroy observeEvent after activation
            obs$destroy()
        })
    })
}
