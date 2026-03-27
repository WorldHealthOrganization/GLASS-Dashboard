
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


AMR_UI <- function(id) {
    ns <- NS(id)

    # Loading functionality for each output individually

    # GLASS-AMR Implementation Indicators
    source("source/pages/AMR/AMR_figs/AMR_implementation_ind.R")
    source("source/pages/AMR/AMR_figs/AMR_implementation_ind_utils.R")

    # Numbers of CTAs reporting data to GLASS-AMR
    source("source/pages/AMR/AMR_figs/AMR_cta_reported.R")
    source("source/pages/AMR/AMR_figs/AMR_cta_reported_utils.R")

    # Testing coverage by infection type
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys.R")
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys_utils.R")

    # Global maps of testing coverage by infection type
    source("source/pages/AMR/AMR_figs/AMR_global_coverage_infsys.R")
    source("source/pages/AMR/AMR_figs/AMR_global_coverage_infsys_utils.R")

    # Testing coverage by infection type and bacterial pathogen
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys-pathogen.R")
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys-pathogen_utils.R")

    # Testing coverage by bacterial pathogen and antibiotic group
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys-pathogen-anti.R")
    source("source/pages/AMR/AMR_figs/AMR_testing_coverage_infsys-pathogen-anti_utils.R")

    # Global maps of testing coverage by bacterial pathogen and antibiotic group
    source("source/pages/AMR/AMR_figs/AMR_global_coverage_pathogen_antibiotic.R")
    source("source/pages/AMR/AMR_figs/AMR_global_coverage_pathogen_antibiotic_utils.R")

    # Resistance to antibiotics in the selected calendar year
    source("source/pages/AMR/AMR_figs/AMR_resistance_antibiotics_year.R")
    source("source/pages/AMR/AMR_figs/AMR_resistance_antibiotics_year_utils.R")

    # Time series of resistance to antibiotics
    source("source/pages/AMR/AMR_figs/AMR_ts_resistance_antibiotics.R")
    source("source/pages/AMR/AMR_figs/AMR_ts_resistance_antibiotics_utils.R")


# Main UI start -------------------------------------------------------------------------------

    tagList(
        div(
            class = "amr-page",

            # Context and navigation ----------------------------------------------------------------------

            div(
                class = "d-flex page-container flex-lg-row flex-column",
                div(
                    class = "col-lg-6 col-md-9 col-12 mb-5 mb-lg-0",
                    div(class = "page-header-title", "Global AMR data"),
                    div(
                        class = "page-header-description",
                        HTML(
                            "<p>The global AMR data dashboard describes the implementation status, quality assurance, and standards of national AMR surveillance systems in 2023. It also outlines the progress in global coverage of GLASS-AMR since its initiation in 2016 and presents <strong>unadjusted (actual)</strong> global antibiotic resistance estimates for the latest available calendar year (2023). Filters allow users to access resistance estimates from previous years as well.</p>
                            <p>The main unit of observation for AMR data is bacteriologically confirmed infections (BCIs) with interpretable antibiotic susceptibility test (AST) results. These are presented for infection types, bacterial pathogens, and antibiotics under surveillance.
                                Readers are referred to the <a href='https://www.who.int/publications/i/item/9789240062702' target='_blank' class='page-header-links'>2022 GLASS report</a> and the <a href='https://apps.who.int/iris/handle/10665/188783' target='_blank' class='page-header-links'>manual for early implementation</a> for a detailed description of GLASS methods, which focus on presenting unadjusted (actual) AMR data. The GLASS dashboard uses mid-year population estimates from the United Nations World Population Prospects 2024 to calculate testing coverage per million population each year.</p>
                            <p>The new <a href='https://apps.who.int/iris/handle/10665/372741' target='_blank' class='page-header-links'>GLASS manual for antimicrobial resistance surveillance in common bacteria causing human infection</a> includes a broader list of pathogens under surveillance.
                                The 2025 dashboard update does not yet incorporate the extended methods of the new manual edition.</p>"
                        )
                    )
                ),
                div(
                    class = "offset-xxl-2 offset-xl-1 col-xxl-4 col-lg-5 col-12 page-navigation-container",
                    div(class = "page-navigation-header", "Go to chart:"),
                    div(
                        class = "page-navigation-links",
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-implementation-ind')",
                                "GLASS-AMR implementation indicators"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-cta-reported')",
                                "Numbers of CTAs reporting data to GLASS-AMR"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-tc-infsys')",
                                "Testing coverage by infection type"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-gc-infsys')",
                                "Global maps of testing coverage by infection type"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-tc-infsys-pathogen')",
                                "Testing coverage by infection type and bacterial pathogen"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-tc-infsys-pathogen-anti')",
                                "Testing coverage by bacterial pathogen and antibiotic group"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-gc-pathogen-anti')",
                                "Global maps of testing coverage by bacterial pathogen and antibiotic group"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-resistance-antibiotics-year')",
                                "Resistance to antibiotics in selected calendar year"
                            ),
                        ),
                        tags$div(
                            tags$button(
                                onclick = "scrollToElement('plot-ts-resistance-antibiotics')",
                                "Time series of resistance to antibiotics"
                            ),
                        )
                    )
                )
            ),

            # UNCOMMENT THIS TO RE-ENABLE REPORT DOWNLOAD FUNCTIONALITY -----------------------------------

            # div(class = "filters-bar",
            #     div(
            #       class="popupModal",
            #       img(src="img/icons/download_white.svg"),
            #       lightboxBtn(ns("reportModal"), tags$a(href = "", "Download Global AMR data PDF report", class="modalLink"))
            #
            #     )
            # ),

            # All AMR section UIs -------------------------------------------------------------------------

            tagList(
                # GLASS-AMR Implementation Indicators
                implementation_ind_ui(ns("implementation_ind")),

                # Numbers of CTAs reporting data to GLASS-AMR
                cta_reported_ui(ns("cta_reported")),

                # Testing coverage by infection type
                testing_coverage_infsys_ui(ns("tc_infsys")),

                # Global maps of testing coverage by infection type
                global_coverage_infsys_ui(ns("gc_infsys")),

                # Testing coverage by infection type and bacterial pathogen
                testing_coverage_infsys_pathogen_ui(ns("tc_infsys_pathogen")),

                # Testing coverage by bacterial pathogen and antibiotic group
                testing_coverage_infsys_pathogen_anti_ui(ns(
                    "tc_infsys_pathogen_anti"
                )),

                # Global maps of testing coverage by bacterial pathogen and antibiotic group
                global_coverage_pathogen_antibiotic_ui(ns("gc_pathogen_anti")),

                # Resistance to antibiotics in the selected calendar year
                resistance_antibiotics_year_ui(ns(
                    "resistance_antibiotics_year"
                )),

                # Time series of resistance to antibiotics
                ts_resistance_antibiotics_ui(ns("ts_resistance_antibiotics"))
            )
        ),

        # Report download modal
        # UNCOMMENT THIS TO RE-ENABLE REPORT DOWNLOAD FUNCTIONALITY -----------------------------------

        # lightboxPopupBody(id = ns("reportModal"), ns = ns,
        #                   content = div(
        #   class="modalContent",
        #   hr(class="hrLine"),
        #   p("Please select what to include in the Global AMR data PDF report download."),
        #   div(class="amr-filter",
        #       selectizeInput(ns("modal_region_select"), label = "Region",
        #                      choices = g_glassRegions
        #       )
        #   ),
        #   div(
        #     p("Infection types",class="modalTitle"),
        #     p("Generation of the PDF report is limited to one infection type to help control file size. Please generate separate reports to see multiple infection types."),
        #     awesomeRadio(
        #       inputId = ns("modal_infsys_select"),
        #       label = NULL,
        #       choices = g_specimen_lookup,
        #       selected = g_specimen_lookup[1]
        #     )
        #   ),
        #   div(class="amr-filter",
        #       selectizeInput(ns("pdf_year_select"), label = "Calendar year for resistance to antibiotics",
        #                      choices = g_amr_year_range
        #       ),
        #       p("The report displays the latest year of data for all items considered. However, the user may choose to display median resistance to individual antibiotics from previous years (2020, 2021) in boxplot visualisations.")
        #   ),
        # ), title = "Customise your report"),
        # div(class = "hidden-download-container",
        #   shinyjs::disabled(downloadLink(ns("dl_complete"), "Download complete", class = "hidden-download"))
        # )
    )
}
