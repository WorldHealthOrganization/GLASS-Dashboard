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

AMU_Antimicrobial_Classes_UI <- function(id) {
    source("source/pages/AMU/AMU_figs/AMU_time_series_ui.R")

    ns <- NS(id)

    tagList(
        NEW_generate_amu_section_layout(
            id,
            "Use by antimicrobial classes",
            summary = HTML(
                "CTAs are asked to report data on AMU of <strong>antibiotics</strong> used systemically (J01, P01AB and specific substances in A07AA) and are also invited to report AMU for <strong>antifungals</strong> (J02, D01B and specific substances in A07AA), <strong>antivirals</strong> (J05), <strong>antituberculosis medicines</strong> (J04A) and <strong>antimalarials</strong> (P01B).",
                "<br><br>This section shows the total AMU by antimicrobial class expressed as DDD per 1,000 inhabitants per day (DID) and displayed as CTA distribution (Figure 1) and by CTA (Figure 2).",
                "The time series covering the 2016-2023 period is provided at the bottom of the page.",
                "Any known incompleteness of data or deviation from monitoring of total use is described in the footnotes."
            ),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("distribution_plot"),
                    with_legend = TRUE,
                    with_switch = FALSE,
                    with_footnotes = TRUE
                ),
                amu_plot_layout(
                    ns("usage_plot"),
                    with_legend = TRUE,
                    with_footnotes = TRUE,
                    with_switch = FALSE,
                    sort_options = c("Alphabetical", "Total Use"),
                    info_button = tooltip(
                        div(
                            bsicons::bs_icon("info-circle"),
                            "Help to investigate low values."
                        ),
                        div(
                            "Click and drag to zoom to a specific x-axis range. Double-click the plot to reset zoom level.",
                            img(
                                style = "padding-top: 10px;",
                                src = "img/WHO-zoom_1.gif",
                                alt = "Gif explaining how to investigate low values", width = "100%"
                            )
                        ),
                        options = list(customClass = "custom-tooltip"),
                        show = TRUE,
                        placement = "bottom"
                    )
                )
            )
        ),
        generate_amu_section_layout(
            ns("time_series"), "Time series of antimicrobial use",
            HTML(
                "<p>This section shows antimicrobial use trends expressed as DDD per 1,000 inhabitants.</p>
                <p>Any disruptions in the line indicate incomparability across years due to changes in the national data collection system. The footnotes describe any known incompleteness of data or deviation from monitoring total use.</p>"
            ),
            AMU_time_series_plot_ui(ns("time_series"))
        )
    )
}
