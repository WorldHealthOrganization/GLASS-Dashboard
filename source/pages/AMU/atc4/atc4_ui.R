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

amu_use_by_atc4_ui <- function(id) {
    ns <- NS(id)

    tagList(
        NEW_generate_amu_section_layout(
            id,
            "Use of antimicrobials by chemical subgroups (ATC4)",
            summary = HTML(
                "The Anatomical Therapeutic Chemical (ATC) classification system organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC4 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.",
                "<br>This section shows the use y ATC level 4 subgroup use for each antimicrobial class. Use is presented by CTA, either as a proportion of total antibiotic use (%) or as Defined Daily Doses (DDDs) per 1,000 inhabitants per day (DID), and displayed as CTA distribution (Figure 1) and by CTA (Figure 2). A time series covering the 2016-2023 period is provided at the bottom of the page. Any known data incompleteness or deviations from monitoring total use are described in the footnotes.",
            ),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("distribution_plot"),
                    with_footnotes = TRUE,
                    sort_options = c("Alphabetical", "Median")
                ),
                amu_plot_layout(
                    ns("usage_plot"),
                    with_legend = TRUE,
                    with_footnotes = TRUE,
                    sort_options = c("Alphabetical", "Percentage")
                )
            )
        ),
        generate_amu_section_layout(
            ns("time_series"), "Use of antimicrobials by chemical subgroups (ATC4)",
            HTML(
                "<p>Users first need to select the antimicrobial class and then one of the ATC4 subgroups at a time and a maximum of 5 CTAs. Any disruptions in the line indicate incomparability across years due to changes in the national data collection system. The footnotes describe any known incompleteness of data or deviation from monitoring total use.</p>"
            ),
            AMU_time_series_plot_ui(ns("time_series"))
        )
    )
}
