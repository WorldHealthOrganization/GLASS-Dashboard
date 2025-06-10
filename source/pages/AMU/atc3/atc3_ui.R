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

AMU_Use_By_ATC3_UI <- function(id) {
    ns <- NS(id)

    discriptionJS_atc3 <- readmoreJSGeneration(
        init_text = "This section shows the use of antibiotics (ATC classes J01, A07AA, P01AB) by ATC level 3 subgroup for one year or as a time series over the 2016-2022 period. The use is expressed as relative use (percentage) of each subgroup as a proportion of the total antibiotic use or as Defined Daily Doses (DDDs) per 1000 inhabitants per day (DID). The footnotes describe any known incompleteness of data or deviation from monitoring total use.",
        more_text = "The <a class = 'page-header-links' href='https://www.who.int/tools/atc-ddd-toolkit/atc-classification' target='_blank'>Anatomical Therapeutic Chemical (ATC) classification system</a> organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC3 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.",
        class_name = "amuAtc3More"
    )

    tagList(
        tags$script(HTML(discriptionJS_atc3)),
        NEW_generate_amu_section_layout(
            id,
            "Use of antibiotics by pharmacological subgroups (ATC3)",
            summary = HTML(
                "The Anatomical Therapeutic Chemical (ATC) classification system organizes drugs into different groups based on their therapeutic use and chemical composition. For antibiotics, the ATC3 level represents a more detailed subgrouping within the antibiotics category. It specifies different classes or subclasses of antibiotics based on their pharmacological properties, chemical structures, or mechanisms of action.",
                "<br>This section shows the use of antibiotics by ATC level 3 subgroup Use is presented by CTA, either as a proportion of total antibiotic use (%) or as Defined Daily Doses (DDDs) per 1,000 inhabitants per day (DID) and displayed as CTA distribution (Figure 1) and by CTA (Figure 2). A time series covering the 2016-2023 period is provided at the bottom of the page. Any known data incompleteness or deviations from monitoring total use are described in the footnotes.",
            ),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("distribution_plot"),
                    sort_options = c("Alphabetical", "Median"),
                    with_footnotes = TRUE
                ),
                amu_plot_layout(
                    ns("usage_plot"),
                    with_legend = TRUE,
                    with_footnotes = TRUE,
                    sort_options = c("Alphabetical")
                )
            )
        ),
        generate_amu_section_layout(
            ns("time_series"), "Time series of antibiotic use by pharmacological subgroups (ATC3)",
            HTML(
                "<p>Users can select one of the ATC3 subgroups at a time and a maximum of 5 CTAs. Any disruptions in the line indicate incomparability across years due to changes in the national data collection system. The footnotes describe any known incompleteness of data or deviation from monitoring total use.</p>"
            ),
            AMU_time_series_plot_ui(ns("time_series"))
        )
    )
}
