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

amu_use_roa_ui <- function(id) {
    ns <- NS(id)

    discriptionJS_roa <- readmoreJSGeneration(
        init_text = "This section shows the use of antibiotics (ATC classes J01, A07AA, P01AB) by route of administration for one year or as a time series over the 2016-2022 period. The use is expressed as relative use (percentage) of each subgroup as a proportion of the total antibiotic use or as Defined Daily Doses (DDDs) per 1000 inhabitants per day (DID). The footnotes describe any known incompleteness of data or deviation from monitoring total use.",
        more_text = "Oral formulations of antibiotics are the preferred formulations used in primary care and account for over 90% of the total use in many countries. Use of oral formulations is a surrogate for consumption in the community (i.e., outside hospitals). Most non-severe infections can be safely treated with oral antibiotics and this approach is encouraged as it has several advantages, for example avoidance of risks associated with vascular access lines (infections, thrombosis) and avoidance of hospitalization. Countries with a high relative use of parenteral antibiotics (e.g., >15-20%) should investigate the underlying reasons since it may reflect inappropriate use of parenteral antibiotics which could be a target for antibiotic stewardship interventions.",
        class_name = "amuRoaMore"
    )


    tagList(
        tags$script(HTML(discriptionJS_roa)),
        NEW_generate_amu_section_layout(
            id,
            "Use of antibiotics by route of administration",
            summary = tags$span(class = "amuRoaMore"),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("distribution_plot"),
                    "Fig. 1. Distribution of antibiotic use by route of administration",
                    sort_options = c("Alphabetical")
                ),
                amu_plot_layout(
                    ns("usage_plot"),
                    "Fig. 2. Antibiotic use by subgroup route of administration",
                    with_legend = TRUE,
                    with_footnotes = TRUE
                )
            )
        )
    )
}
