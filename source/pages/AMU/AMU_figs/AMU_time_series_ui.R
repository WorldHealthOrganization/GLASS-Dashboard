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

AMU_time_series_plot_ui <- function(id) {
    ns <- NS(id)

    tagList(
        div(
            class = "time-series-wrapper", style = "display: flex; flex-flow: row; gap: 55px;",
            div(
                class = "cta-wrapper",
                virtualSelectInput(
                    ns("cta_select"), "Select CTA (max. 5)",
                    choices = list(),
                    multiple = TRUE,
                    search = TRUE,
                    disableSelectAll = TRUE
                ),
                uiOutput(ns("cta_list"), class = "selected-item-list")
            ),
            plotlyOutput(ns("plot"))
        ),
        div(
            class = "amc-plot-footer",
            uiOutput(ns("footnote_section"))
        )
    )
}
