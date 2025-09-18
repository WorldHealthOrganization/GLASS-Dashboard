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

AMR_module_ui <- function(id) {
    ns <- NS(id)

    tagList(
        div(
            class = "map-container d-flex flex-column",
            div(
                class = "col-md-8",
                uiOutput(ns("cta_summary_text"))
            ),
            uiOutput(ns("cta-population")),
            uiOutput(ns("surveillance-info"))
        ),
        div(
            class = "map-container",
            uiOutput(ns("detailed-panel-links"))
        ),
        div(
            class = "map-container cta-amr-page",
            uiOutput(ns("detailed-panel-info"))
        ),
        lightboxBody(
            ns("data-amr-surveillance-system-indicators"),
            title = "National AMR Surveillance System Indicators",
            content = "The indicators describe the implementation status, quality assurance, and standards of the national AMR surveillance system in 2023."
        ),
        lightboxBody(
            ns("data-amr-surveillance-sites-reporting"),
            title = "Numbers of Surveillance Sites Reporting Data to GLASS-AMR",
            content = "Number of healthcare facilities reporting data to GLASS-AMR in 2023."
        ),
        lightboxPopupBody(
            ns("cta_amr_dl_pdf"),
            ns,
            uiOutput(ns("reportModalContent")),
            "Customise your report"
        )
    )
}
