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

CTAProfiles_UI <- function(id) {
    ns <- NS(id)


    dataAvailabilityModalContent <- div(
        HTML(
            "You can choose to display AMU or AMR related data in the filter provided at the bottom of this page. Some enrolled CTAs may have only contributed some of the data during the 2016 to 2023 period."
        )
    )

    tagList(
        div(
            class = "cta-profile-page",
            div(
                class = "d-flex page-container flex-lg-row flex-column",
                div(
                    class = "col-lg-6 col-md-9 col-12 mb-5 mb-lg-0",
                    div(
                        class = "page-header-title",
                        "Country, territory or area profiles"
                    ),
                    div(
                        class = "page-header-description",
                        HTML("<p style = 'text-align: justify'>
                             The country, territory or area (CTA) filter considers 216 CTAs. Selecting a CTA will display the enrolment status <b><u>up to 31<sup>st</sup> December 2024</u></b>. For CTAs enrolled in GLASS up to end of 2024, data reported to GLASS are shown where available. You can choose to display AMU or AMR related data in the filter provided at the bottom of this page.
                             </p>")
                    )
                ),
            ),
            uiOutput(ns("main-filters")),
            uiOutput(ns("cta-overview")),
            div(
                class = "filters-bar filters-bar-cta white-text",
                uiOutput(ns("model-filters")),
                uiOutput(ns("download-cta-pdf"))
            ),
            uiOutput(ns("cta-profile-content")),
            lightboxBody(ns("data-availability"),
                title = "Data Availability",
                content = dataAvailabilityModalContent
            )
        )
    )
}
