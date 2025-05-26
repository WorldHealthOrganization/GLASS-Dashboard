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

amu_country_data_ui <- function(id) {
    ns <- NS(id)

    tagList(
        div(
            class = "page-width-container",
            uiOutput(ns("country_data_filters_bar")),
        ),
        tags$div(
            style = "display:flex;",
            generate_amu_section_layout(
                ns("map"),
                "Countries, territories, and areas participation",
                uiOutput(ns("newText")),
                uiOutput(ns("amu_map"), height = "100%"),
                has_img_dl = FALSE, has_dat_dl = FALSE
            ) %>% tagAppendAttributes(style = "; width:50%;"),
            generate_amu_section_layout(
                ns("table"),
                "Data contextual information",
                HTML("CTAs can retrieve annual AMU data from one or more data sources at different levels of the medicines value chain. CTAs are invited to report the complete volume of the targeted antimicrobial substances used at the community and hospital levels and in the private and public sectors.<br><br>In some CTAs, the surveillance systems may not allow collecting AMU data from all the targeted data sources, for all the sectors and levels of care, for all the substances within the antimicrobial class reported, and finally, for the entire national population as defined by the UN projection. All these elements may impact the completeness and representativeness of data and must be considered when analyzing and interpreting the data. In agreement with the CTA, data are not shown if the completeness of the data is considered low.<br><br>The table provides for each CTA, the type of data reported, the levels and sectors of health covered and the % of the UN population covered by the data."),
                uiOutput(ns("amu_table"), height = "100%"),
                has_img_dl = FALSE, has_dat_dl = FALSE
            ) %>% tagAppendAttributes(style = "; width:50%;")
        ),
    )
}
