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

AMU_module_ui <- function(id) {
    ns <- NS(id)

    headerDescription <- "
                    The GLASS-AMU country, territory, and area (CTA) profile summarizes the antimicrobial use annual data reported to GLASS by the end of 2024.
                    <br><br>
                    The profile begins by providing a few contextual information inherent to the national system for the reader to consider when interpreting the results.
                    After presenting the total use by antimicrobial classes, the profile focuses on the use of antibiotics.
                    Users can also explore Antimicrobial Use (AMU) data at the ATC4 level for each antimicrobial class.
                    For most sections, the profile provides a table summarizing the latest available annual data and the selected period time series as plot(s).
                    The country profile displaying a subset of information can be downloaded from the 'Download CTA AMU profile' displayed at the up-right corner of this profile.
                    Individual images and the underlying data can be downloaded from each section using the 'Download image' and 'Download data' buttons.
                    <br><br>
                    Antimicrobials are classified according to the <a href='https://atcddd.fhi.no/atc_ddd_index/' target='_blank'>Anatomical Therapeutic Chemical (ATC) classification system</a>, and the use volume is expressed in number of Defined Daily Doses (DDDs).
                    Use is reported for the total care (community and hospital level and public and private sector, aggregated) if else indicated, and expressed as number of DDDs per 1000 inhabitants per day and as relative use.  The population is obtained from the
                    <a class='page-header-links' href='https://population.un.org/wpp/' target='_blank'>World Population Prospects 2024</a>
                    (mid-year population estimates) and adjusted by the level of coverage of the system indicated by the CTA, when this is below 95% of the UN population. To get the relative use of antibiotics by AWaRe categories (%), the
                    <a class='page-header-links' href='https://www.who.int/publications/i/item/WHO-MHP-HPS-EML-2023.04' target='_blank'>2023 version of the AWaRe classification</a>
                    is applied. A detailed description of GLASS methods is provided in previous
                    <a class='page-header-links' href='https://www.who.int/publications/i/item/9789240062702' target='_blank'>GLASS report</a>
                    editions and in the '
                    <a class='page-header-links' href='https://www.who.int/publications/i/item/9789240012639' target='_blank'>GLASS methodology for surveillance of national antimicrobial use</a>
                    '." %>% HTML()

    tagList(
        div(
            generateAMCSectionLayout(
                "plot-cta-amc-intro",
                uiOutput(ns("headerName")),
                headerDescription,
                ns("plot_cta_amc_intro"),
                div(),
                has_img_dl = FALSE,
                has_dat_dl = FALSE
            ),
            generateAMCSectionLayout(
                "plot-cta-amc-summary",
                "Contextual information",
                uiOutput(ns("contextualInformationBody")),
                ns("plot_cta_amu_summary_dl"),
                div(
                    class = "map-table",
                    uiOutput(ns("summarytable"))
                ),
                summary_padding_bottom = 8,
                has_img_dl = FALSE
            ),
            uiOutput(ns("antibiotics_section"))
        )
    )
}
