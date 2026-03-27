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

AMU_UI <- function(id) {
    source("source/pages/AMU/country_data/country_data_ui.R")
    source("source/pages/AMU/antimicrobial_classes/am_classes_ui.R")
    source("source/pages/AMU/aware/aware_ui.R")
    source("source/pages/AMU/atc3/atc3_ui.R")
    source("source/pages/AMU/atc4/atc4_ui.R")
    source("source/pages/AMU/roa/roa_ui.R")

    ns <- NS(id)

    descriptionJS <- readmoreJSGeneration(
        init_text = "This dashboard presents national data on antimicrobial use (AMU) - previously referred to as antimicrobial consumption (AMC) - for the years 2016 to 2023, as reported to GLASS by participating Countries, Territories, and Areas (CTAs) by December 2024.<br><br>The dashboard provides, for each year, an overview of CTA participation along with key characteristics of the data. It then offers a summary of national AMU, beginning with total use across antimicrobial classes. The focus then narrows to antibiotic use, broken down by WHO AWaRe classification, by antibiotic subclass at the ATC3 level, and by route of administration. For each antimicrobial class, users can also consult data on use at the ATC4 level. AMU data are presented in several formats: by year as CTA distributions and by CTA, and as time series for up to five selected countries. Filters are available to display the data by WHO region and income level. Users can download individual images and the underlying data by clicking on <strong>\\\"Download image\\\"</strong> and <strong>\\\"Download data\\\"</strong> in each section.<br><br>The full GLASS-AMU dataset can be also downloaded from the <strong>\\\"Download GLASS-AMU dataset\\\"</strong> button in the top right corner of the page. The dataset includes national annual contextual information, annual AMU data reported by each CTA aggregated at the ATC4 level by route of administration for all antimicrobial classes, and antibiotic use aggregated by WHO AWaRe classification.",
        more_text = paste0(
            "<p><strong>GLASS-AMU methodology</strong> - Antimicrobials are classified according to the Anatomical Therapeutic Chemical (ATC) classification system. The volume of use is expressed in Defined Daily Doses (DDDs) per 1,000 inhabitants per day (DID), as well as in relative terms (%). Unless otherwise noted in the footnotes, the data reflect annual total care - covering both community and hospital levels, and both public and private sectors. National population figures are based on the <a href='https://population.un.org/wpp/' target='_blank' class='page-header-links'>World Population Prospects 2024</a> (Total Population as of 1 July) and are adjusted according to the surveillance coverage level reported by each CTA, if below 95%.</p>",
            "<p>GLASS collects AMU data for:</p>",
            "<p><ul><li><strong>Antibiotics:</strong> ATC class J01 <em>Antibacterials for systemic use</em> (excluding methenamine [J01XX05]); ATC class A07AA <em>Intestinal anti-infectives</em> (excluding nystatin [A07AA02], natamycin [A07AA03], and amphotericin B [A07AA07]); and ATC class P01AB <em>Nitroimidazole derivatives</em>.</li></ul></p>",
            "<p>GLASS also invites CTAs to report AMU data for other antimicrobials, notably:</p>",
            "<p><ul>",
            "<li><strong>Antifungals:</strong> ATC class J02 <em>Antimycotics for systemic use</em>, ATC class D01B <em>Antifungals for systemic use</em>, and ATC class A07AA <em>Intestinal anti-infectives</em> (only nystatin [A07AA02], natamycin [A07AA03], and amphotericin B [A07AA07]);</li>",
            "<li><strong>Antivirals:</strong> ATC class J05 <em>Antivirals for systemic use</em>;</li>",
            "<li><strong>Antituberculosis medicines:</strong> ATC class J04A <em>Drugs for the treatment of tuberculosis</em>;</li>",
            "<li><strong>Antimalarials:</strong> ATC class P01B <em>Antimalarials</em>.</li>",
            "</ul></p>",
            "<p>For the data currently displayed, antimicrobials are classified and the volume of AMU is calculated in DDDs according to the 2024 version of the <a href='https://atcddd.fhi.no/atc_ddd_index/' target='_blank' class='page-header-links'>ATC/DDD index</a>. The 2025 version of the <a href='https://iris.who.int/bitstream/handle/10665/382244/B09489-eng.xlsx' target='_blank' class='page-header-links'>WHO AWaRe classification</a> is used to categorize antibiotics into the respective AWaRe groups.</p>",
            "<p>A more detailed description of the GLASS methodology is available in previous <a href='https://www.who.int/initiatives/glass' target='_blank' class='page-header-links'>GLASS report</a> editions and in the <a href='https://iris.who.int/handle/10665/336215' target='_blank' class='page-header-links'>GLASS Methodology for Surveillance of National Antimicrobial Use</a>.</p>"
        ),
        class_name = "amuDescriptionMore"
    )

    tagList(
        tags$script(HTML(descriptionJS)),
        div(
            class = "d-flex page-container flex-lg-row flex-column", style = "padding-bottom: 80px; column-gap: 80px; row-gap: 40px;",
            div(
                style = "flex: 1 0 65%;",
                div(
                    class = "page-header-title",
                    "Global AMU data"
                ),
                div(
                    class = "page-header-description", style = "text-align: justify",
                    tags$span(class = "amuDescriptionMore")
                )
            ),
            div(
                class = "mt-lg-4",
                a(
                    class = "download-link", style = "width: 240px;",
                    href = "data/global/GLASS-AMU_2016-23_dataset.xlsx",
                    target = "_blank",
                    download = "GLASS-AMU_2016-23_dataset.xlsx",
                    type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
                    tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download GLASS-AMU dataset")
                    )
                )
            )
        ),
        div(class = "amc-nav-tabs", tabsetPanel(
            tabPanel("Country participation and data contextual", amu_country_data_ui(ns("country-data"))),
            tabPanel("Use by antimicrobial classes", AMU_Antimicrobial_Classes_UI(ns("am-classes"))),
            tabPanel("Antibiotic use by AWaRe", AMU_Use_By_Aware_UI(ns("aware"))),
            tabPanel("Antibiotic use by ATC3", AMU_Use_By_ATC3_UI(ns("atc3"))),
            tabPanel("Antibiotic use by route of administration", amu_use_roa_ui(ns("roa"))),
            tabPanel("Antimicrobial use by ATC4", amu_use_by_atc4_ui(ns("atc4")))
        ))
    )
}
