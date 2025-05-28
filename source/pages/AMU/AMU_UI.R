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
        init_text = "This dashboard shows the national data on antimicrobial use - AMU (previously antimicrobial consumption - AMC) for 2016 - 2022, reported to GLASS by participating Countries, Territories, and Areas (CTAs). Firstly, the dashboard provides an overview of the CTAs enrolled in GLASS-AMU by the end of 2023 and the characteristics of their data reported for each year. Secondly, the dashboard summarizes the national AMU as total use by antimicrobial classes and then focuses on antibiotic use by AWaRe, antibiotic subclass (ATC3 and ATC4 levels) and route of administration. AMU can be shown individually by year and country and as 2016-2022 time series for a maximum of five selected countries. The 2016-2022 national AMU dataset and corresponding country data contextual information can be downloaded by clicking on <strong>'Download GLASS-AMU dataset'</strong> (top right corner of this page). Individual images and underlying data can be downloaded by clicking on <strong>'Download image'</strong> and <strong>'Download data'</strong> in each section.",
        more_text = "<strong>GLASS AMU methodology</strong> - Antimicrobials are classified according to the Anatomical Therapeutic Chemical (ATC) classification system, and the volume of use is expressed as Defined Daily Doses (DDDs) per 1000 inhabitants per day (DID) and relative use (%). The use is reported for the total care (community and hospital level and public and private sector, aggregated) unless indicated in the footnotes. The data covers one calendar year. The national population is obtained from the <a class = 'page-header-links' href='https://population.un.org/wpp/' target='_blank'>World Population Prospects 2024</a> (Total Population, as of 1 July) and adjusted by the level of coverage of the surveillance system indicated by the CTA (if below 95%). To get the use of antibiotics by AWaRe categories, the <a class = 'page-header-links' href='https://www.who.int/publications/i/item/WHO-MHP-HPS-EML-2023.04' target='_blank'>2023 version of the AWaRe classification</a> is applied. A detailed description of GLASS methods is provided in previous <a class = 'page-header-links' href='https://www.who.int/publications/i/item/9789240062702' target='_blank'>GLASS report</a> editions and in the <a class = 'page-header-links' href = 'https://www.who.int/publications/i/item/9789240012639' target = '_blank'>'GLASS methodology for surveillance of national antimicrobial use'</a>.",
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
                    href = "data/global/GLASS-AMU_2016-2022_dataset.xlsx",
                    target = "_blank",
                    download = "GLASS-AMU_2016-22_dataset.xlsx",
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
