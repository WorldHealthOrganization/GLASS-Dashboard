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

AMU_Use_By_Aware_UI <- function(id) {
    ns <- NS(id)

    discriptionJS_aware <- readmoreJSGeneration(
        init_text = "This section shows the use of antibiotics (ATC classes J01, A07AA, P01AB) by AWaRe categories for one year or as a time series over the 2016-2022 period. The use is expressed as relative use (percentage) of each category as a proportion of the total antibiotic use or as Defined Daily Doses (DDDs) per 1000 inhabitants per day (DID). Substances not assigned to an AWaRe category are classified as 'Not classified/not recommended'. Any known incompleteness of data or deviation from monitoring of total use is described in the footnotes.",
        more_text = paste0(
            "WHO introduced the AWaRe classification as part of the 2017 update of the WHO Model List of Essential Medicines (EML) to assist CTAs in optimizing their antibiotic use.  Antibiotics are classified into three main groups - Access, Watch and Reserve - according to their impact on antimicrobial resistance and activity against multidrug-resistant organisms. WHO proposes a target of at least 60% of total national antibiotic use being Access group antibiotics (GPW13 Target 4 b).",
            "<br><br><b style='color:#53AF32;'>Access</b> antibiotics such as amoxicillin and amoxicillin/clavulanate have a narrow spectrum of activity, usually a low price, a good safety profile and low resistance potential. They are often recommended as empiric first- or second-choice treatment options for common infections in the WHO AWaRe antibiotic book.",
            "<br><b style='color:#FFCC00;'>Watch</b> antibiotics such as ciprofloxacin and ceftriaxone are broader spectrum antibiotics, generally with higher price and are recommended in the WHO AWaRe antibiotic book only as first-choice options for patients with more severe clinical presentations or for infections where the causative pathogens are more likely to be resistant to Access antibiotics, such as upper urinary tract infections (UTIs). Watch antibiotics are key targets for antibiotic stewardship interventions.",
            "<br><b style='color:#E30614;'>Reserve</b> antibiotics such as colistin and cefiderocol are last-choice antibiotics used to treat multidrug-resistant infections. Avoiding unnecessary and inappropriate use of Reserve antibiotics is a key antibiotic stewardship priority."
        ),
        class_name = "amuAwareMore"
    )

    awareClasses <- c("Access" = "A", "Watch" = "W", "Reserve" = "R", "Not classified/Not recommended" = "N")
    sort_options <- c("Alphabetical", awareClasses)

    tagList(
        tags$script(HTML(discriptionJS_aware)),
        NEW_generate_amu_section_layout(
            id,
            "Use of antibiotics by AWaRe classification",
            summary = tags$span(class = "amuAwareMore"),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("proportion_volume"),
                    "Fig. 1. Proportion of the volume of antibiotics reported",
                    with_switch = FALSE
                ),
                amu_plot_layout(
                    ns("distribution_plot"),
                    "Fig. 2. Distribution of antibiotic use by AWaRe classification",
                    sort_options = c("Alphabetical")
                ),
                amu_plot_layout(
                    ns("usage_plot"),
                    "Fig. 3. Antibiotic use by AWaRe classification",
                    sort_options = sort_options,
                    with_legend = TRUE,
                    with_footnotes = TRUE
                )
            )
        ),
        generate_amu_section_layout(
            ns("time_series"), "Time series of antibiotic use by AWaRe",
            HTML(
                "<p>Users can select one of the AWaRe categories at a time and a maximum of 5 CTAs. Any disruptions in the line indicate incomparability across years due to changes in the national data collection system. The footnotes describe any known incompleteness of data or deviation from monitoring total use.</p>"
            ),
            AMU_time_series_plot_ui(ns("time_series"))
        )
    )
}
