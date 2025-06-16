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

    descriptionJS_aware <- readmoreJSGeneration(
        init_text = "This section shows the use of antibiotics by AWaRe categories expressed as relative use (percentage) of each category as a proportion of the total antibiotic use. <strong>WHO introduced the AWaRe (Access, Watch, Reserve) classification in 2017</strong> as part of the WHO Model List of Essential Medicines (WHO EML), to guide the selection of antibiotics for common infections based on their spectrum of activity and their potential to contribute to antimicrobial resistance. In 2022, WHO complemented the classification with the <a href='https://iris.who.int/handle/10665/365237' target='_blank'>AWaRe antibiotic book</a>, which provides practical, evidence-based guidance on the empirical use of antibiotics listed in the WHO EML.<br>The AWaRe framework also underpins the only globally endorsed target for antibiotic use: that at least <strong>70% of antibiotics used globally belong to the WHO AWaRe Access group</strong> (the \\\"70% Access target\\\").<br>This section of the dashboard presents antibiotic use by AWaRe category. Use is first shown as the relative proportion (%) of each category over the total volume reported (Figure 1). It is then presented by CTA, either as a proportion of total antibiotic use (%) or as Defined Daily Doses (DDDs) per 1,000 inhabitants per day (DID), and displayed as CTA distribution (Figure 2) and by CTA (Figure 3). A time series covering the 2016-2023 period is provided at the bottom of the page. Any known data incompleteness or deviations from monitoring total use are described in the footnotes.",
        more_text = paste0(
            "WHO introduced the AWaRe (Access, Watch, Reserve) classification, in association with the WHO Model List of Essential Medicines (WHO EML), to assist CTAs in optimizing antibiotic use. Since its initial publication in 2017, the classification has been updated every two years, most recently in July 2023. Antibiotics are grouped into three main categories based on their impact on antimicrobial resistance and their activity against multidrug-resistant organisms:",
            "<ul>",
            "<li><b style='color:#53AF32;'>Access antibiotics</b> such as amoxicillin and amoxicillin/clavulanate, typically have a narrow spectrum of activity, are generally low-cost, have a good safety profile, and carry a low resistance potential. They are often recommended as first- or second-choice empiric treatments for common infections in the WHO AWaRe antibiotic book. At the 2024 UN General Assembly High-Level Meeting on AMR, countries committed to ensuring that Access antibiotics account for at least 70% of global antibiotic use by 2030.</li>",
            "<li><b style='color:#FFCC00;'>Watch antibiotics</b> such as ciprofloxacin and ceftriaxone, have a broader spectrum of activity and are generally more expensive. In the WHO AWaRe antibiotic book, they are recommended only as first-choice options for patients with more severe clinical presentations or for infections where pathogens are more likely to be resistant to Access antibiotics - such as upper urinary tract infections (UTIs). Limiting the use of Watch antibiotics to when they are truly necessary is a key target of antibiotic stewardship interventions.</li>",
            "<li><b style='color:#E30614;'>Reserve antibiotics</b> such as colistin and cefiderocol, are last-resort options used to treat multidrug-resistant infections. While essential Reserve antibiotics should be available in countries where multidrug-resistant organisms are prevalent, avoiding unnecessary or inappropriate use is a critical stewardship priority.</li>",
            "</ul>",
            "<br>The analysis presented here includes only substances classified as antibiotics , which are classified according to the ATC code and, where relevant, the route of administration. Since the AWaRe classification does not yet systematically associate Not Recommended antibiotics with ATC codes, all substances not classified as Access, Watch, or Reserve are grouped under \\\"<b style='color:#9A9A9A;'>Not Recommended or Not Classified</b>.\\\" <b style='color:#9A9A9A;'>Not Recommended or Not Classified</b> are combinations of broad-spectrum agents whose use is not supported by evidence or high-quality international guidelines and their use should be minimized."
        ),
        class_name = "amuAwareMore"
    )

    awareClasses <- c("Access" = "A", "Watch" = "W", "Reserve" = "R", "Not classified/Not recommended" = "N")
    sort_options <- c("Alphabetical", awareClasses)

    tagList(
        tags$script(HTML(descriptionJS_aware)),
        NEW_generate_amu_section_layout(
            id,
            "Use of antibiotics by AWaRe classification",
            summary = tags$span(class = "amuAwareMore"),
            plot_section_ui = tagList(
                amu_plot_layout(
                    ns("proportion_volume"),
                    with_switch = FALSE
                ),
                amu_plot_layout(
                    ns("distribution_plot"),
                    sort_options = c("Default", "Median"),
                    with_footnotes = TRUE
                ),
                amu_plot_layout(
                    ns("usage_plot"),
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
