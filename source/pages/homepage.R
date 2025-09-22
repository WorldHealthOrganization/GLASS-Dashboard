# Code developed by Epi-interactive -----------------------------------------------------------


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


# ---------------------------------------------------------------------------------------------


homepage_UI <- function(id = "") {
    ns <- NS(id)

    getEnrolledLegends <- function() {
        enrolled_map_legend <- generateHorizontalLegends(
            c(g_enrolledColours,
                "#FFFFFF" = "Not enrolled", "#BFBFBF" = "Not applicable"
            ),
            hasOutline = c(F, F, F, T, T)
        )

        return(enrolled_map_legend)
    }

    tagList(
        div(
            class = "home-page",
            div(
                class = "hero-container d-flex",
                div(
                    class = "col-12 col-md-6 me-0 me-md-2 me-lg-5",
                    tags$h1(
                        class = "hero-title",
                        "GLASS dashboard"
                    ),
                    div(
                        style = "margin-bottom: 35px; text-align: justify",
                        tags$p(
                            "The GLASS dashboard presents global antimicrobial use (AMU) and resistance (AMR) data for countries, territories, and areas (CTAs) that were enrolled in GLASS by the end of 2024, by means of interactive visualisations. CTA profiles for AMR and AMU are also provided. Dashboards are optimised for use in Google Chrome."
                        ),
                        tags$p(
                            "All figures and underlying data are downloadable."
                        ),
                        tags$p(
                            "Further information about GLASS can be found in the link below. The link also provides access to comprehensive pdf GLASS reports for previous years."
                        ),
                        tags$p(tags$strong(
                            "Last updated on 10 September 2025, with 2016- 2023 data (submitted by end of 2024)"
                        ))
                    ),
                    tags$a(
                        class = "hero-button",
                        href = "https://www.who.int/initiatives/glass",
                        target = "_blank",
                        "Go to WHO Global Antimicrobial Resistance and Use Surveillance System (GLASS)"
                    )
                ),
                div(
                    class = "col-6 d-none d-md-flex align-items-center justify-content-center",
                    tags$img(
                        class = "img-fluid",
                        style = "max-height: 360px",
                        src = "img/GLASS_Logo.svg"
                    )
                )
            ),
            div(
                class = "cards-container d-flex flex-lg-row flex-column align-items-stretch",
                div(
                    class = "col-lg-4",
                    div(
                        class = "explore-card",
                        div(
                            div(
                                class = "explore-card-title",
                                "Global AMU data"
                            ),
                            div(class = "explore-card-description", )
                        ),
                        div(
                            class = "explore-card-action",
                            tags$a(
                                class = "explore-card-button",
                                href = "#!/amu",
                                "Explore"
                            )
                        )
                    )
                ),
                div(
                    class = "col-lg-4",
                    div(
                        class = "explore-card",
                        div(
                            div(
                                class = "explore-card-title",
                                "Global AMR data"
                            ),
                            div(class = "explore-card-description", )
                        ),
                        div(
                            class = "explore-card-action",
                            tags$a(
                                class = "explore-card-button",
                                href = "#!/amr",
                                "Explore"
                            )
                        )
                    )
                ),
                div(
                    class = "col-lg-4",
                    div(
                        class = "explore-card",
                        div(
                            div(
                                class = "explore-card-title",
                                "Country, territory or area profiles"
                            ),
                            div(class = "explore-card-description", )
                        ),
                        div(
                            class = "explore-card-action",
                            tags$a(
                                class = "explore-card-button",
                                href = "#!/cta-profiles",
                                "Explore"
                            )
                        )
                    )
                )
            ),
            div(
                class = "map-container",
                div(
                    class = "section-head",
                    "Countries, territories, and areas enrolled in GLASS-AMR and/or GLASS-AMU by end of 2024"
                ),
                div(class = "col-7"),
                div(
                    tagList(
                        div(
                            class = "d-flex justify-content-center mt-5 flex-column flex-lg-row align-items-end",
                            getEnrolledLegends()
                        ),
                        div(
                            class = "d-flex map-area",
                            # this map can be re-generated by running the R script: source/preprocessing/preprocessing.R
                            tags$img(
                                src = "data/AMR/enrollment_map_2024.svg",
                                height = 600,
                                width = "100%",
                                alt = "World map showing countries, territories, and areas enrolled in GLASS-AMR and/or GLASS-AMU by end of 2023"
                            )
                        )
                    )
                )
            )
        )
    )
}


# Home page server --------------------------------------------------------


# Note that this server is effectively window dressing currently.
# Leaving it in on the chance that we need to re-introduce some dynamic behaviour to the homepage.
homepage_Server <- function(id = "") {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns
        }
    )
}
