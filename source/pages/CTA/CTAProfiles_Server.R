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

CTAProfiles_Server <- function(id, activated) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        source("source/pages/CTA/AMU_module/AMU_module_server.R")
        source("source/pages/CTA/AMU_module/AMU_module_ui.R")
        source("source/pages/CTA/AMR_module/AMR_module_server.R")
        source("source/pages/CTA/AMR_module/AMR_module_ui.R")
        source("source/pages/CTA/AMR_module/data_fetching/cta_data.R")

        ctaSelect <- reactive({
            input$cta_select
        })

        isAMR <- reactive({
            !is.null(input[["model-select"]]) && input[["model-select"]]
        })

        amrDataAvailable <- reactive({
            req(ctaSelect())

            isAvailable <- get_data_availability(ctaSelect())
            return(isAvailable)
        })

        amcDataAvailable <- reactive({
            req(ctaSelect())
            res <- (ctaSelect() %in% data_AMU$COUNTRY) | (ctaSelect() %in% amu_summary$COUNTRY)
            return(res)
        })


        getOverviewMap <- function(selectedCTA) {
            df <- EI_Countrydta %>%
                mutate(var = ifelse(Iso3 == selectedCTA, "Selected", "Not selected")) %>%
                rename("iso3" = "Iso3") %>%
                select(iso3, var)

            colours <- c("#F1F1F1", g_primaryColour)

            finalmap <- whomap(df,
                colours = colours,
                legend.pos = "none",
                water.col = "white",
                na.col = "#F1F1F1",
                line.width = 0.25
            )

            return(finalmap)
        }

        getOverviewInfo <- function(df) {
            enrollmentAMCData <- as.Date(
                df$EnrollmentDateAMC,
                format = "%d/%m/%Y"
            )
            enrollmentAMRData <- as.Date(
                df$EnrollmentDateAMR,
                format = "%d/%m/%Y"
            )

            glassAMCEnrollmentYear <- year(enrollmentAMCData)
            glassAMREnrollmentYear <- year(enrollmentAMRData)

            cta_title <- if (input$cta_select != "XKX") {
                df$CountryTerritoryArea
            } else {
                # insert the superscript for Kosovo, immediately after the name and before the parentheses
                "Kosovo<sup>[1]</sup> (in accordance with UN Security Council resolution 1244 (1999))"
            }

            tagList(
                div(
                    class = "table-box-info",
                    div(
                        span(class = "info-label", "Country, Territory, Area:"),
                        HTML(
                            cta_title
                        )
                    ),
                    div(
                        span(class = "info-label", "WHO Region:"),
                        df$WHORegionName
                    ),
                    div(
                        span(
                            class = "info-label",
                            "Income group (June 2022, World Bank):"
                        ),
                        names(filter_income)[
                            filter_income == df$IncomeWorldBankJune2023
                        ]
                    ),
                    div(
                        span(
                            class = "info-label",
                            "GLASS-AMU enrollment year:"
                        ),
                        ifelse(
                            !is.na(glassAMCEnrollmentYear),
                            glassAMCEnrollmentYear,
                            "Not enrolled"
                        )
                    ),
                    div(
                        span(
                            class = "info-label",
                            "GLASS-AMR enrollment year:"
                        ),
                        ifelse(
                            !is.na(glassAMREnrollmentYear),
                            glassAMREnrollmentYear,
                            "Not enrolled"
                        )
                    )
                ),
                div(
                    class = "data-availability-section",
                    div(
                        class = "section-header",
                        "Data Availability",
                        infoLightboxBtn(ns("data-availability"))
                    ),
                    div(
                        class = "d-flex flex-wrap",
                        div(
                            class = "col-6",
                            "GLASS-AMU:",
                            ifelse(amcDataAvailable(), "Yes", "No")
                        ),
                        div(
                            class = "col-6",
                            "GLASS-AMR:",
                            ifelse(amrDataAvailable(), "Yes", "No")
                        )
                    )
                )
            )
        }

        # Outputs --------------------------------------------------------------

        output[["main-filters"]] <- renderUI({
            div(
                class = "filters-bar filters-bar-cta white-text align-items-center",
                selectInput(
                    ns("cta_select"),
                    "Country, Territory or Area",
                    filter_ctas
                )
            )
        })

        output[["cta-overview"]] <- renderUI({
            req(input$cta_select)

            df <- EI_Countrydta %>% filter(Iso3 == input$cta_select)

            if (input$cta_select != "XKX") {
                finalmap <- getOverviewMap(input$cta_select)
                plotArea <- renderPlot(finalmap, height = 480)
            } else {
                plotArea <- tagList(
                    div(
                        class = "d-flex align-self-end", style = "margin-bottom: 50px; padding: 30px 60px 90px",
                        div(
                            style = "margin-right: 5px",
                            tags$sup(
                                "[1]"
                            )
                        ),
                        tags$span(
                            "All references to Kosovo should be understood to be in the context of the United Nations Security Council resolution 1244 (1999)."
                        )
                    )
                )
            }
            div(
                class = "map-container d-flex flex-wrap", style = "min-height: 600px; padding: 30px 0",
                div(
                    class = "col-6 d-flex",
                    plotArea
                ),
                div(
                    class = "col-6 d-flex flex-column", style = "padding: 30px 60px 90px",
                    getOverviewInfo(df)
                )
            )
        })

        output[["model-filters"]] <- renderUI({
            tagList(
                div(class = "model-select-label", "Choose CTA profile"),
                div(
                    class = "filter-container",
                    div(
                        class = "material-switch-input d-flex",
                        tags$div(
                            class = "model-switch-label",
                            span(class = "label-title text-right", "AMU"),
                            span(class = "label-subtitle", "Antimicrobial use")
                        ),
                        materialSwitch(
                            inputId = ns("model-select"),
                            value = FALSE,
                            label = tags$div(
                                class = "model-switch-label",
                                span(class = "label-title", "AMR"),
                                span(
                                    class = "label-subtitle",
                                    "Antibiotic resistance"
                                )
                            ),
                            right = TRUE
                        ),
                    )
                )
            )
        })

        output[["download-cta-pdf"]] <- renderUI({
            hasData <- ifelse(isAMR(), yes = amrDataAvailable(), no = amcDataAvailable())

            div(
                class = "ms-auto",
                div(
                    class = "d-flex flex-column",
                    if (!hasData || isAMR()) {
                        div()
                    } else {
                        downloadLink(ns("amc_module-cta_amc_dl_pdf"),
                            class = "download-link",
                            label = tags$span(
                                tags$img(src = "img/icons/download_white.svg"),
                                tags$span(class = "download-text", "Download CTA AMU report")
                            )
                        )
                    }
                )
            )
        })



        output[["cta-profile-content"]] <- renderUI({
            div(
                if (!is.null(input[["cta_select"]]) && !is.null(input[["model-select"]]) && input[["model-select"]]) {
                    shiny::validate(
                        errorClass = "no-data-plot overall",
                        need(
                            {
                                amrDataAvailable()
                            },
                            "No data available"
                        )
                    )
                    AMR_module_ui(ns("amr_module"))
                } else {
                    shiny::validate(errorClass = "no-data-plot overall", need(amcDataAvailable(), "No data available"))
                    AMU_module_ui(ns("amc_module"))
                }
            )
        })




        # Activate CTA modules on page load -----------------------------------------------------------


        obs <- observeEvent(activated(), {
            req(activated())
            message("Switching to CTA profiles and activating module(s)...")

            AMR_module_server("amr_module", ctaSelect, isAMR, amrDataAvailable)
            AMU_module_server("amc_module", ctaSelect)

            # destroy observeEvent after activation
            obs$destroy()
        })
    })
}
