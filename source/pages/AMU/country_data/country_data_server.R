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

amu_country_data_server <- function(id) {
    source("source/util/amu_utils.R")
    source("source/pages/AMU/AMU_figs/AMU_table.R")
    source("source/pages/AMU/AMU_figs/AMU_map.R")

    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        output$country_data_filters_bar <- renderUI({
            generateFilterBar(
                ns,
                primary_filters = c("year", "region"),
                has_switch = FALSE
            )
        })

        inputsReady <- reactive({
            (!is.na(input$year_select) && !is.na(input$region_select))
        })

        country_data <- EI_Countrydta %>% mutate(EnrollmentYearAMC = substr(EnrollmentDateAMC, nchar(EnrollmentDateAMC) - 3, nchar(EnrollmentDateAMC)))

        country_filtered <- reactive({
            req(inputsReady())
            country_data %>%
                filter(input$region_select == "All" | WHORegionName == input$region_select)
        })

        numberOfEnrolledCountries <- reactive({
            req(inputsReady())
            country_filtered() %>%
                filter(EnrolledAMC == "Yes" & EnrollmentYearAMC <= (max(g_yearRange) + 1)) %>%
                count()
        })

        table_data <- reactive({
            req(inputsReady())
            amu_table(amu_summary, country_filtered(), input$year_select)
        })

        numberOfIso3 <- function() {
            amc_data_by_year <- data_AMU %>% filter(YEAR == input$year_select)
            amu_summary_by_year <- amu_summary %>% filter(YEAR == input$year_select)

            new_country_data <- country_filtered() %>%
                mutate(
                    EnAMC = (!is.na(EnrolledAMC) & EnrolledAMC == "Yes" & EnrollmentYearAMC <= (max(g_yearRange) + 1)),
                    amcData = (Iso3 %in% amc_data_by_year$COUNTRY | Iso3 %in% amu_summary_by_year$COUNTRY)
                )

            filteredNum <- new_country_data %>% filter(EnAMC & amcData)

            length(unique(filteredNum$Iso3))
        }

        output$newText <- renderUI({
            req(inputsReady())

            div(
                tags$strong(numberOfEnrolledCountries()),
                "Countries, territories, and areas (CTA) were enrolled in GLASS-AMU by end of 2023 in the selected Region, and ",
                tags$strong(numberOfIso3()),
                "reported AMU data for ",
                tags$strong(input$year_select),
                tags$br(), tags$br(),
                "Comprehensive CTA profiles for AMU are accessible in the ", tags$a(href = "#!/cta-profiles", class='page-header-links', "CTA profiles section."),
            )
        })


        # -------- MAP --------

        output$plot_amu_dl_map_img <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_map_", as.numeric(Sys.time()), ".png"))
            },
            content = function(con) {
                fig <- amu_map(max(filter_years), input$region_select, isDtDl = FALSE)
                g_whomapImageDownloader(fig, whoLegends = NULL, plotTitle = "Global AMU Map", filters = NULL, con, width = 1000, height = 600, isAMC = TRUE)
            }
        )

        output$plot_amu_dl_map_data <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_map_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- amu_map(max(filter_years), input$region_select, isDtDl = TRUE) %>%
                    select(Iso3, CountryTerritoryArea, WHORegionName, Label)

                amc_data_dl_helper(con, dat, input)
            }
        )

        output$amu_map <- renderUI({
            req(inputsReady())
            enrolledMap <- amu_map(input$year_select, input$region_select)

            downloads <- div(
                class = "gap-2 mt-3 mt-md-0",
                # image
                downloadLink(ns("plot_amu_dl_map_img"),
                    class = "download-link", style = "width: 150px;",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download image")
                    )
                ),
                # data
                downloadLink(ns("plot_amu_dl_map_data"),
                    class = "download-link", style = "width: 150px;",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download data")
                    )
                )
            )

            getEnrolledLegends <- function() {
                enrolled_map_legend <- generateHorizontalLegends(
                    c(
                        "#00205C" = "Enrolled and data provided", "#3399FF" = "Enrolled but no data provided",
                        "#FFFFFF" = "Not enrolled", "#BFBFBF" = "Not applicable"
                    ),
                    hasOutline = c(F, F, T, T)
                )

                return(enrolled_map_legend)
            }

            tagList(
                downloads,
                div(
                    class = "d-flex justify-content-center mt-5 flex-column flex-lg-row align-items-end",
                    getEnrolledLegends()
                ),
                div(
                    class = "d-flex map-area",
                    renderPlot(enrolledMap, height = 600)
                )
            )
        })


        # ------- TABLE -------

        output$plot_amu_dl_table_data <- downloadHandler(
            filename = function() {
                return(paste0("plot-amu_Contextual_information_", as.numeric(Sys.time()), ".csv"))
            },
            content = function(con) {
                dat <- table_data()

                # 'Country','Sources of data','Health level','Health sector','Population coverage (%)','Antibiotics (A07AA, J01, P01AB)','Antifungal and antimycotics (D01B, J02)','Antivirals (J05)','Drugs for the treatment of tuberculosis (J04A)','Antimalarials (P01B)','Data completeness disclaimer'
                amc_data_dl_helper(con, dat, input)
            }
        )

        output$amu_table <- renderUI({
            req(inputsReady())
            data <- table_data() %>% amu_table_handle_disclaimer()

            options <- list(
                dom = "t",
                scrollY = "300px",
                scroller = TRUE,
                paging = FALSE,
                ordering = FALSE,
                searching = FALSE,
                columnDefs = list(list(className = "dt-left", targets = 0:3))
            )

            sketch <- htmltools::withTags(table(
                class = "display",
                thead(
                    tr(
                        th(width = "30%", "Country"),
                        th(width = "30%", "Type of data"),
                        th(width = "20%", HTML("Health <sup>a,b</sup>")),
                        th(width = "20%", "Population coverage (%)")
                    )
                )
            ))

            table_footer <- "<i>
                <sup>a</sup> <b>Healthcare level:</b> Com=Community; Hos=Hospital; Tot=community and hospital aggregated; Cos,Hos= community and hospital disaggregated
                <br>
                <sup>b</sup> <b>Healthcare sector:</b> Pub=Public; Priv=Private; Tot=public and private aggregated; Pub, Priv=public and private disaggregated.
                </i>" %>% HTML()

            downloads <- div(
                class = "gap-2 mt-3 mt-md-0",
                # data
                downloadLink(ns("plot_amu_dl_table_data"),
                    class = "download-link", style = "width: 150px;",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download data")
                    )
                )
            )


            tagList(
                downloads,
                div(
                    class = "context-info-table map-table map-table-solo-font",
                    datatable(
                        data,
                        options = options,
                        rownames = FALSE,
                        selection = "none",
                        width = "100%",
                        height = "auto",
                        container = sketch,
                        escape = FALSE
                    ),
                    table_footer
                )
            )
        })
    })
}
