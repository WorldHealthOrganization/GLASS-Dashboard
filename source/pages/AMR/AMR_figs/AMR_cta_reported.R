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


# Supporting variables for legend
cta_reported_legend_category <- c(
    "Enrolled in GLASS-AMR and reported data", "Enrolled in GLASS-AMR", "Not enrolled in GLASS-AMR"
)
names(cta_reported_legend_category) <- c(g_primaryColour, g_tertiaryColour, g_quaternaryColour)
legendElements <- generateHorizontalLegends(cta_reported_legend_category)


# UI module component -------------------------------------------------------------------------


cta_reported_ui <- function(id) {
    ns <- NS(id)

    # Main UI structure
    div(
        id = "plot-cta-reported", class = "map-container", style = "padding-bottom: 100px",
        div(class = "section-head", "Numbers of CTAs reporting data to GLASS-AMR"),
        div(
            class = "d-flex flex-md-row flex-column mb-3",
            div(
                class = "col-md-8", style = "text-align: justify",
                "Countries, territories, and areas (CTAs) enrolled in GLASS-AMR, and CTAs reporting bacterial identification results or antibiotic susceptibility test results for \u2265 80% for bacteriologically confirmed infections each year."
            ),
            div(
                class = "offset-md-1 col-md-3 d-flex flex-column gap-2 mt-3 mt-md-0",
                downloadLink(ns("dl-img"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download image")
                    )
                ),
                downloadLink(ns("dl-data"),
                    class = "download-link",
                    label = tags$span(
                        tags$img(src = "img/icons/download.svg"),
                        tags$span(class = "download-text", "Download data")
                    )
                )
            )
        ),
        div(
            class = "amr-filter",
            selectizeInput(ns("region-select"),
                label = "Region",
                choices = g_glassRegions,
                selected = "All"
            ),
            div(
                class = "mt-5",
                legendElements
            )
        ),
        uiOutput(ns("amr_cta_reported_wrapper")) |> g_Spinner()
    )
}


# Server module component ---------------------------------------------------------------------


cta_reported_server <- function(id) {
    moduleServer(
        id,
        function(input, output, session) {
            ns <- session$ns


            # Reactives -----------------------------------------------------------------------------------


            cta_reported_data <- reactive({
                selected_region <- input[["region-select"]]
                xm_get_cta_reported_data(region = selected_region)
            })


            # UI Elements ---------------------------------------------------------------------------------


            output[["amr_cta_reported"]] <- renderPlotly({
                req(input[["region-select"]])
                req(cta_reported_data())

                selected_region <- input[["region-select"]]
                amr_cta_reported_chart(cta_reported_data(), selected_region,
                    windowWidth = screenDims$windowWidth
                )
            })

            output[["amr_cta_reported_wrapper"]] <- renderUI({
                div(
                    style = "height: 1000px;",
                    plotlyOutput(ns("amr_cta_reported"), height = "100%")
                )
            })


            # Download handlers ---------------------------------------------------------------------------


            download_title <- "Numbers of CTAs reporting data to GLASS-AMR"

            output[["dl-data"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    return(sprintf("%s_%s.csv", download_title, selected_region))
                },
                content = function(con) {
                    baseData <- cta_reported_data()
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]

                    reportedBCI_graph_data <- cta_reported_data() |>
                        xm_process_cta_reported_data(mapping = "BCI") |>
                        dplyr::rename(
                            "Total CTAs" = "Total",
                            "CTAs enrolled in GLASS AMR" = "Enrolled",
                            "CTAs reporting at least one BCI" = "Reported"
                        )


                    bciFor80_graph_data <- cta_reported_data() |>
                        xm_process_cta_reported_data(mapping = "AST") |>
                        dplyr::select(Year, Reported) |>
                        dplyr::rename("CTAs with AST for >=80% of BCIs" = "Reported")

                    dl_data <- reportedBCI_graph_data %>% merge(bciFor80_graph_data, by = ("Year"))

                    filters <- list(
                        "Region" = selected_region
                    )

                    # final re-ordering of columns
                    dl_data <- dl_data |>
                        dplyr::select(Year, "Total CTAs", "CTAs enrolled in GLASS AMR", "CTAs reporting at least one BCI", "CTAs with AST for >=80% of BCIs")

                    data_dl_helper(con, dl_data, filters = filters)
                }
            )

            output[["dl-img"]] <- downloadHandler(
                filename = function() {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    return(sprintf("%s_%s.zip", download_title, selected_region))
                },
                content = function(con) {
                    selected_region <- names(g_glassRegions)[g_glassRegions == input[["region-select"]]]
                    windowWidth <- screenDims$windowWidth

                    fig <- amr_cta_reported_chart(
                        cta_reported_data(),
                        selected_region,
                        windowWidth = windowWidth,
                        download = TRUE,
                        con = con,
                        legendCategory = cta_reported_legend_category,
                        dlTitle = download_title
                    )
                },
                contentType = "application/zip"
            )

            return(reactive({
                list("legend" = legendElements)
            }))
        }
    )
}
