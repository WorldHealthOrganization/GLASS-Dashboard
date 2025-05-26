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


server <- function(input, output, session) {
    # Suppress warnings to keep the console quieter during local development
    options(warn = -1)

    # Set up functionality to bind screen width to a reactive input value
    js$getScreenWidthFunc()

    # Whenever the window width changes, assign this into screenDims object to assist with chart export and plot generation
    observe({
        req(input$GetWindowWidth)
        screenDims$windowWidth <- input$GetWindowWidth
    })

    observe({
        req(input$GetDevicePixelRatio)
        screenDims$devicePixelRatio <- input$GetDevicePixelRatio
    })

    # When available, set the url host and pathname into g_serverInfo to assist with chart export later
    observe({
        g_serverInfo$host <- session$clientData$url_hostname
        g_serverInfo$path <- session$clientData$url_pathname
    })



    # Set up navigation observer ----------------------------------------------


    # When the page changes, update the navigation style so that the 'active' page link is highlighted
    observeEvent(get_page(), {
        shinyjs::runjs(sprintf("updateNavigationStyle('%s')", get_page()))

        # When the page changes, if it is one of amu / amr / cta-profiles then 'activate' the module
        switch(get_page(),
            "amu" = {
                amu_activated(TRUE)
            },
            "amr" = {
                amr_activated(TRUE)
            },
            "cta-profiles" = {
                cta_activated(TRUE)
            }
        )
    })



    # Set up page modules and router functionality ----------------------------


    # tracking first page access to prevent reactives from loading before the page is accessed
    amu_activated <- reactiveVal(FALSE)
    amr_activated <- reactiveVal(FALSE)
    cta_activated <- reactiveVal(FALSE)


    homepage_Server()
    AMU_Server("amu", amu_activated)
    AMR_Server("amr", amr_activated)
    CTAProfiles_Server("cta-profiles", cta_activated)

    # Activate the router
    router_server(root_page = "home")
}
