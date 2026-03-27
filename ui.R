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



jscode <- "shinyjs.getScreenWidthFunc = function(params) {Shiny.onInputChange('GetScreenWidth', screen.width); Shiny.onInputChange('GetWindowWidth', window.innerWidth); Shiny.onInputChange('GetDevicePixelRatio', window.devicePixelRatio);}"



createNavigation <- function(navPages, homePage) {
    navs <- lapply(1:length(navPages), function(x) {
        name <- names(navPages)[x]
        id <- navPages[[x]]

        div(
            id = sprintf("nav-%s", id), class = sprintf("header-link%s", ifelse(id == homePage, " active", "")),
            tags$a(href = paste0("#!/", id), name)
        )
    })

    tags$div(
        class = "header-links",
        navs
    )
}



createFooter <- function() {
    tags$footer(
        div(
            class = "footer-container",
            div(
                class = "footer-sections flex-lg-row flex-column justify-content-between",
                div(
                    class = "col-lg-4",
                    div(
                        class = "footer-section",
                        tags$a(
                            class = "footer-link", href = "https://www.who.int/initiatives/glass", target = "_blank",
                            "Global Antimicrobial Resistance and Use Surveillance System (GLASS)"
                        )
                    ),
                ),
                div(
                    class = "col-lg-4 col-xxl-3 offset-xxl-1",
                    div(
                        class = "footer-section",
                        div(
                            style = "text-align: right;",
                            HTML("Powered by <a class='footer-link' href='https://www.epi.group/' target='_blank'>Epi</a>")
                        )
                    )
                )
            ),
            div(
                class = "footer-bottom d-flex flex-lg-row align-items-lg-end flex-column justify-content-between",
                div(
                    class = "col-lg-4 footer-branding",
                    tags$a(
                        href = "https://www.who.int/", target = "_blank",
                        tags$img(src = "img/icons/WHO_Logo_White.svg"),
                    )
                ),
                div(
                    class = "col-lg-4 col-xxl-3 offset-xxl-1 footer-legal",
                    div(
                        HTML(
                            "&copy; 2024 WHO"
                        )
                    ),
                    div(
                        HTML(
                            "<a class='footer-link' href='https://www.who.int/about/policies/privacy' target='_blank'>
                                    Privacy legal notice
                                 </a>"
                        )
                    )
                )
            )
        )
    )
}



shinyUI(
    bootstrapPage(
        tags$head(
            title = "WHO GLASS Dashboard",
            useShinyjs(),
            # Google Fonts required
            HTML(
                '<link rel="preconnect" href="https://fonts.gstatic.com">
                 <link href="https://fonts.googleapis.com/css2?family=Open+Sans:ital,wght@0,300;0,400;0,600;0,700;0,800;1,300;1,400;1,600;1,700;1,800&display=swap" rel="stylesheet">'
            ),
            # fontawesome 5
            tags$style(
                "@import url(https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.7.2/css/all.min.css);"
            ),
            tags$link(rel = "stylesheet", type = "text/css", href = "bootstrap/css/bootstrap.min.css"),
            tags$link(rel = "stylesheet", type = "text/css", href = "css/main.css"),
            tags$link(rel = "stylesheet", type = "text/css", href = "css/nprogress.css"),
            tags$script(src = "js/nprogress.js"),
            tags$script(src = "js/main.js"),
            tags$script(src = "bootstrap/js/bootstrap.bundle.min.js"),
            extendShinyjs(text = jscode, functions = c("getScreenWidthFunc"))
        ),
        tags$body(
            div(
                id = "header", tags$header(div(
                    class = "header-container",
                    id = "header",
                    tags$a(
                        href = "#!/",
                        class = "branding",
                        tags$img(src = "img/icons/WHO_Logo.svg"),
                    )
                )),
                createNavigation(g_nav_pages, "home")
            ),
            HTML("<main>"),
            router,
            HTML("</main>"),
            createFooter(),
            div(id = "report-modal")
        )
    )
)
