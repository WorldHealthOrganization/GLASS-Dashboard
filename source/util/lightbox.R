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

infoLightboxBtn <- function(id, width = NULL) {
    btn <- img(
        src = "img/icons/info_icon.svg", class = "info-btn", style =
            if (!is.null(width)) {
                paste0("width: ", width, "px;", " height: ", width, "px;")
            }
    )
    lightboxBtn(id, btn)
}

lightboxBtn <- function(id, item) {
    htmltools::tagAppendAttributes(item,
        "data-bs-toggle" = "modal",
        "data-bs-target" = paste0("#", id)
    )
}

lightboxBody <- function(id, content, title = NULL) {
    div(
        class = "modal fade", id = id, tabindex = "-1", role = "dialog",
        div(
            class = "modal-dialog modal-lg", role = "document",
            div(
                class = "modal-content",
                div(
                    class = "modal-header",
                    tags$span(class = "modal-title", title),
                    HTML('<button type="button" class="close-times" data-bs-dismiss="modal" aria-label="Close">
                            <span class = "times-1"></span>
                            <span class = "times-2"></span>
                          </button>')
                ),
                div(
                    class = "topic-overview-binding modal-body",
                    content
                ),
                div(
                    class = "modal-footer",
                    tags$button(type = "button", class = "modal-close-btn btn btn-outline-dark", "data-bs-dismiss" = "modal", "Close")
                )
            )
        )
    )
}



lightboxPopupBody <- function(id, ns, content, title = NULL, session) {
    div(
        class = "modal fade", id = id, tabindex = "-1", role = "dialog",
        div(
            class = "modal-dialog modal-lg", role = "document",
            div(
                class = "modal-content",
                div(
                    class = "modal-header",
                    tags$span(class = "modal-title", title),
                    HTML('<button type="button" class="close-times" data-bs-dismiss="modal" aria-label="Close">
                            <span class = "times-1"></span>
                            <span class = "times-2"></span>
                          </button>')
                ),
                div(
                    class = "topic-overview-binding modal-body",
                    content
                ),
                div(
                    class = "modal-footer footerBtn",
                    fluidRow(
                        actionButton(inputId = ns("cancel"), label = "Cancel", class = "modal-close-btn btn btn-outline-dark btn", "data-bs-dismiss" = "modal"),
                        actionButton(ns("confirm"), label = "Generate report", style = "width: min-content;", class = "modal-confirm-btn btn btn-outline-dark btn")
                    ),
                    fluidRow(
                        style = "text-align: right;",
                        p(style = "padding-right: 0;", tags$i("Please consider the environment before printing this report."))
                    )
                )
            )
        )
    )
}
