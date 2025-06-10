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

amu_aware_proportion_data <- function(filtered_data) {
    total_DDD <- sum(filtered_data$DDD)

    filtered_data <- filtered_data %>%
        group_by(AWR_NAME) %>%
        summarise(
            DDD = sum(DDD),
            .groups = "drop"
        ) %>%
        mutate(
            percentage = DDD / total_DDD * 100
        ) %>%
        arrange(percentage) %>%
        rename("Percentage (%)" = percentage) %>%
        mutate(COLOR = case_when(
            AWR_NAME == "Access" ~ "#53AF32",
            AWR_NAME == "Watch" ~ "#FFCC00",
            AWR_NAME == "Reserve" ~ "#E30614",
            AWR_NAME == "Not classified/Not recommended" ~ "#9A9A9A"
        ))

    return(filtered_data)
}

amu_aware_proportion_plot <- function(tmpDF, hasLegend = FALSE, isDownload = FALSE, isPDF = FALSE) {

    tmpDF <- tmpDF %>%
        mutate(
            hovertext = getHoverTemplate(
                AWR_NAME,
                sprintf("Percentage: %.2f%% (%s DDD)", `Percentage (%)`, comma(DDD))
            ),
            AWR_NAME = case_when(
                AWR_NAME == "Not classified/Not recommended" ~ "Not classified/<br />Not recommended",
                TRUE ~ as.character(AWR_NAME)
            )
        )

    TICK_FONTSIZE <- case_when(
        isDownload ~ P_DL_TICK_FONTSIZE,
        isPDF ~ P_PDF_TICK_FONTSIZE,
        TRUE ~ P_TICK_FONTSIZE
    )
    AXES_TITLE_FONTSIZE <- case_when(
        isDownload ~ P_DL_AXES_TITLE_FONTSIZE,
        isPDF ~ P_PDF_AXES_TITLE_FONTSIZE,
        TRUE ~ P_AXES_TITLE_FONTSIZE
    )

    graph_height <- 120 * nrow(tmpDF)

    x_axis_text <- "Percentage (%)"
    x_axis_tickvals <- seq(0, 100, by = 20)

    tmpDF$AWR_NAME <- factor(
        tmpDF$AWR_NAME,
        levels = c("Not classified/<br />Not recommended", "Reserve", "Watch", "Access")
    )

    tmpDF <- tmpDF %>% arrange(AWR_NAME)

    fig <- plot_ly(
        tmpDF,
        x = ~`Percentage (%)`,
        y = ~AWR_NAME,
        color = ~AWR_NAME,
        colors = unique(tmpDF$COLOR) %>% unlist(),
        type = "bar",
        orientation = "h",
        height = graph_height,
        hoverinfo = ~hovertext,
        hovertemplate = ~hovertext,
        hoverlabel = list(
            bgcolor = "white",
            color = "black",
            font = list(
                family = P_FONT_FAMILY,
                size = TICK_FONTSIZE - 2
            )
        )
    ) %>%
        layout(
            shapes = list(
              list(
                type = "line",
                x0 = 0,
                x1 = 100,
                y0 = -1,
                y1 = -1,
                line = list(
                  color = "#C9C9C9",
                  width = 1
                )
              ),
              list(
                type = "line",
                x0 = 0,
                x1 = 100,
                y0 = 4,
                y1 = 4,
                line = list(
                  color = "#C9C9C9",
                  width = 1
                )
              )
            ),
            yaxis = list(
                title = "",
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                categoryorder = "array",
                categoryarray = ~AWR_NAME
            ),
            xaxis = list(
                title = list(
                    text = x_axis_text,
                    font = list(
                        size = AXES_TITLE_FONTSIZE,
                        family = P_FONT_FAMILY
                    ),
                    standoff = 15
                ),
                zerolinecolor = '#C9C9C9',
                tickmode = "array",
                range=c(0, 101),
                tickvals = x_axis_tickvals,
                ticktext = x_axis_tickvals,
                tickfont = list(
                    size = TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                fixedrange = TRUE,
                showgrid = TRUE
            ),
            margin = list(
                pad = 10
            ),
            showlegend = hasLegend,
            bargap = 0.2
        ) %>%
        config(
            displayModeBar = FALSE
        )

    return(fig)
}
