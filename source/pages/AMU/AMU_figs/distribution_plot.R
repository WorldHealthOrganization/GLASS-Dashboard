
#' Distribution Plot
#' Create a distribution plot with quartile ranges and individual data points.
#'
#' @param data A data frame containing the data to be plotted.
#' @param column The name of the column in the data frame to be used for the y-axis.
#'
#' @return A plotly object representing the distribution plot.
#'
create_distribution_plot <- function(data, column) {

    hover_label_settings <- list(
        bgcolor = "white",
        color = "black",
        font = list(
            family = P_FONT_FAMILY,
            size = P_TICK_FONTSIZE - 2
        )
    )

    quartile_data <- data %>%
        group_by(!!sym(column)) %>%
        summarize(
            lower_quartile = round(quantile(data, 0.25), digits = 2),
            median =         round(quantile(data, 0.5), digits = 2),
            upper_quartile = round(quantile(data, 0.75), digits = 2),
        )


    plot <- plot_ly() %>%

        layout(
            xaxis = list(
                title = "Percentage"
            )
        ) %>%
        config(
            displayModeBar = FALSE
        ) %>%

        # Add individual points
        add_trace(
            name = "Data points",
            type = "box",

            data = data,
            x = ~data,
            y = as.formula(sprintf("~%s", column)),
            fillcolor = "rgba(0, 0, 0, 0)", # Hide the box fill by setting it to transparent
            line = list(color = "rgba(0, 0, 0, 0)"), # Hide the box line by setting it to transparent
            boxpoints = "all", # show all points for the category
            pointpos = 1, # move the points 1 unit above the line
            jitter = 0.5,
            marker = list(color = "rgb(70, 130, 180)", size = 8),

            hoveron = "points",
            hoverinfo = "text",
            text = ~paste0(cat, ": ", data, "%"),
            hoverlabel = hover_label_settings
        ) %>%

        # Add horizontal lines for quartile ranges
        add_segments(
            name = "Quartile Range",
            type = "scatter",
            mode = "lines",

            data = quartile_data,
            x = ~lower_quartile,
            xend = ~upper_quartile,
            y = ~cat,
            yend = ~cat,
            line = list(color = "black", width = 3),
            showlegend = FALSE,

            hoveron = "points+fills",
            hoverinfo = "text",
            text = ~paste0(cat, ": median (IQR): ", median, " (", lower_quartile, ", ", upper_quartile, ")"),
            hoverlabel = hover_label_settings
        ) %>%

        # Add large black marker per-category for median
        add_trace(
            name = "Median",
            type = "scatter",
            mode = "markers",

            data = quartile_data,
            x = ~median,
            y = ~cat,
            marker = list(size = 19, color = "rgba(0,0,0,1)"),

            hoveron = "points+fills",
            hoverinfo = "text",
            text = ~paste0(cat, ": median (IQR): ", median, " ( ", lower_quartile, ", ", upper_quartile, " )"),
            hoverlabel = hover_label_settings
        )

    return(plot)
}
