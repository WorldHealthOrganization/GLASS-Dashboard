.dist_hover_label_settings <- list(
    bgcolor = "white",
    color = "black",
    font = list(
        family = P_FONT_FAMILY,
        size = P_TICK_FONTSIZE - 2
    )
)

#' Distribution Plot
#' Create a distribution plot with quartile ranges and individual data points.
#'
#' @param data A data frame containing the data to be plotted.
#' @param category_col The name of the column in the data frame to be used for the y-axis.
#' @param use_did If TRUE, uses DID as x axis values. If FALSE, uses PROP as x axis values.
#' @param sort_col The name of the column to sort the categories by.
#' If not specified, the plot will be sorted by `category_col`.
#' @param hover_text_col The name of the column whose data will be displayed in hover labels.
#' If not specified, the hover label will use the `category_col` instead.
#' @param global_quartile_data If not NULL, should be a list containing three numeric values:
#' `lower_quartile`, `median`, and `upper_quartile`
#' @return A plotly object representing the distribution plot.
#'
create_distribution_plot <- function(
    data,
    category_col,
    value_col = "DID",
    sort_col = NULL,
    hover_text_col = NULL,
    global_quartile_data = NULL,
    is_compact = FALSE
) {
    use_did <- value_col == "DID"
    if (is.null(hover_text_col)) {
        hover_text_col <- category_col
    }

    data <- as.data.frame(data) %>%
        mutate(hovertext = sprintf(
            if (use_did) {
                "<b>%s</b><br>%s: %.2f DID"
            } else {
                "<b>%s</b><br>%s: %.2f%%"
            },
            CountryTerritoryAreaLabel, !!sym(hover_text_col), !!sym(value_col)
        ))

    data[[value_col]][is.na(data[[value_col]])] <- 0

    quartile_data <- data %>%
        # .name_repair is needed in case category_col == hover_text_col
        group_by(!!sym(category_col), !!sym(hover_text_col), COLOR, .name_repair = "minimal") %>%
        summarize(
            min            = round(min(!!sym(value_col)), digits = 2),
            lower_quartile = round(quantile(!!sym(value_col), 0.25), digits = 2),
            median         = round(quantile(!!sym(value_col), 0.50), digits = 2),
            upper_quartile = round(quantile(!!sym(value_col), 0.75), digits = 2),
            max            = round(max(!!sym(value_col)), digits = 2)
        ) %>%
        mutate(hovertext = sprintf(
            if (use_did) {
                "%s: median (IQR): %.2f DID (%.2f-%.2f)<br>min-max DID: %.2f-%.2f DID"
            } else {
                "%s: median (IQR): %.2f%% (%.2f-%.2f)<br>min-max: %.2f-%.2f%%"
            },
            !!sym(hover_text_col), median, lower_quartile, upper_quartile, min, max
        ))

    num_categories <- length(unique(data[[category_col]]))
    plot_height <- max(160, (80 * num_categories))
    if (is_compact) {
        plot_height <- max(120, (60 * num_categories))
    }

    if (use_did) {
        maxDID <- max(quartile_data$max)

        upperBounds <- getUpperBounds(maxDID, 20)
        x_axis_text <- "DDD/1000 inh./day"
        x_axis_tickvals <- seq(0, upperBounds, by = getGraphtick(upperBounds))
        x_axis_gridcolor <- ifelse(x_axis_tickvals %% 10 == 0 & x_axis_tickvals != 20, "grey", "transparent")
    } else {
        upperBounds <- 100
        x_axis_text <- "Percentage (%)"
        x_axis_tickvals <- seq(0, 100, by = 10)
        x_axis_gridcolor <- ifelse(x_axis_tickvals %% 20 == 0, "grey", "transparent")
    }

    # Handle sorting
    if (is.null(sort_col)) {
        sort_col <- category_col
    }

    if (sort_col == "Median") {
        ordering_df <- quartile_data %>%
            select({{ category_col }}, median, COLOR) %>%
            unique() %>%
            arrange(
                quartile_data$median %>% unlist()
            )
    } else {
        ordering_df <- data %>%
            select({{ category_col }}, {{ sort_col }}, COLOR) %>%
            unique() %>%
            arrange(
                desc(data[[sort_col]] %>% unique() %>% unlist())
            )
    }

    category_order <- ordering_df[[category_col]] %>% unlist()
    data[[category_col]] <- factor(data[[category_col]], levels = category_order)
    color_order <- unique(ordering_df$COLOR) %>% unlist()

    plot <- plot_ly(
        showlegend = FALSE,
        height = plot_height,
    ) %>%

        config(
            displayModeBar = FALSE
        ) %>%

        # Add individual points
        add_trace(
            name = "Data points",
            type = "box",

            data = data,
            x = as.formula(sprintf("~%s", value_col)),
            y = as.formula(sprintf("~%s", category_col)),
            fillcolor = "rgba(0, 0, 0, 0)", # Hide the box fill by setting it to transparent
            line = list(color = "rgba(0, 0, 0, 0)"), # Hide the box line by setting it to transparent
            boxpoints = "all", # show all points for the category
            pointpos = if (is_compact) 1.2 else 1.5, # move the points 1 unit above the line
            jitter = 1,
            marker = list(size = 8),
            color = as.formula(sprintf("~%s", category_col)),
            colors = color_order,
            hoveron = "points",
            hoverinfo = "text",
            text = ~hovertext,
            hoverlabel = .dist_hover_label_settings
        ) %>%

        # Add horizontal lines for quartile ranges
        add_segments(
            name = "Quartile Range",
            type = "scatter",
            mode = "lines",

            data = quartile_data,
            x = ~lower_quartile,
            xend = ~upper_quartile,
            y = as.formula(sprintf("~%s", category_col)),
            yend = as.formula(sprintf("~%s", category_col)),
            line = list(color = "black", width = 3),
            showlegend = FALSE,

            hoveron = "points+fills",
            hoverinfo = "text",
            text = ~hovertext,
            hoverlabel = .dist_hover_label_settings
        ) %>%

        # Add large black marker per-category for median
        add_trace(
            name = "Median",
            type = "scatter",
            mode = "markers",

            data = quartile_data,
            x = ~median,
            y = as.formula(sprintf("~%s", category_col)),
            marker = list(size = 19, color = "rgba(0,0,0,1)"),

            hoveron = "points+fills",
            hoverinfo = "text",
            text = ~hovertext,
            hoverlabel = .dist_hover_label_settings
        ) %>%

        layout(
            xaxis = list(
                title = x_axis_text,
                gridcolor = "#C9C9C9",
                range = c(0, upperBounds),
                tickmode = "array",
                tickvals = x_axis_tickvals,
                tickfont = list(
                    size = P_TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                gridcolor = x_axis_gridcolor,
                fixedrange = TRUE
            ),
            yaxis = list(
                title = "",
                gridcolor = "#C9C9C9",
                tickfont = list(
                    size = P_TICK_FONTSIZE,
                    family = P_FONT_FAMILY
                ),
                categoryorder = "array",
                categoryarray = levels(data[[category_col]]),
                range = c(-0.5, num_categories - 0.2),
                fixedrange = TRUE
            ),
            margin = list(
                pad = 15,
                b = 0,
                t = 2
            ),
            # set border around plots
            shapes = list(
                list(
                    type = rect,
                    yref = "paper",
                    x0 = 0,
                    x1 = upperBounds,
                    y0 = 0,
                    y1 = 1,
                    line = list(
                        color = "#C9C9C9",
                        width = 1
                    ),
                    layer = "between"
                ),
                if (!is.null(global_quartile_data)) {
                    list(
                        type = "line",
                        yref = "paper",
                        x0 = global_quartile_data$median,
                        x1 = global_quartile_data$median,
                        y0 = 0,
                        y1 = 1,
                        line = list(
                            color = "#9A9A9A",
                            width = 3
                        ),
                        layer = "between"
                    )
                },
                if (!is.null(global_quartile_data)) {
                    list(
                        type = "rect",
                        yref = "paper",
                        x0 = global_quartile_data$lower_quartile,
                        x1 = global_quartile_data$upper_quartile,
                        y0 = 0,
                        y1 = 1,
                        fillcolor = "#F5F5F5",
                        line = list(
                            color = "#F5F5F5"
                        ),
                        layer = "below"
                    )
                }
            )
        )

    return(plot)
}


distribution_plot_server <- function(id,
    reactive_vals,
    plot_data,
    category_col,
    sort_col = NULL,
    DID_column_name = "DID",
    prop_column_name = "PROP",
    hover_text_col = NULL,
    global_quartile_data = NULL,
    is_compact = FALSE
) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        output$subtitle <- renderUI({
            tags$p("Each coloured dot represents one CTA. The large black dot represents the median, and the line represents the interquartile range.")
        })

        output$plot <- renderPlotly({
            req(reactive_vals$inputsReady())
            validate(errorClass = "no-data-plot", need(nrow(plot_data()) > 0, "No data for selected filters"))

            value_col <- if (is.null(input$use_did) || input$use_did) DID_column_name else prop_column_name
            sort_col <- if (is.null(input$sort_select) || input$sort_select == "Default" || input$sort_select == "Alphabetical") {
                sort_col
            } else {
                input$sort_select
            }

            if (!is.null(global_quartile_data)) {
                global_quartile_data <- global_quartile_data()
            }

            create_distribution_plot(
                plot_data(),
                category_col,
                value_col = value_col,
                sort_col = sort_col,
                hover_text_col = hover_text_col,
                global_quartile_data = global_quartile_data,
                is_compact = is_compact
            )
        })
    })
}