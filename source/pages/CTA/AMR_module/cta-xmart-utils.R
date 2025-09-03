has_missing_indicators <- function(
    df,
    required_indicators,
    chart_indicator_code = NULL,
    print_missing = TRUE
) {
    value_indicators <- df %>%
        select("IND_CODE") %>%
        distinct() %>%
        unlist() %>%
        as.character()

    missing_indicators <- required_indicators[
        !(required_indicators %in% value_indicators)
    ]

    if (is.null(missing_indicators) || length(missing_indicators) == 0) {
        return(FALSE)
    }

    if (print_missing) {
        message(
            paste0(
                "Missing values",
                if (!is.null(chart_indicator_code)) {
                    paste0(" in ", chart_indicator_code)
                },
                ":"
            )
        )

        message(paste(missing_indicators, collapse = ", "))
    }

    return(TRUE)
}


safe_rename_columns <- function(df, column_names, populate_missing_columns = NULL) {
    for (column_index in seq_along(column_names)) {
        col_from <- column_names[column_index]
        col_to <- names(column_names)[column_index]

        if (col_from %in% colnames(df)) {
            colnames(df)[colnames(df) == col_from] <- col_to
        } else if (!is.null(populate_missing_columns)) {
            df[, col_to] <- populate_missing_columns
        }
    }

    return(df)
}
