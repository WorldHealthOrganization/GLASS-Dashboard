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


# XMART data retrieval / processing ---------------------------------------


xm_get_implementation_ind_data <- function(year, region) {
    ind_grp <- "AMR_IMPLEMENTATION"

    # columns to retrieve from the relay table
    columns <- c("IND_CODE", "DIM_TIME", "VALUE_NUMERIC", "DIM_MEMBER_2_CODE")

    # filter values
    ind_grp_filter <- sprintf("IND_GRP_CODE in ('%s')", paste(ind_grp, collapse = "','"))
    region_filter <- sprintf("DIM_GEO_CODE_M49 in ('%s')", region)
    year_filter <- sprintf("DIM_TIME in ('%s')", year)

    filter <- paste(ind_grp_filter, region_filter, year_filter, sep = " and ")

    # construct the API query URL
    url <- XMART_REMOTE_URL(filters = filter, columns = columns, format = "csv")

    # Get the data from the API
    xm_data <- xm_retrieve_data_from_URL(url)

    return(xm_data)
}



xm_process_implementation_ind_data <- function(xm_data, type = "AST_STANDARDS") {
    # Early exit if no data was retrievable
    if (nrow(xm_data) == 0) {
        return(xm_data)
    }

    # mapping the indicator codes to the indicator names
    mapping <- case_when(
        type == "AST_STANDARDS" ~ list(
            "Label" = "IMPLEMENTATION_AST_STANDARDS",
            "Num Countries" = "IMPLEMENTATION_NUMOFCOUNTRIES_AST_STANDARDS",
            "Percentage" = "IMPLEMENTATION_PCT_AST_STANDARDS",
            "Total Countries Region" = "IMPLEMENTATION_TOTALCOUNTRIESREGION_AST_STANDARDS"
        ),
        type == "NCC_ESTABLISHED" ~ list(
            "Label" = "IMPLEMENTATION_NCC_ESTABLISHED",
            "Num Countries" = "IMPLEMENTATION_NUMOFCOUNTRIES_NCC_ESTABLISHED",
            "Percentage" = "IMPLEMENTATION_PCT_NCC_ESTABLISHED",
            "Total Countries Region" = "IMPLEMENTATION_TOTALCOUNTRIESREGION_NCC_ESTABLISHED"
        ),
        type == "NRL_DESIGNATED" ~ list(
            "Label" = "IMPLEMENTATION_NRL_DESIGNATED",
            "Num Countries" = "IMPLEMENTATION_NUMOFCOUNTRIES_ NRL_DESIGNATED",
            "Percentage" = "IMPLEMENTATION_PCT_NRL_DESIGNATED",
            "Total Countries Region" = "IMPLEMENTATION_TOTALCOUNTRIESREGION_ NRL_DESIGNATED"
        ),
        type == "NRL_PARTICIPATE_EQA" ~ list(
            "Label" = "IMPLEMENTATION_NRL_PARTICIPATE_EQA",
            "Num Countries" = "IMPLEMENTATION_NUMOFCOUNTRIES_NRL_PARTICIPATE_EQA",
            "Percentage" = "IMPLEMENTATION_PCT_NRL_PARTICIPATE_EQA",
            "Total Countries Region" = "IMPLEMENTATION_TOTALCOUNTRIESREGION_NRL_PARTICIPATE_EQA"
        ),
        type == "EQA_GLASS_LABS" ~ list(
            "Label" = "IMPLEMENTATION_EQA_GLASS_LABS",
            "Num Countries" = "IMPLEMENTATION_NUMOFCOUNTRIES_EQA_GLASS_LABS",
            "Percentage" = "IMPLEMENTATION_PCT_EQA_GLASS_LABS",
            "Total Countries Region" = "IMPLEMENTATION_TOTALCOUNTRIESREGION_EQA_GLASS_LABS"
        ),
    ) |>
        unlist()

    # Process the data
    xm_processed_data <- xm_data |>
        # filter the data to keep only IND_CODE values that are in the mapping
        dplyr::filter(IND_CODE %in% mapping)

    xm_processed_data <- xm_processed_data |>
        as.data.table() |>
        dplyr::mutate(IND_CODE = sapply(IND_CODE, function(x) {
            names(mapping[mapping == x])
        })) |>
        dplyr::select("Code" = "IND_CODE", "Names" = "DIM_MEMBER_2_CODE", "Value" = "VALUE_NUMERIC")


    return(xm_processed_data)
}


# ---------------------------------------------------------------------------------------------


# utility function to process data and prepare for graph
format_implementation_ind_data <- function(data, type, category) {
    formatted_data <- data |>
        xm_process_implementation_ind_data(type = type) |>
        generate_graph_data(category = category)

    return(formatted_data)
}


# Generate graph function used for all graphs (requires sorting attribute to be set as Names in dat)
generate_graph_data <- function(base_data, category) {
    graph_data <- base_data |>
        dplyr::select(Names, Code, Value)

    # remove the totals and sum the new labels together
    graph_data <- graph_data |>
        dplyr::filter(Code != "Total Countries Region") |>
        dplyr::group_by(Code, Names) |>
        dplyr::summarise(Value = sum(as.numeric(Value)))

    # reshape the data to match the required format for the graph
    graph_data <- graph_data |>
        as.data.table() |>
        data.table::dcast(Names ~ Code, value.var = "Value") |>
        dplyr::rename("Value" = "Num Countries") |>
        dplyr::mutate(Label = paste0(format(round(Percentage, 1), 1), " (n = ", Value, ")")) |>
        dplyr::mutate(Remainder = 100 - Percentage)

    graph_data <- graph_data[rev(order(category)), ]

    return(graph_data)
}

get_implementation_ind_graph <- function(tmpDF, download = FALSE, print = FALSE) {
    order <- tmpDF$Names
    trackHeight <- 0.5 + length(order) * 0.1

    if (length(order) == 4) {
        bar_color <- c("#000033", "#CC0000", "#FF9900", "#339900")
    } else if (length(order) == 3) {
        bar_color <- c("#000033", "#CC0000", "#339900")
    } else {
        bar_color <- c(g_primaryColour)
    }

    if (download) {
        fontSizeCex <- 1.8
    } else if (print) {
        fontSizeCex <- 1
    } else {
        fontSizeCex <- 1.2
    }

    par(pty = "m", family = P_FONT_FAMILY)
    circos.par(
        "start.degree" = 90,
        cell.padding = c(0, 0, 0, 0),
        canvas.xlim = c(-1, 1),
        gap.degree = 0,
        canvas.ylim = c(-1, 1)
    )
    circos.initialize("main", xlim = c(0, 133.33333)) # first params is number of sector, second params is the range of entire circle
    circos.track(
        ylim = c(0, length(order) + .5), track.height = trackHeight, cell.padding = c(0.3, 5, 0.3, 5),
        bg.border = NA, panel.fun = function(x, y) {
            # Bar tracks
            circos.rect(rep(0, length(order)), # starting position, every bar starts from 0 value
                1:length(order) - 0.45, # each bar tracks position bottom
                rep(100, length(order)), # Set bars tracks maximum position
                1:length(order) + 0.45, # each bar tracks position top
                col = g_quaternaryColour,
                border = "white"
            )

            # Bar body
            circos.rect(rep(0, length(order)), # starting position, every bar starts from 0 value
                1:length(order) - 0.45, # each bar tracks position bottom
                tmpDF$Percentage, # Set bars value to each individual percentages
                1:length(order) + 0.45, # each bar tracks position top
                col = bar_color,
                border = "white"
            )

            circos.text(rep(0, length(order)), # starting position, every bar starts from 0 value
                1:length(order), # each bar chart y axis
                tmpDF$Label, # paste(tmpDF$Names, tmpDF$Label),
                facing = "downward",
                adj = c(1.05, 0.5), # margin for text
                cex = fontSizeCex # font size
            )

            # Outer circle ticks
            breaks <- seq(0, 100, by = 20) # declare ticks


            circos.axis(
                h = length(order) + 0.5,
                major.at = breaks,
                major.tick.length = mm_y(1.5),
                minor.ticks = 0,
                labels = breaks,
                labels.cex = fontSizeCex # font size
            )
        }
    )
}

create_circular_graph <- function(df, print = FALSE) {
    tmpDF <- df

    circos.clear()
    get_implementation_ind_graph(tmpDF, print = print)
}

generate_dl_graph_circo <- function(dfList) {
    totalPlot <- length(dfList)
    # round up to nearest even number to ensure we have a reasonable matrix structure

    if (totalPlot %% 2 != 0) {
        totalPlot <- totalPlot + 1
        dfList[["Padding"]] <- NA
    }

    layout(matrix(1:totalPlot, ceiling(totalPlot / 2), 2, byrow = TRUE), heights = c(lcm(12), lcm(12), lcm(12)), widths = lcm(12))

    for (i in 1:totalPlot) {
        tmpDF <- dfList[[i]]

        # Skip padding
        if (is.null(nrow(tmpDF))) {
            next
        }

        get_implementation_ind_graph(tmpDF, download = TRUE)

        textTitle <- names(dfList[i])

        titleOffset <- ((nchar(textTitle) / 2) - 16) * 0.016

        title(textTitle, adj = 0.5, line = -0.5, family = P_FONT_FAMILY, cex.main = 2, font.main = 1)

        circos.clear()
    }

    anno <- anno_text("Percentage of enrolled CTAs (%)", gp = gpar(cex = 2 / 3, fontsize = 24, fontfamily = P_FONT_FAMILY), which = "row")
    draw(anno, x = unit(0.355, "npc"), y = unit(-0.465, "npc"), just = c("left", "bottom"))
}



# UI functions --------------------------------------------------------------------------------


amr_implementation_ind_legends <- function() {
    legendsCategory <- c("#339900" = "Available", "#FF9900" = "In progress", "#CC0000" = "Not available", "#000033" = "No data")

    legendsElement <- generateHorizontalLegends(legendsCategory)

    tagList(
        div(
            class = "d-flex align-items-center",
            legendsElement
        )
    )
}
