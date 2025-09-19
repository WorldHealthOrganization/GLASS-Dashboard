# Download image function ------------------------------------------------------


cssPath <- paste0(getwd(), "/www/css/download.css")
bootstrapPath <- paste0(getwd(), "/www/bootstrap/css/bootstrap.min.css")
logoPath <- paste0("file:///", getwd(), "/www/img/icons/WHO_Logo.svg")

g_randomised_temp_name <- function(nChar = 20) {
    stri_rand_strings(1, nChar, "[a-zA-Z0-9]")
}

g_getMultiImageZipDownloader <- function(plotList, file, plotTitle = "", plotHeights, width = 1000, filtersList = list(), fn = NULL, legend = NULL, marginBottom = 0) {
    # Get unique val for temp file name identification
    temp_loc <- g_randomised_temp_name()

    footerElement <- getImageFooter(cssPath, bootstrapPath, logoPath, host = g_serverInfo$host, path = g_serverInfo$path, fn)


    future_promise({
        saveComponent(footerElement, paste0("footer_", temp_loc), width)

        allSavedFiles <- c()

        for (i in 1:length(plotList)) {
            tmpPlotNameExtension <- paste0("temp_", temp_loc, ".png")
            fileName <- names(plotList[i])
            plotHeight <- plotHeights[i]
            nFilters <- filtersList[[i]]

            headerElement <- getImageHeader(cssPath, bootstrapPath, plotTitle, nFilters, legend)
            saveComponent(headerElement, paste0("header_", temp_loc), width)

            # Generate plot
            getPlot(plotList[[i]], isPlotly = TRUE, width - 30, plotHeight, filename = tmpPlotNameExtension)

            plotElement <- tagList(
                tags$head(
                    includeCSS(cssPath),
                    includeCSS(bootstrapPath)
                ),
                div(
                    style = sprintf("width: %spx; margin: 0 15px %spx;", width, marginBottom),
                    tags$img(src = tmpPlotNameExtension)
                )
            )

            saveComponent(plotElement, paste0("plot_", temp_loc), width)

            file.remove(tmpPlotNameExtension)

            # Merge sections of image together
            allComponents <- image_read(c(
                paste0("header_", temp_loc, ".png"),
                paste0("plot_", temp_loc, ".png"),
                paste0("footer_", temp_loc, ".png")
            ))
            allComponents <- image_append(allComponents, stack = TRUE)

            savedFileName <- paste0(fileName, ".png")

            image_write(allComponents, savedFileName, format = "png")

            allSavedFiles <- c(allSavedFiles, savedFileName)
        }
        # Clean up temporary files
        file.remove(paste0("header_", temp_loc, ".html"))
        file.remove(paste0("plot_", temp_loc, ".html"))
        file.remove(paste0("footer_", temp_loc, ".html"))
        file.remove(paste0("temp_", temp_loc, ".html"))

        file.remove(paste0("header_", temp_loc, ".png"))
        file.remove(paste0("plot_", temp_loc, ".png"))
        file.remove(paste0("footer_", temp_loc, ".png"))
        file.remove(paste0("temp_", temp_loc, ".png"))

        res <- allSavedFiles
    }) %...>% (function(res) {
        zip::zip(file, res)
    })
}

g_getImageDownloader <- function(data, file, isPlotly = TRUE, plotTitle = "", width = 1000, height = 750, filters = list("label" = "value"), fn = NULL, isTimeSeries = FALSE, legend = NULL, marginBottom = 0, isBiggerText = FALSE, AmcFooter = FALSE, widthPadding = 30) {
    # Get unique val for temp file names
    temp_loc <- g_randomised_temp_name()

    if (isBiggerText) {
        fontSizeClass <- "large-text"
    } else {
        fontSizeClass <- ""
    }

    widthPaddingSingle <- round(widthPadding / 2)
    plotWidth <- width - widthPadding

    headerElement <- getImageHeader(cssPath, bootstrapPath, plotTitle, filters, legend, fontSizeClass, widthMargin = widthPaddingSingle)
    footerElement <- getImageFooter(cssPath, bootstrapPath, logoPath, host = g_serverInfo$host, path = g_serverInfo$path, fn, fontSizeClass, AmcFooter = AmcFooter, isTimeSeries = isTimeSeries, widthMargin = widthPaddingSingle)

    allComponents <- NULL



    if (!isPlotly) {
        getPlot(data, isPlotly, width = plotWidth, height = height, filename = paste0("temp_", temp_loc, ".png"))
    }

    future_promise({
        if (isPlotly) {
            getPlot(data, isPlotly, width = plotWidth, height = height - 30, filename = paste0("temp_", temp_loc, ".png"))
        }

        # Generate image from plot
        plotElement <- tagList(
            tags$head(
                includeCSS(cssPath),
                includeCSS(bootstrapPath)
            ),
            div(
                style = sprintf("width: %spx; margin: 0 %spx %spx;", plotWidth, widthPaddingSingle, marginBottom),
                if (!isPlotly) {
                    div(
                        style = sprintf("width: %spx; margin: 0 auto", plotWidth * 90 / 100),
                        tags$img(src = paste0("temp_", temp_loc, ".png"))
                    )
                } else {
                    tags$img(src = paste0("temp_", temp_loc, ".png"))
                }
            )
        )

        saveComponent(headerElement, paste0("header_", temp_loc), width)
        saveComponent(footerElement, paste0("footer_", temp_loc), width)
        saveComponent(plotElement, paste0("plot_", temp_loc), width)

        # Clean up unecessary files
        file.remove(paste0("header_", temp_loc, ".html"))
        file.remove(paste0("plot_", temp_loc, ".html"))
        file.remove(paste0("footer_", temp_loc, ".html"))
        file.remove(paste0("temp_", temp_loc, ".png"))

        res <- c(
            paste0("header_", temp_loc, ".png"),
            paste0("plot_", temp_loc, ".png"),
            paste0("footer_", temp_loc, ".png")
        )
    }) %...>% (function(res) {
        allComponents <- c(image_read(res[1]), image_read(res[2]), image_read(res[3]))
        # Clean up remaining temp files
        file.remove(res[1])
        file.remove(res[2])
        file.remove(res[3])

        allComponents <- image_append(allComponents, stack = TRUE)

        image_write(allComponents, file, format = "png")
    })
}

g_whomapImageDownloader <- function(plot, whoLegends, file, filters = list(), plotTitle = "", width = 1000, height = 600, marginBottom = 0, isAMC = FALSE, AmcFooter = FALSE) {
    imgWidth <- width + 300

    # Get unique val for temp file names
    temp_loc <- g_randomised_temp_name()

    enrolled_map_legend <- generateHorizontalLegends(c("#00205C" = "Enrolled and data provided", "#3399FF" = "Enrolled but no data provided"))

    noEnrolledLegend <- tagList(tags$div(
        class = "d-flex flex-row flex-wrap",
        span(
            class = "single-legend-container d-flex align-items-center me-5",
            span(class = "simple-legend-indicator", style = "background-color: #FFFFFF; border: 1px solid #000;"),
            span(class = "simple-legend-text", "Not enrolled")
        ),
        span(
            class = "single-legend-container d-flex align-items-center",
            span(class = "simple-legend-indicator", style = "background-color: #BFBFBF; border: 1px solid #000;"),
            span(class = "simple-legend-text", "Not applicable")
        )
    ))

    legendElements <- tagList(
        tags$div(
            class = "d-flex flex-row flex-wrap",
            style = "gap:40px",
            enrolled_map_legend,
            noEnrolledLegend
        )
    )


    if (isAMC) {
        whoLegend <- div(legendElements)
    } else {
        whoLegend <- div(style = "height: 100px;", whoLegends)
    }

    spanText <- ifelse(isAMC, "", "BCIs With AST per million population")

    legendElement <- tagList(
        tags$head(
            includeCSS(cssPath),
            includeCSS(bootstrapPath)
        ),
        tags$body(
            div(
                style = sprintf("max-width: 1000px; margin-left: auto; margin-right: auto; margin-bottom: %spx", marginBottom),
                div(
                    style = "margin-top: 10px; text-align: center",
                    div(
                        class = "pb-3",
                        span(class = "map-legend-title", spanText),
                    ),
                    whoLegend
                )
            )
        )
    )

    # Header and footer generation
    headerElement <- getImageHeader(cssPath, bootstrapPath, plotTitle, filters)
    footerElement <- getImageFooter(cssPath, bootstrapPath, host = g_serverInfo$host, path = g_serverInfo$path, logoPath, AmcFooter = AmcFooter)

    future_promise({
        map_filename <- paste0("who_map_", temp_loc, ".png")

        # Generate graph image
        png(map_filename, width = width, height = height, type = "cairo")
        print(plot)
        dev.off()
        plot <- image_read(map_filename)

        plotElement <- tagList(
            tags$head(
                includeCSS(cssPath),
                includeCSS(bootstrapPath)
            ),
            div(
                style = sprintf("width: %spx; text-align: center", imgWidth),
                tags$img(src = map_filename)
            )
        )

        headerPNG <- saveComponent(component = headerElement, fileName = paste0("header_", temp_loc), width = imgWidth)
        plotPNG <- saveComponent(component = plotElement, fileName = paste0("plot_", temp_loc), width = imgWidth)
        legendPNG <- saveComponent(component = legendElement, fileName = paste0("who_legend_", temp_loc), width = imgWidth)
        footerPNG <- saveComponent(component = footerElement, fileName = paste0("footer_", temp_loc), width = imgWidth)

        # Remove excess temporary files
        file.remove(map_filename)
        file.remove(paste0("header_", temp_loc, ".html"))
        file.remove(paste0("plot_", temp_loc, ".html"))
        file.remove(paste0("who_legend_", temp_loc, ".html"))
        file.remove(paste0("footer_", temp_loc, ".html"))


        allComponents <- c(
            paste0("header_", temp_loc, ".png"),
            paste0("plot_", temp_loc, ".png"),
            paste0("who_legend_", temp_loc, ".png"),
            paste0("footer_", temp_loc, ".png")
        )
    }) %...>% (function(res) {
        allComponents <- c(image_read(res[1]), image_read(res[2]), image_read(res[3]), image_read(res[4]))
        # Clean up remaining temp files
        file.remove(res[1])
        file.remove(res[2])
        file.remove(res[3])
        file.remove(res[4])

        allComponents <- image_append(allComponents, stack = TRUE)

        image_write(allComponents, file, format = "png")
    })
}

getImageHeader <- function(cssPath, bootstrapPath, plotTitle, filters = list(), legend = NULL, fontSizeClass = "", widthMargin = 15) {
    filterElements <- NULL

    if (length(filters) > 0) {
        filterElements <- lapply(1:length(filters), function(filterIdx) {
            filterLabel <- names(filters[filterIdx])
            filterValue <- filters[[filterIdx]]

            span(
                style = "margin-right: 30px",
                span(class = "fw-bold", paste0(filterLabel, ":")),
                span(HTML(filterValue[[1]]))
            )
        })
    }

    headerElement <- tagList(
        tags$head(
            includeCSS(cssPath),
            includeCSS(bootstrapPath)
        ),
        div(
            style = sprintf("margin: 0 %spx 15px;", widthMargin),
            div(
                class = paste("download-filter-container", fontSizeClass),
                div(
                    class = "image-title",
                    plotTitle
                ),
                filterElements
            ),
            div(
                class = paste("legend-container", fontSizeClass),
                legend
            )
        )
    )

    return(headerElement)
}

getImageFooter <- function(cssPath, bootstrapPath, logoPath, host = "", path = "", fn = NULL, fontSizeClass = "", AmcFooter = FALSE, isTimeSeries = FALSE, widthMargin = 15) {
    trimmedPath <- gsub("^/(.*)/(.*)?", "/\\1/", path)

    report_text <- "Global Antimicrobial Resistance and Use Surveillance System (GLASS): Last updated on 25 September 2025, with 2016-2023 data (submitted by end of 2024)"
    if (AmcFooter) {
        report_text <- HTML(paste(report_text, "<br>ATC/DDD version: 2024"))
    }

    footerElement <- tagList(
        tags$head(
            includeCSS(cssPath),
            includeCSS(bootstrapPath)
        ),
        div(
            style = sprintf("margin: 0 %spx; ", widthMargin),
            if (!is.null(fn)) {
                div(
                    class = paste("download-footnote-container", fontSizeClass),
                    HTML(
                        if (isTimeSeries) {
                            getTimeSeriesFootnoteAnnotations(fn)
                        } else {
                            footnote_display_mode <- ifelse(AmcFooter, "TwoColumns", "OneColumn")
                            getFootnoteAnnotations(fn, display_mode = footnote_display_mode)
                        }
                    )
                )
            },
            div(
                style = "padding-bottom: 105px;",
                hr(style = "border-color: #3C4245"),
                div(
                    style = "padding-top: 5px; vertical-align: middle",
                    div(
                        class = paste("download-footer-container", fontSizeClass), style = sprintf("float: left; color: %s", g_primaryColour),
                        div(style = "margin-bottom: 10px", report_text),
                        div(style = "margin-bottom: 10px"),
                        div(sprintf("Downloaded on %s from %s%s", format(Sys.time(), format = "%d %B %Y"), host, trimmedPath))
                    ),
                    div(
                        style = "float: right",
                        tags$img(style = "height: 50px; width: auto; margin-right: 15px;", src = logoPath)
                    )
                )
            )
        )
    )

    return(footerElement)
}

getPlot <- function(data, isPlotly = TRUE, width, height, filename = "temp.png") {
    if (isPlotly) {
        htmlwidgets::saveWidget(data, "temp.html")
        webshot("temp.html",
            file = filename, cliprect = "viewport",
            vwidth = width,
            vheight = height
        )
    } else {
        png(filename, width = width, height = height, type = "cairo")
        print(data)
        dev.off()
    }
}

saveComponent <- function(component, fileName, width) {
    pngName <- paste0(fileName, ".png")
    htmlName <- paste0(fileName, ".html")

    save_html(component, htmlName)
    webshot(htmlName, pngName, vwidth = width, vheight = 20)
    image_read(pngName)
}
