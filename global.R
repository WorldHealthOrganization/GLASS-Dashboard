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

library(BiocManager)

library(shiny) # core interface / framework of the app
library(shinyjs) # used for custom JS functions
library(shiny.router) # used for routing
library(shinyWidgets) # used for custom widgets
library(htmlwidgets) # used for custom widgets
library(bslib)

library(shinycssloaders) # used for loading spinner

library(binom)

library(stringr)
library(dplyr)

library(DT) # used for interactive data tables in app
library(whomap) # used for all embedded maps on the site

library(cowplot) # used for image layout
library(grid) # used to support image layout for some exported images
library(gridGraphics) # used to support image export
library(Cairo) # used to support image export
library(circlize) # used to generate global AMR implementation indicator charts
library(ComplexHeatmap)

library(plotly) # used for general purpose interactive plot generation
library(tidyr)
library(knitr)
library(stringi)
library(data.table)
library(rmarkdown) # used for PDF report generation template

library(magick)
library(zip)

library(promises) # used to prevent image generation from blocking other users
library(future) # used to prevent image generation from blocking other users
library(htmltools)
library(htmlwidgets)
library(webshot2) # used to support image generation
library(lubridate)

library(pagedown)
library(curl)

library(parallel) # used to speed up processing times for complex iterative calculations


# Handling overlapping function names
filter <- dplyr::filter
config <- plotly::config
validate <- shiny::validate


# Required for handling image generation using chromote virtual browser on shinyapps.io
if (identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps")) {
    chromote::set_default_chromote_object(
        chromote::Chromote$new(chromote::Chrome$new(
            args = c(
                "--disable-gpu",
                "--no-sandbox",
                "--disable-dev-shm-usage", # required bc the target easily crashes
                c("--force-color-profile", "srgb")
            )
        ))
    )
}

library(grDevices) # Required for Cairo to work correctly


# Required to ensure that we can use future/promise for image downloads
plan(multisession, workers = length(future::availableWorkers()))


# Set locale to C to avoid issues with decimal points on Ubuntu
Sys.setlocale("LC_ALL", "C")


# Set up fonts directory for image export ---------------------------------


if (!dir.exists("~/.fonts")) {
    dir.create("~/.fonts", showWarnings = FALSE)
    fileFontsPath <- paste0(getwd(), "/www/css/font/Source_Sans_Pro")
    listOfFontsFile <- list.files(fileFontsPath)
    file.copy(file.path(fileFontsPath, listOfFontsFile), "~/.fonts")
    system("fc-cache -f ~/.fonts")
}


# Global variables --------------------------------------------------------


# used to store screen dimensions for image export / PDF report outputs
screenDims <- reactiveValues(screenWidth = NULL, windowWidth = NULL, devicePixelRatio = 1)

# Used to construct the access URL when exporting images
g_serverInfo <- reactiveValues(host = NULL, path = NULL, clientDate = NULL)


# Global colour variables
g_primaryColour <- "#00205C" # dark blue
g_secondaryColour <- "#DDEFF9" # light blue
g_tertiaryColour <- "#009ADE" # blue
g_quaternaryColour <- "#E4E4E4" # grey


# Loading spinner styling
g_spinnerType <- 5
g_spinnerSize <- 1
# creating a wrapper function for default shinycssloaders spinner
g_Spinner <- function(ui_element, type = g_spinnerType, size = g_spinnerSize, color = g_primaryColour) {
    shinycssloaders::withSpinner(ui_element,
        type = type,
        size = size,
        color = color
    )
}


# For XMART data sourcing -------------------------------------------------


source("source/util/apiCommon.R")

# Note that the region codes need to be kept as strings so that they match with the XMART relay data correctly
# Based on data from the DATA_/REF_GEO table

g_globalRegionVal <- "001"

g_glassRegions <- c(
    "All" = g_globalRegionVal,
    "African Region" = "953",
    "Eastern Mediterranean Region" = "957",
    "European Region" = "956",
    "Region of the Americas" = "954",
    "South-East Asia Region" = "955",
    "Western Pacific Region" = "958"
)

# this can be re-generated by running the R script: source/preprocessing/preprocessing.R
g_region_mapping <- readRDS("data/XMART/XMART_region_mapping.RDS")


# AMU data loading --------------------------------------------------------


data_AMU <- read.csv("data/AMU/data_AMC_20250626.csv")
data_Implementation <- read.csv("data/AMU/data_implementation_final_pdf.csv")
atc_classification <- read.csv("data/AMU/atc_classification.csv") %>%
    mutate(ATC_NAME = str_replace_all(ATC_NAME, "\\?", "\u3b2"))
atc_colors <- read.csv("data/AMU/atc_colors.csv")
atc_aware <- read.csv("data/AMU/atc_aware_20250627.csv")
amu_summary <- read.csv("data/AMU/data_summary_20250815.csv")
amu_footnotes <- read.csv("data/AMU/footnotes_20240908.csv")
data_income <- read.csv("data/AMU/data_income_20250511.csv")


# AMR data loading --------------------------------------------------------


# AMR subsection title
g_amr_subsection <- c(
    "GLASS-AMR implementation indicators",
    "Numbers of CTAs reporting data to GLASS-AMR",
    "Testing coverage by infection type",
    "Global maps of testing coverage by infection type",
    "Testing coverage by infection type and bacterial pathogen",
    "Testing coverage by bacterial pathogen and antibiotic group",
    "Global maps of testing coverage by bacterial pathogen and antibiotic group",
    "Resistance to antibiotics",
    "Time series of resistance to antibiotics"
)


# Run source/preprocessing/preprocessing.R if these files aren't prepared!
EI_Countrydta <- readRDS("data/EI_Countrydta.RDS")


# Drop down values --------------------------------------------------------


filter_years <- data_AMU$YEAR %>%
    unique() %>%
    sort(decreasing = TRUE)
filter_income <- c("High income" = "HighIncome", "Upper middle income" = "UpperMiddleIncome", "Lower middle income" = "LowerMiddleIncome", "Low income" = "LowIncome")
filter_ctas_raw <- EI_Countrydta %>%
    select(Iso3, CountryTerritoryArea) %>%
    distinct() %>%
    mutate(ctasPlain = ifelse(Iso3 == "CIV", "Cote d'Ivoire", CountryTerritoryArea)) %>%
    mutate(
        ctasPlain = ifelse(ctasPlain == "occupied Palestinian territory, including east Jerusalem",
            "Occupied Palestinian territory, including east Jerusalem",
            ctasPlain
        )
    ) %>%
    arrange(ctasPlain)
filter_ctas <- as.character(filter_ctas_raw$Iso3)
names(filter_ctas) <- filter_ctas_raw$CountryTerritoryArea

# move Kosovo to the bottom of the list
filter_ctas <- c(filter_ctas[filter_ctas != "XKX"], filter_ctas[filter_ctas == "XKX"])

amGroupsAvailable <- c(
    "Antibiotics" = "Antibacterials (ATC J01, A07AA, P01AB)",
    "Antifungals" = "Antimycotics and antifungals for systemic use (J02, D01B)",
    "Antivirals" = "Antivirals for systemic use (ATC J05)",
    "Antituberculosis medicines" = "Drugs for the treatment of tuberculosis (ATC J04A)",
    "Antimalarials" = "Antimalarials (ATC P01B)"
)

# filter_regions is used for the AMU data only, as global AMR now uses XMART source
amu_filter_regions <- EI_Countrydta$WHORegionName %>%
    unique() %>%
    sort()


# Plot-specific styling attributes ------------------------------------------------------------


# SET FONT VALUE FOR PLOTLY
P_GRAPH_TITLE_FONTSIZE <- 17
P_AXES_TITLE_FONTSIZE <- 16
P_TICK_FONTSIZE <- 16

P_FONT_FAMILY <- "Source Sans Pro"

# SET FONT VALUE FOR DOWNLOAD
P_DL_GRAPH_TITLE_FONTSIZE <- 19
P_DL_AXES_TITLE_FONTSIZE <- 18
P_DL_TICK_FONTSIZE <- 18

# SET FONT VALUE FOR PDF DOWNLOAD
P_PDF_PLOT_H <- 200
P_PDF_PLOT_W <- 500
P_PDF_AXES_TITLE_FONTSIZE <- 11
P_PDF_TICK_FONTSIZE <- 12
P_PDF_TICK_XAXIS_SMALL <- 10
P_PDF_PLOT_FONT_SIZE <- 11
P_PDF_AMC_PLOT_TITLE_SIZE <- 13

# breaks in plots for global AMR pdfs
PDF_coverage_plot_split <- 6


# Fig AMR attributes -----------------------------------------------------------


g_min_year <- 2016
g_max_year <- 2023
g_yearRange <- g_min_year:g_max_year
g_amr_year_range <- 2023:2020
g_specimen_lookup <- c(
    "Bloodstream" = "BLOOD", "Gastrointestinal" = "STOOL",
    "Gonorrhoea" = "UROGENITAL", "Urinary tract" = "URINE"
)

# Special variant for looking up the sdg name without affecting dropdowns
g_specimen_lookup_with_sdg <- c(
    g_specimen_lookup,
    "SDG" = "SDG"
)


g_amr_whoColours <- c("#FFFDCC", "#E2F0B7", "#C0E6A3", "#93D38B", "#49B95C", "#27934C", "#0B6735", "#004525")
g_enrolledColours <- c(
    "#3399FF" = "Enrolled in GLASS-AMR and GLASS-AMU",
    "#9900CC" = "Enrolled in GLASS-AMR",
    "#FF9900" = "Enrolled in GLASS-AMU"
)

# source files

source("source/util/utils.R")
source("source/util/lightbox.R")
source("source/util/readmore_util.R")
source("source/util/image-export.R")

source("source/pages/homepage.R")

source("source/pages/AMR/AMR_UI.R")
source("source/pages/AMR/AMR_Server.R")
source("source/pages/AMU/AMU_UI.R")
source("source/pages/AMU/AMU_Server.R")
source("source/pages/CTA/CTAProfiles_UI.R")
source("source/pages/CTA/CTAProfiles_Server.R")

source("source/pages/CTA/AMR_module/AMR_module_server.R")
source("source/pages/CTA/AMR_module/AMR_module_ui.R")




# Set up navigation -------------------------------------------------------


g_nav_pages <- c(
    "About the GLASS dashboard" = "home",
    "Global AMU data" = "amu",
    "Global AMR data" = "amr",
    "Country, territory or area profiles" = "cta-profiles"
)


# Construct router and home page ------------------------------------------


router <- router_ui(
    route("home", homepage_UI()),
    route("amu", AMU_UI("amu")),
    route("amr", AMR_UI("amr")),
    route("cta-profiles", CTAProfiles_UI("cta-profiles"))
)