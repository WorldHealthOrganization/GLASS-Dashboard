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
library(dplyr)
library(stringr)
library(data.table)
library(whomap)

# Read from CSV -----------------------------------------------------------


EI_Countrydta <- read.csv("data/AMR/EI_Countrydta_20250511.csv")


# Prepare data for use in dashboard ---------------------------------------


EI_Countrydta$CountryTerritoryArea[grep("C.te d'Ivoire", EI_Countrydta$CountryTerritoryArea)] <- "C\u00F4te d'Ivoire"
EI_Countrydta$CountryTerritoryArea[grep("Cura.ao", EI_Countrydta$CountryTerritoryArea)] <- "Cura\u00E7ao"

EI_Countrydta$CountryTerritoryArea[EI_Countrydta$CountryTerritoryArea == "Côte d'Ivoire"] <- "C\u00F4te d'Ivoire"
EI_Countrydta$CountryTerritoryArea[EI_Countrydta$CountryTerritoryArea == "Curaçao"] <- "Cura\u00E7ao"

# Save to RDS for quick access later --------------------------------------
saveRDS(EI_Countrydta, "data/EI_Countrydta.RDS")


# Pre-generate XMART reference data -----------------------------------------------------------


source("source/util/apiCommon.R")
g_region_mapping <- xm_get_region_mapping()
saveRDS(g_region_mapping, "data/XMART/XMART_region_mapping.RDS")


# Pre-generate static image outputs ---------------------------------------


source("source/preprocessing/generate_enrollment_map.R")
generate_enrollment_map(selectedYear = "2022", save_img = TRUE)
