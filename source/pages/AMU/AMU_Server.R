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

source("source/util/amu_utils.R")
source("source/pages/AMU/AMU_figs/distribution_plot.R")
source("source/pages/AMU/country_data/country_data_server.R")
source("source/pages/AMU/antimicrobial_classes/am_classes_server.R")
source("source/pages/AMU/atc3/atc3_server.R")
source("source/pages/AMU/atc4/atc4_server.R")
source("source/pages/AMU/aware/aware_server.R")
source("source/pages/AMU/roa/roa_server.R")

AMU_Server <- function(id, activated) {

    moduleServer(id, function(input, output, session) {
        ns <- session$ns


        # Activate AMU modules on page load -----------------------------------------------------------


        obs <- observeEvent(activated(), {
            req(activated())
            message("Switching to Global AMU and activating module(s)...")

            amu_country_data_server("country-data")
            AMU_Antimicrobial_Classes_Server("am-classes")
            amu_use_by_aware_server("aware")
            amu_use_by_atc3_server("atc3")
            amu_use_by_atc4_server("atc4")
            amu_use_roa_server("roa")

            # destroy observeEvent after activation
            obs$destroy()
        })
    })
}
