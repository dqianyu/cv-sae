# =============================================================================
# _setup.R — shared boilerplate for every figure script in code/figures/.
#
# Source this from the top of any figure script with:
#   source(here::here("code", "figures", "_setup.R"))
#
# It sets up:
#   - libraries used across plotting scripts
#   - the CONFIG list (paths, GATES location)
#   - sources the helper function libraries
#   - flat plot output directory (plot/)
# =============================================================================

main_path <- here::here()

library(surveyPrev)
library(SUMMER)
library(patchwork)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(qs)
library(here)

CONFIG <- list(
  zm_data_path         = file.path(main_path, "Zambia_data"),
  zm_res_path          = file.path(main_path, "Zambia_results"),
  # Real-data indicator (currently the only one used: female literacy).
  # The matching basic.Rdata + <indicator>.qs live under Zambia_data/<indicator>/2024/.
  zm_indicator         = "ED_LITR_W_LIT",
  zm_indicator_dir     = file.path(main_path, "Zambia_data", "ED_LITR_W_LIT", "2024"),
  zm_indicator_basic   = file.path(main_path, "Zambia_data", "ED_LITR_W_LIT", "2024", "basic.Rdata"),
  help_real_R          = here("code", "helpers", "help.real.R"),
  # Flat plot output directory — every figure script writes here.
  plot_dir             = file.path(main_path, "plot")
)

dir.create(CONFIG$plot_dir, showWarnings = FALSE)

source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "helper.model.R"))
source(here("code", "helpers", "helper.score.R"))
