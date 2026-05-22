# ==============================================================================
# plotting copy.R — Zambia (LIT-3050) simulation + CV / oracle result figures
#
# Set `d` below; all simulation I/O and CV/oracle .RData loads use
# Zambia_data/{d} and Zambia_results/{d}.
# ==============================================================================
# =============================================================================
# PRE-SPECIFICATION — choose the simulation setting (the `d` label)
# =============================================================================
# Options used in the paper:
#   "LIT-3050"     — main §4.2, moderate sample size (50 clusters/stratum)
#   "LIT-3040"     — Supplement D / E, small sample size (40 clusters/stratum)
#   "LIT-3060-ad2" — Supplement F.1, 115 districts (60 clusters/stratum)
d <- "LIT-3050"
# =============================================================================

main_path <- here::here()

# remotes::install_github("richardli/surveyPrev")
# remotes::install_github("richardli/SUMMER")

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
  zm_data_path  = file.path(main_path, "Zambia_data"),
  zm_res_path   = file.path(main_path, "Zambia_results"),
  zm_res_d      = file.path(main_path, "Zambia_results", d),
  gates_zm_basic = file.path(main_path, "GATES", "Gates-results", "Results", "Zambia", "2024", "basic.Rdata"),
  gates_zm_results_dir = file.path(main_path, "GATES", "Gates-results", "Results", "Zambia", "2024"),
  help_real_R = here("code", "help.real.R"),
  plot_dir = file.path(main_path, "plot",d)
)

dir.create(CONFIG$plot_dir, showWarnings = FALSE)

# Helpers used by multiple sections (source once)
source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "helper.model.R"))
source(here("code", "helpers", "helper.score.R"))
res_path_note <- CONFIG$zm_res_d




