# =============================================================================
# map_ad1_ad2.R — produces zm_ad1ad2map.png
# Extracted from int_map.R (lines 776–859)
# Manuscript reference: fig:literacymap  (Main paper §4.1) — admin-1 row
#                       also covers fig:ad2_map (Supplement §S6)  — admin-2 row
#
# Province (admin-1) and district (admin-2) maps of the female literacy rate
# comparing the design-based direct estimate, unit-level (M1), and area-level
# (M2) posterior means. Produced as a stacked 2-row map.
# =============================================================================

source(here::here("code", "figures", "_setup.R"))

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
ind       <- "ED_LITR_W_LIT"
res_path  <- CONFIG$zm_res_path
data_path <- CONFIG$zm_data_path
# =============================================================================

load(file.path(data_path, "poly.adm.RData"))
source(CONFIG$help_real_R)
load(file.path(CONFIG$zm_indicator_dir, "basic.Rdata"))

models1 <- qread(file.path(res_path, paste0(ind, "_models_ad1_withagg.qs")))
model2  <- qread(file.path(res_path, paste0(ind, "_models_ad2_2024_three.qs")))

M11 <- models1$M11
DD1 <- models1$DD1
M21 <- models1$M21

M1 <- model2$M1
DD <- model2$DD
M2 <- model2$M2

# ---- Admin-1 (province) map ----
out0 <- DD1$res.admin1[, c("admin1.name", "direct.est")]
out0$model <- "Admin-1: direct estimate"
colnames(out0)[2] <- "mean"
out1 <- M11$res.admin1[, c("admin1.name", "mean")]
out1$model <- "Admin-1: unit-level"
out2 <- M21$res.admin1[, c("admin1.name", "mean")]
out2$model <- "Admin-1: area-level"

out_ad1 <- rbind(out0, out1, out2)
out_ad1$model <- factor(out_ad1$model, levels = unique(out_ad1$model))

map1 <- mapPlot(
  data         = out_ad1,
  geo          = poly.adm1,
  by.data      = "admin1.name",
  by.geo       = "NAME_1",
  is.long      = TRUE,
  variable     = "model",
  value        = "mean",
  legend.label = "Mean",
  direction    = -1,
  ncol         = 3,
  size         = .05,
  border       = "gray50"
)

# ---- Admin-2 (district) map ----
out0 <- DD$res.admin2[, c("admin2.name.full", "direct.est")]
out0$model <- "Admin-2: direct estimate"
colnames(out0)[2] <- "mean"
out1 <- M1$res.admin2[, c("admin2.name.full", "mean")]
out1$model <- "Admin-2: unit-level"
out2 <- M2$res.admin2[, c("admin2.name.full", "mean")]
out2$model <- "Admin-2: area-level"

out_ad2 <- rbind(out0, out1, out2)
out_ad2$model <- factor(out_ad2$model, levels = unique(out_ad2$model))

map2 <- mapPlot(
  data         = out_ad2,
  geo          = poly.adm2,
  by.data      = "admin2.name.full",
  by.geo       = "admin2.name.full",
  is.long      = TRUE,
  variable     = "model",
  value        = "mean",
  legend.label = "Mean",
  direction    = -1,
  ncol         = 3,
  size         = .05,
  border       = "gray50"
)

mapall <- map1 / map2

ggsave(file.path(CONFIG$plot_dir, "zm_ad1ad2map.png"), plot = mapall,
       width = 7, height = 4, units = "in", dpi = 300)
