# =============================================================================
# loao_real_int.R — produces zm_ad1_int.png
# Extracted from int_map.R (lines 861–902)
# Manuscript reference: fig:loao-admin1  (Supplement §S7)
#
# Province-level (admin-0 and admin-1) point estimates and intervals on the
# 2024 Zambia DHS — used as the panel showing unit-level / area-level fits
# alongside the design-based direct estimator (IID admin-1 LOAO context).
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

M11 <- models1$M11
DD1 <- models1$DD1
M21 <- models1$M21

p1 <- intervalPlot(
  admin = 1, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "Direct est",
  model = list(
    "Unit-level" = M11,
    "Area-level" = M21,
    "Direct est" = DD1
  )
)

p0 <- intervalPlot(
  admin = 0, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "Direct est",
  model = list(
    "Unit-level" = M11,
    "Area-level" = M21,
    "Direct est" = DD1
  )
)

intval <- p0 + p1 + plot_layout(widths = c(1, 2.5))

ggsave(file.path(CONFIG$plot_dir, "zm_ad1_int.png"), plot = intval,
       width = 8, height = 4, units = "in", dpi = 300)
