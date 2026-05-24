# =============================================================================
# agg_cv_oracle.R — produces fig_13_agg_cv_oracle.pdf, fig_13_agg_cv_groupA.pdf
# Extracted from int_map.R (lines 359–523)
# Manuscript reference: candidate for fig:LIT-3060-ad2ad2_bd_diff_nntl_w
#                        (Supplement §S6 district CV-SSU)
#
# Three-panel scatter: CV score vs oracle MSE (left), pairwise CV-score
# differences for M1 vs M2 (middle) and M1 vs M3 (right). Repeated with
# full-sample oracle ("truth") and training-set oracle ("groupA").
# =============================================================================

source(here::here("code", "figures", "_setup.R"))

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)
nn            <- 50
admin_col     <- "admin1.name"
# =============================================================================

load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "O1.RData"))
load(file.path(res_path_note, "O10.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))

D1 <- D1[D1$nn <= nn, ]
L1 <- L1[L1$nn <= nn, ]
L2 <- L2[L2$nn <= nn, ]
D2 <- D2[D2$nn <= nn, ]
O1 <- O1[O1$nn <= nn, ]

oracle_long  <- oraclee1(S0, L1, admin_col = admin_col)
oracle_longh <- oraclelonghalf1(S0, L2, admin_col = admin_col)

or_name      <- "(M-truth)^2"
or_half_name <- "mean( (M_A-truth)^2 )"

pop       <- S0[, c(admin_col, "population")]
cv5f_long <- cvlong15f(D2, L2, pop, admin_col = admin_col)

oracle_longh_hh <- oracle_longh %>%
  dplyr::filter(method == "household") %>%
  dplyr::select(nn, model, mean_se)

cv_plot <- cv5f_long %>% dplyr::filter(method == "household")

df_sc_truth <- cv_plot %>%
  dplyr::left_join(
    oracle_long %>% dplyr::select(model, nn, mean_se),
    by = c("model", "nn")
  )

oracle_longh_ch <- oracle_longh %>%
  dplyr::filter(method == "household") %>%
  dplyr::select(nn, model, method, mean_se) %>%
  dplyr::rename(oracle_gA = mean_se)

df_sc_gA <- cv_plot %>%
  dplyr::left_join(oracle_longh_ch, by = c("model", "nn", "method"))

.lim_xy <- function(x, y) {
  v <- c(x, y); rg <- range(v, finite = TRUE, na.rm = TRUE)
  if (any(!is.finite(rg))) return(c(0, 1))
  pad <- diff(rg) * 0.05
  c(rg[1] - pad, rg[2] + pad)
}

lims_sc_truth <- .lim_xy(df_sc_truth$mean_se, df_sc_truth$score)
lims_sc_gA    <- .lim_xy(df_sc_gA$oracle_gA, df_sc_gA$score)

p_agg_truth <- ggplot2::ggplot(
  df_sc_truth,
  ggplot2::aes(x = mean_se, y = score, color = model, shape = model)
) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  ggplot2::geom_point(size = 2.2, alpha = 0.55) +
  ggplot2::facet_wrap(~method, nrow = 1) +
  ggplot2::scale_x_continuous(limits = lims_sc_truth) +
  ggplot2::scale_y_continuous(limits = lims_sc_truth) +
  ggplot2::coord_equal() +
  ggplot2::labs(x = "Full sample oracle", y = "CV household", tag = "A") +
  ggplot2::theme_bw(11) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")

p_agg_groupA <- ggplot2::ggplot(
  df_sc_gA,
  ggplot2::aes(x = oracle_gA, y = score, color = model, shape = model)
) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  ggplot2::geom_point(size = 2.2, alpha = 0.55) +
  ggplot2::facet_wrap(~method, nrow = 1) +
  ggplot2::scale_x_continuous(limits = lims_sc_gA) +
  ggplot2::scale_y_continuous(limits = lims_sc_gA) +
  ggplot2::coord_equal() +
  ggplot2::labs(x = "Set A oracle", y = "CV household", tag = "B") +
  ggplot2::theme_bw(11) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")

pairwise_agg_truth12 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "household"),
  oracle_long,
  bd = NULL, truth_col = "mean_se", score_col = "score",
  methods_keep = "household",
  models_use = c("M1", "M2")
) + ggplot2::labs(tag = "A")

pairwise_agg_truth13 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "household"),
  oracle_long,
  bd = NULL, truth_col = "mean_se", score_col = "score",
  methods_keep = "household",
  models_use = c("M1", "M3")
) + ggplot2::labs(tag = "C")

pairwise_agg_groupA12 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "household"),
  oracle_longh_hh,
  bd = NULL, truth_col = "mean_se", score_col = "score",
  methods_keep = "household",
  models_use = c("M1", "M2")
) + ggplot2::labs(tag = "B")

pairwise_agg_groupA13 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "household"),
  oracle_longh_hh,
  bd = NULL, truth_col = "mean_se", score_col = "score",
  methods_keep = "household",
  models_use = c("M1", "M3")
) + ggplot2::labs(tag = "C")

fig_13_agg_cv_oracle <- (p_agg_truth | pairwise_agg_truth12 | pairwise_agg_truth13)
fig_13_agg_cv_groupA <- (p_agg_groupA | pairwise_agg_groupA12 | pairwise_agg_groupA13)

ggplot2::ggsave(
  file.path(CONFIG$plot_dir, "fig_13_agg_cv_oracle.pdf"),
  plot = fig_13_agg_cv_oracle,
  width = 11, height = 4, units = "in", dpi = 300
)

ggplot2::ggsave(
  file.path(CONFIG$plot_dir, "fig_13_agg_cv_groupA.pdf"),
  plot = fig_13_agg_cv_groupA,
  width = 11, height = 4, units = "in", dpi = 300
)
