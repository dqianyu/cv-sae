# =============================================================================
# bd_plot.R — produces bd_plot.pdf
# Extracted from int_map.R (lines 1322–1604)
# Manuscript reference: candidate for fig:S_LITbd51 (Supplement §S3,
# naive-CV-bound illustration)
#
# Three-panel plot: boxplots of bound values vs theoretical e_i for each
# model pair (left), per-area bound-vs-|score difference| scatters for
# M1 vs M2 (middle) and M1 vs M3 (right).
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

## ----- Pair: M1 vs M3 -----
{
  models_use <- c("M1", "M3")
  models     <- models_use
  model_a <- models_use[1]; model_b <- models_use[2]
  pair_label <- paste0(gsub("M", "", model_a), gsub("M", "", model_b))
  pair_tag   <- paste0(model_a, model_b)

  lvar_file <- paste0(res_path_note, "/LVAR_", pair_tag, ".RData")
  lcov_file <- paste0(res_path_note, "/Lcov_", pair_tag, ".RData")
  if (!file.exists(lvar_file)) stop("LVAR file not found for pair ", pair_tag, ": ", lvar_file)
  if (!file.exists(lcov_file)) stop("Lcov file not found for pair ", pair_tag, ": ", lcov_file)
  load(lvar_file); load(lcov_file)

  long_var <- bind_rows(lapply(seq_along(LVAR), function(i) {
    data.frame(nn = i, admin1.name = LVAR[[i]]$admin1.name, colvar = LVAR[[i]]$colvar)
  }))
  long_cov <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name, colcov = Lvarcov[[i]]$cov)
  }))
  long_V1 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name,
               V2 = Lvarcov[[i]][[paste0("var_", model_b)]])
  }))
  long_V2 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name,
               V2 = Lvarcov[[i]][[paste0("var_", model_a)]])
  }))

  out_1_13 <- get_bd_pair_59(
    D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
    long_var, long_V1, long_V2,
    model_a = model_a, model_b = model_b,
    admin_col = admin_col, bd_col = "bd_vardiff",
    pair_label = pair_label, aggregate = TRUE
  ) %>% filter(method == "household")

  axis_max <- max(abs(out_1_13$diff.adj), out_1_13$final)

  bd13sc <- ggplot(out_1_13 |> mutate(label = "M1 vs M3"),
                   aes(x = abs(diff.adj), y = final)) +
    geom_point(alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
    coord_equal(xlim = c(0, axis_max), ylim = c(0, axis_max)) +
    facet_wrap(~ label) +
    labs(x = "Absolute difference of adjusted score", y = "Bound", tag = "C") +
    theme_bw()

  lf_M1 <- get_lf(D22 = D2[D2$model == models[1], ], L22 = L2[L2$model == models[1], ],
                  S0 = S0, admin_col = admin_col)
  lf_M2 <- get_lf(D22 = D2[D2$model == models[2], ], L22 = L2[L2$model == models[2], ],
                  S0 = S0, admin_col = admin_col)
  cov_by_grp_M1 <- get_cov_by_grp(lf_M1, admin_col = admin_col)
  cov_by_grp_M2 <- get_cov_by_grp(lf_M2, admin_col = admin_col)
  areas <- unique(cov_by_grp_M1[[admin_col]])
  results_more13 <- compute_results_more(lf_M1, lf_M2, areas, "household")

  theo_ei13 <- abs(mean(results_more13$theo_ei))
  bd13      <- out_1_13$final
}

## ----- Pair: M1 vs M2 -----
{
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

  models_use <- c("M1", "M2")
  models     <- models_use
  model_a <- models_use[1]; model_b <- models_use[2]
  pair_label <- paste0(gsub("M", "", model_a), gsub("M", "", model_b))
  pair_tag   <- paste0(model_a, model_b)

  lvar_file <- paste0(res_path_note, "/LVAR_", pair_tag, ".RData")
  lcov_file <- paste0(res_path_note, "/Lcov_", pair_tag, ".RData")
  if (!file.exists(lvar_file)) stop("LVAR file not found for pair ", pair_tag, ": ", lvar_file)
  if (!file.exists(lcov_file)) stop("Lcov file not found for pair ", pair_tag, ": ", lcov_file)
  load(lvar_file); load(lcov_file)

  long_var <- bind_rows(lapply(seq_along(LVAR), function(i) {
    data.frame(nn = i, admin1.name = LVAR[[i]]$admin1.name, colvar = LVAR[[i]]$colvar)
  }))
  long_cov <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name, colcov = Lvarcov[[i]]$cov)
  }))
  long_V1 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name,
               V2 = Lvarcov[[i]][[paste0("var_", model_b)]])
  }))
  long_V2 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
    data.frame(nn = i, admin1.name = Lvarcov[[i]]$admin1.name,
               V2 = Lvarcov[[i]][[paste0("var_", model_a)]])
  }))

  out_1_12 <- get_bd_pair_59(
    D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
    long_var, long_V1, long_V2,
    model_a = model_a, model_b = model_b,
    admin_col = admin_col, bd_col = "bd_vardiff",
    pair_label = pair_label, aggregate = TRUE
  ) %>% filter(method == "household")

  axis_max <- max(abs(out_1_12$diff.adj), out_1_12$final)

  bd12sc <- ggplot(out_1_12 |> mutate(label = "M1 vs M2"),
                   aes(x = abs(diff.adj), y = final)) +
    geom_point(alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
    coord_equal(xlim = c(0, axis_max), ylim = c(0, axis_max)) +
    facet_wrap(~ label) +
    labs(x = "Absolute difference of adjusted score", y = "Bound", tag = "B") +
    theme_bw()

  lf_M1 <- get_lf(D22 = D2[D2$model == models[1], ], L22 = L2[L2$model == models[1], ],
                  S0 = S0, admin_col = admin_col)
  lf_M2 <- get_lf(D22 = D2[D2$model == models[2], ], L22 = L2[L2$model == models[2], ],
                  S0 = S0, admin_col = admin_col)
  cov_by_grp_M1 <- get_cov_by_grp(lf_M1, admin_col = admin_col)
  cov_by_grp_M2 <- get_cov_by_grp(lf_M2, admin_col = admin_col)
  areas <- unique(cov_by_grp_M1[[admin_col]])
  results_more12 <- compute_results_more(lf_M1, lf_M2, areas, "household")

  theo_ei12 <- abs(mean(results_more12$theo_ei))
  bd12      <- out_1_12$final
}

## ----- Combine into bd_plot -----
plot_df <- bind_rows(
  data.frame(value = bd12, group = "M1 vs M2"),
  data.frame(value = bd13, group = "M1 vs M3")
)

theo_df <- data.frame(
  group = c("M1 vs M2", "M1 vs M3"),
  theo  = c(theo_ei12,   theo_ei13)
)

theo <- ggplot(plot_df, aes(x = "", y = value)) +
  geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  geom_point(data = theo_df, aes(x = "", y = theo),
             color = "red", shape = 18, size = 4) +
  facet_wrap(~ group) +
  labs(title = "", x = "", y = "") +
  theme_bw()

bd_plot <- theo + bd12sc + bd13sc +
  plot_layout(ncol = 3, widths = c(1, 1, 1)) &
  theme(legend.position = "none")

ggsave(file.path(CONFIG$plot_dir, "bd_plot.pdf"), plot = bd_plot,
       width = 11, height = 4, units = "in", dpi = 300)
