source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)
# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
n_keep    <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
# `make_scatter_plot()` below takes its own d / method / n_keep arguments
# =============================================================================

# ----------------------------
# Step 1: load data
# ----------------------------

#
# d <- "LIT-3050" d <- "LIT-3040" ,L2$method=="household",  L2$method=="cluster",
#

load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))



n_keep <- 50

D1 <- D1[D1$nn <= n_keep, ]
L1 <- L1[L1$nn <= n_keep, ]
L2 <- L2[L2$nn <= n_keep&  L2$method=="household", ] # 
D2 <- D2[D2$nn <= n_keep&  L2$method=="household", ]


pop     <- S0[, c(admin_col, "population")]
oracle1 <- oraclee1(S0, L1, admin_col = admin_col)
or_name <- "Oracle MSE"

oracle_longh <- oraclelonghalf1(S0, L2, admin_col = admin_col)
or_half_name <- "Set A MSE"

df <- oracle_longh %>%
  left_join(oracle1 %>% select(model, nn, true_mse = mean_se),
            by = c("model", "nn"))

rng  <- range(c(df$true_mse, df$wmean_se), na.rm = TRUE)
pad  <- diff(rng) * 0.08
lims <- c(rng[1] - pad, rng[2] + pad)



n50<-print(
  ggplot(df|> mutate(label = "50 clusters"), aes(x = true_mse, y = wmean_se, color = model, shape = model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    geom_point(size = 2) +
    facet_wrap(~ method, nrow = 1) +
    scale_x_continuous(limits = lims) +
    scale_y_continuous(limits = lims) +
    coord_equal() +
    facet_wrap(~ label) +
    labs(x = or_name, y = or_half_name,
         title = "",
         color = "model", shape = "model") +
    theme_bw(base_size = 12) +
    theme(panel.grid.minor = element_blank())
)




base_path <- CONFIG$zm_res_path
make_scatter_plot <- function(
    admin_col,
    d        = "LIT-3050",
    method   = "household",
    n_keep   = 50
) {

  base_path <- CONFIG$zm_res_path
  res_path_note <- file.path(base_path, d)
  
  # ── Load the right pair of data files ──────────────────────────────────────
  if (d == "LIT-3050") {
    load(file.path(res_path_note, "S00S10D10.RData"))   # → S0, S1, D1 ...
    load(file.path(res_path_note, "S0S1D1.RData"))
    load(file.path(res_path_note, "L10.RData"))         # → L1
    load(file.path(res_path_note, "L1.RData"))
    load(file.path(res_path_note, "L2D20_normal.RData")) # → L2, D2
    load(file.path(res_path_note, "L2D2_normal.RData"))
  } else if (d == "LIT-3040") {
    load(file.path(res_path_note, "S00S10D10.RData"))
    load(file.path(res_path_note, "S0S1D1.RData"))
    load(file.path(res_path_note, "L10.RData"))
    load(file.path(res_path_note, "L1.RData"))
    load(file.path(res_path_note, "L2D20_normal.RData"))
    load(file.path(res_path_note, "L2D2_normal.RData"))
  } else {
    stop("`d` must be 'LIT-3050' or 'LIT-3040'")
  }
  
  # ── Filter ─────────────────────────────────────────────────────────────────
  D1 <- D1[D1$nn <= n_keep, ]
  L1 <- L1[L1$nn <= n_keep, ]
  
  method_mask <- L2$method == method
  L2 <- L2[L2$nn <= n_keep & method_mask, ]
  D2 <- D2[D2$nn <= n_keep & method_mask, ]
  
  # ── Oracle computations ────────────────────────────────────────────────────
  oracle1      <- oraclee1(S0, L1, admin_col = admin_col)
  oracle_longh <- oraclelonghalf1(S0, L2, admin_col = admin_col)
  
  or_name      <- "Oracle MSE"
  or_half_name <- "Set A MSE"
  
  # ── Join ───────────────────────────────────────────────────────────────────
  df <- oracle_longh %>%
    left_join(
      oracle1 %>% select(model, nn, true_mse = mean_se),
      by = c("model", "nn")
    )
  
  # ── Axis limits ────────────────────────────────────────────────────────────
  rng  <- range(c(df$true_mse, df$wmean_se), na.rm = TRUE)
  pad  <- diff(rng) * 0.08
  lims <- c(rng[1] - pad, rng[2] + pad)
  
  # ── Label for facet strip ──────────────────────────────────────────────────
  n_clusters <- switch(d, "LIT-3050" = 50, "LIT-3040" = 40,
                       stop("unknown `d` value"))
  strip_label <- sprintf("%d clusters | %s", n_clusters, method)  
  # ── Plot ───────────────────────────────────────────────────────────────────
  p <- ggplot(
    df |> mutate(label = strip_label),
    aes(x = true_mse, y = wmean_se, color = model, shape = model)
  ) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    geom_point(size = 2) +
    facet_wrap(~ label) +
    scale_x_continuous(limits = lims) +
    scale_y_continuous(limits = lims) +
    coord_equal() +
    labs(
      x     = or_name,
      y     = or_half_name,
      title = "",
      color = "model",
      shape = "model"
    ) +
    theme_bw(base_size = 12) +
    theme(panel.grid.minor = element_blank())
  
  p
}




# All four combinations
plots <- list(
  make_scatter_plot( admin_col, d = "LIT-3050", method = "household"),
  # make_scatter_plot(res_path_note, admin_col, d = "LIT-3050", method = "cluster"),
  make_scatter_plot(admin_col, d = "LIT-3040", method = "household")
  # make_scatter_plot(res_path_note, admin_col, d = "LIT-3040", method = "cluster")
)

library(patchwork)
cvhousehold<-wrap_plots(plots, ncol = 2)+
  plot_layout(guides = "collect") &
  theme(legend.position = "right")






# All four combinations
plots <- list(
  make_scatter_plot( admin_col, d = "LIT-3050", method = "cluster"),
  # make_scatter_plot(res_path_note, admin_col, d = "LIT-3050", method = "cluster"),
  make_scatter_plot(admin_col, d = "LIT-3040", method = "cluster")
  # make_scatter_plot(res_path_note, admin_col, d = "LIT-3040", method = "cluster")
)

cvcluster<-wrap_plots(plots, ncol = 2)+
  plot_layout(guides = "collect") &
  theme(legend.position = "right")




ggsave(file.path(CONFIG$plot_dir, paste0(d,"OR_com_cvcluster.pdf") ), plot = cvcluster,
       width = 8, height = 4, units = "in", dpi = 300)
ggsave(file.path(CONFIG$plot_dir, paste0(d,"OR_com_cvhousehold.pdf") ), plot = cvhousehold,
       width = 8, height = 4, units = "in", dpi = 300)






