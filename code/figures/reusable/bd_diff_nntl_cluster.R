source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)
# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
nn        <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
method    <- "cluster"        # this script uses cluster-level CV
# =============================================================================

##### m3-m1


load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))


nn <- 50

D1 <- D1[D1$nn <= nn, ]
L1 <- L1[L1$nn <= nn, ]
L2 <- L2[L2$nn <= nn, ]
D2 <- D2[D2$nn <= nn, ]



models_use <- c("M1","M3")
models     <- models_use   # alias kept for legacy code

# Derived: the two models to compare pairwise
model_a <- models_use[1]   # e.g. "M3"  (was "M4")
model_b <- models_use[2]   # e.g. "M1"  (was "M2")
pair_label <- paste0(
  gsub("M", "", model_a),
  gsub("M", "", model_b)
)

pair_tag   <- paste0( model_a,model_b)    # model_a / model_b set in config block above
lvar_file  <- paste0(res_path_note, "/LVAR_", pair_tag, ".RData")
lcov_file  <- paste0(res_path_note, "/Lcov_", pair_tag, ".RData")

if (!file.exists(lvar_file))
  stop("LVAR file not found for pair ", pair_tag, ": ", lvar_file)
if (!file.exists(lcov_file))
  stop("Lcov file not found for pair ", pair_tag, ": ", lcov_file)

load(lvar_file)   # loads: LVAR
load(lcov_file)   # loads: Lvarcov

long_var <- bind_rows(lapply(seq_along(LVAR), function(i) {
  data.frame(
    nn          = i,
    admin1.name = LVAR[[i]]$admin1.name,
    colvar      = LVAR[[i]]$colvar
  )
}))

long_cov <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    colcov      = Lvarcov[[i]]$cov
  )
}))

long_V1 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    V2          = Lvarcov[[i]][[paste0("var_", model_b)]]
  )
}))

long_V2 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    V2          = Lvarcov[[i]][[paste0("var_", model_a)]]
  )
}))



out_1_13 <- get_bd_pair_59(
  D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
  long_var, long_V1, long_V2,
  model_a    = model_a,
  model_b    = model_b,
  admin_col  = admin_col,
  bd_col     = "bd_vardiff",
  pair_label = pair_label,
  aggregate=TRUE
) %>% filter(method == "cluster")
out_1_13$diff.adj.w=-out_1_13$diff.adj.w
pop <- S0[, c(admin_col, "population")]



admin_col="admin1.name"
oracle_long <- oraclee1(S0, L1, admin_col = admin_col)
cv5f_long <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)



#####



pairwise_agg_truth13 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "cluster"),
  oracle_long,
  bd = NULL,
  truth_col = "wmean_se",
  score_col = "score_w",
  methods_keep = "cluster",
  models_use = c("M1", "M3")
)



lim <- max(out_1_13$final.w, abs(out_1_13$diff.adj.w))

BD13<-ggplot(
  out_1_13 |> mutate(label = "M3 - M1"),
  aes(x = final.w, y = diff.adj.w)
) +
  geom_ribbon(
    data = data.frame(x = seq(0, lim*3, length.out = 100)),
    aes(x = x, ymin = -x, ymax = x),
    fill = "red", alpha = 0.15, inherit.aes = FALSE
  ) +
  geom_abline(intercept = 0, slope =  1, color = "red",
              linetype = "dashed") +
  geom_abline(intercept = 0, slope = -1, color = "red",
              linetype = "dashed") +
  geom_point(alpha = 0.4, size = 1.8) +
  coord_equal(
    xlim = c(0, lim*2),
    ylim = c(-lim*1, lim*1)
  ) +
  facet_wrap(~label) +
  labs(x = "Error Bound", y = "CV MSE Difference") +
  theme_bw()


m13<-pairwise_agg_truth13|BD13








load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))


nn <- 50


D1 <- D1[D1$nn <= nn, ]
L1 <- L1[L1$nn <= nn, ]
L2 <- L2[L2$nn <= nn, ]
D2 <- D2[D2$nn <= nn, ]

models_use <- c("M1","M2")
models     <- models_use   # alias kept for legacy code

# Derived: the two models to compare pairwise
model_a <- models_use[1]   # e.g. "M3"  (was "M4")
model_b <- models_use[2]   # e.g. "M1"  (was "M2")
pair_label <- paste0(
  gsub("M", "", model_a),
  gsub("M", "", model_b)
)

pair_tag   <- paste0( model_a,model_b)    # model_a / model_b set in config block above
lvar_file  <- paste0(res_path_note, "/LVAR_", pair_tag, ".RData")
lcov_file  <- paste0(res_path_note, "/Lcov_", pair_tag, ".RData")

if (!file.exists(lvar_file))
  stop("LVAR file not found for pair ", pair_tag, ": ", lvar_file)
if (!file.exists(lcov_file))
  stop("Lcov file not found for pair ", pair_tag, ": ", lcov_file)

load(lvar_file)   # loads: LVAR
load(lcov_file)   # loads: Lvarcov

long_var <- bind_rows(lapply(seq_along(LVAR), function(i) {
  data.frame(
    nn          = i,
    admin1.name = LVAR[[i]]$admin1.name,
    colvar      = LVAR[[i]]$colvar
  )
}))

long_cov <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    colcov      = Lvarcov[[i]]$cov
  )
}))

long_V1 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    V2          = Lvarcov[[i]][[paste0("var_", model_b)]]
  )
}))

long_V2 <- bind_rows(lapply(seq_along(Lvarcov), function(i) {
  data.frame(
    nn          = i,
    admin1.name = Lvarcov[[i]]$admin1.name,
    V2          = Lvarcov[[i]][[paste0("var_", model_a)]]
  )
}))


admin_col="admin1.name"
oracle_long <- oraclee1(S0, L1, admin_col = admin_col)
cv5f_long <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)





out_1_12 <- get_bd_pair_59(
  D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
  long_var, long_V1, long_V2,
  model_a    = model_a,
  model_b    = model_b,
  admin_col  = admin_col,
  bd_col     = "bd_vardiff",
  pair_label = pair_label,
  aggregate=TRUE
) %>% filter(method == "cluster")
out_1_12$diff.adj.w=-out_1_12$diff.adj.w


pairwise_agg_truth12 <- make_pairwise_plots_from_oracle(
  cv5f_long %>% dplyr::filter(method == "cluster"),
  oracle_long,
  bd = NULL,
  truth_col = "wmean_se",
  score_col = "score_w",
  methods_keep = "cluster",
  models_use = c("M1", "M2")
)



lim <- max(out_1_12$final.w, abs(out_1_12$diff.adj.w))

BD12<-ggplot(
  out_1_12 |> mutate(label = "M2 - M1"),
  aes(x = final.w, y = diff.adj.w)
) +
  geom_ribbon(
    data = data.frame(x = seq(0, lim*3, length.out = 100)),
    aes(x = x, ymin = -x, ymax = x),
    fill = "red", alpha = 0.15, inherit.aes = FALSE
  ) +
  geom_abline(intercept = 0, slope =  1, color = "red",
              linetype = "dashed") +
  geom_abline(intercept = 0, slope = -1, color = "red",
              linetype = "dashed") +
  geom_point(alpha = 0.4, size = 1.8) +
  coord_equal(
    xlim = c(0, lim*1),
    ylim = c(-lim*.5, lim*.5)
  ) +
  facet_wrap(~label) +
  labs(x = "Error Bound", y = "CV MSE Difference") +
  theme_bw()



m12<-pairwise_agg_truth12|BD12






com<-m13/m12




ggsave(file.path(CONFIG$plot_dir, paste0(d,"bd_diff_nntl_cluster.pdf")), plot = com,
       width = 7, height = 7, units = "in", dpi = 300)







