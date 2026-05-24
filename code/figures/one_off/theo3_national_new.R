source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)

library(dplyr)
library(ggplot2)

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
n_keep    <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
# =============================================================================

# ----------------------------
# Step 1: load data
# ----------------------------
load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "O1.RData"))
load(file.path(res_path_note, "O10.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))

n_keep <- 50

D1 <- D1[D1$nn <= n_keep, ]
L1 <- L1[L1$nn <= n_keep, ]
L2 <- L2[L2$nn <= n_keep&  L2$method=="household",]
D2 <- D2[D2$nn <= n_keep&  L2$method=="household",]




# ----------------------------
# Helper: compute bd + theo_ei for one pair
# ----------------------------
get_theo_pair <- function(models_use) {
  model_a <- models_use[1]
  model_b <- models_use[2]
  
  pair_label <- paste0(
    gsub("M", "", model_a),
    gsub("M", "", model_b)
  )
  
  pair_tag  <- paste0(model_a, model_b)
  lvar_file <- file.path(res_path_note, paste0("LVAR_", pair_tag, ".RData"))
  lcov_file <- file.path(res_path_note, paste0("Lcov_", pair_tag, ".RData"))
  
  if (!file.exists(lvar_file)) {
    stop("LVAR file not found for pair ", pair_tag, ": ", lvar_file)
  }
  if (!file.exists(lcov_file)) {
    stop("Lcov file not found for pair ", pair_tag, ": ", lcov_file)
  }
  
  load(lvar_file)  # loads LVAR
  load(lcov_file)  # loads Lvarcov
  
  long_var <- bind_rows(lapply(seq_along(LVAR), function(i) {
    data.frame(
      nn          = i,
      admin1.name = LVAR[[i]]$admin1.name,
      colvar      = LVAR[[i]]$colvar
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
  
  out_1 <- get_bd_pair_59(
    D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
    long_var, long_V1, long_V2,
    model_a    = model_a,
    model_b    = model_b,
    admin_col  = admin_col,
    bd_col     = "bd_totalpost",
    pair_label = pair_label,
    aggregate  = TRUE
  ) %>%
    filter(method == "household")
  
  
  out_2 <- get_bd_pair_59(
    D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
    long_var, long_V1, long_V2,
    model_a    = model_a,
    model_b    = model_b,
    admin_col  = admin_col,
    bd_col     = "bd51",
    pair_label = pair_label,
    aggregate  = TRUE
  ) %>%
    filter(method == "household")
  
  lf_a <- get_lf(
    D22 = D2[D2$model == model_a, ],
    L22 = L2[L2$model == model_a, ],
    S0 = S0,
    admin_col = admin_col
  )
  
  lf_b <- get_lf(
    D22 = D2[D2$model == model_b, ],
    L22 = L2[L2$model == model_b, ],
    S0 = S0,
    admin_col = admin_col
  )
  
  cov_by_grp_a <- get_cov_by_grp(lf_a, admin_col = admin_col)
  areas <- unique(cov_by_grp_a[[admin_col]])
  
  results_more <- compute_results_more(lf_a, lf_b, areas, "household")
  
  list(
    bd5      = out_2$final,
    theo_ei5 = abs(mean(results_more$theo_EI)),
    bd      = out_1$final,
    theo_ei = abs(mean(results_more$theo_ei)),
    label   = paste(model_a, "vs", model_b)
  )
}

# ----------------------------
# Step 2: compute only the two comparisons needed for theo
# ----------------------------

res12 <- get_theo_pair(c("M1", "M2"))


res13 <- get_theo_pair(c("M1", "M3"))

# ----------------------------
# Step 3: build data for theo plot
# ----------------------------
plot_df <- bind_rows(
  data.frame(value = res12$bd, group = res12$label),
  data.frame(value = res13$bd, group = res13$label)
)

theo_df <- data.frame(
  group = c(res12$label, res13$label),
  theo  = c(res12$theo_ei, res13$theo_ei)
)

# ----------------------------
# Step 4: theo plot
# ----------------------------
theo <- ggplot(plot_df, aes(x = "", y = value)) +
  geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  geom_point(
    data = theo_df,
    aes(x = "", y = theo),
    color = "red", shape = 18, size = 4
  ) +
  facet_wrap(~ group) +
  labs(title = "", x = "", y = "", tag = "") +
  theme_bw()

theo




ggsave(file.path(CONFIG$plot_dir, "theo3_national_new.pdf"), plot = theo,
       width = 8, height = 6, units = "in", dpi = 300)



# ----------------------------
# Step 3: build data for theo plot
# ----------------------------
plot_df <- bind_rows(
  data.frame(value = res12$bd5, group = res12$label),
  data.frame(value = res13$bd5, group = res13$label)
)

theo_df <- data.frame(
  group = c(res12$label, res13$label),
  theo  = c(res12$theo_ei5, res13$theo_ei5)
)
# ----------------------------
# Step 4: theo plot
# ----------------------------
theo <- ggplot(plot_df, aes(x = "", y = value)) +
  geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  geom_point(
    data = theo_df,
    aes(x = "", y = theo),
    color = "red", shape = 18, size = 4
  ) +
  facet_wrap(~ group) +
  labs(title = "", x = "", y = "", tag = "") +
  theme_bw()

theo




ggsave(file.path(CONFIG$plot_dir, "theo3_national_bd5.pdf"), plot = theo,
       width = 8, height = 6, units = "in", dpi = 300)




###### diff 

##13
{  
  load(file.path(res_path_note, "S00S10D10.RData"))
  load(file.path(res_path_note, "S0S1D1.RData"))
  load(file.path(res_path_note, "L10.RData"))
  load(file.path(res_path_note, "L1.RData"))
  
  load(file.path(res_path_note, "L2D20_normal.RData"))
  load(file.path(res_path_note, "L2D2_normal.RData"))
  
  
  nn <- 50
  # nn <- 8
  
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
  ) %>% filter(method == "household")
  
  # ggplot(out_1, aes(x = abs(diff.adj), y = final)) +
  #   geom_point(alpha = 0.7) +
  #     geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  #   geom_abline(intercept = 0, slope = 1) +
  #   # facet_wrap(~ .data[[admin_col]], nrow = 2) +
  #   labs(x = "Absolute difference of adjusted score",
  #        y = paste0("Bound")) +
  #   theme_bw()
  
  axis_max <- max(abs(out_1_13$diff.adj), out_1_13$final)
  
  bd13sc<-ggplot(out_1_13 |> mutate(label = "M1 vs M3"), 
                 aes(x = abs(diff.adj), y = final)) +
    geom_point(alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
    coord_equal(xlim = c(0, axis_max), ylim = c(0, axis_max)) +
    facet_wrap(~ label) +          # produces identical grey strip as boxplots
    labs(x = "Absolute difference of adjusted score",
         y = "Bound", tag = "C") +
    theme_bw()
  
  
  lf_M1 <- get_lf(D22 = D2[D2$model == models[1], ], L22 = L2[L2$model == models[1], ],
                  S0 = S0, admin_col = admin_col)
  lf_M2 <- get_lf(D22 = D2[D2$model == models[2], ], L22 = L2[L2$model == models[2], ],
                  S0 = S0, admin_col = admin_col)
  cov_by_grp_M1 <- get_cov_by_grp(lf_M1, admin_col = admin_col)
  cov_by_grp_M2 <- get_cov_by_grp(lf_M2, admin_col = admin_col)
  areas <- unique(cov_by_grp_M1[[admin_col]])
  
  results_more13 <- compute_results_more(lf_M1, lf_M2, areas, "household")
  
  
  theo_bd13<-abs(mean(results_more13$bd_theo))
  
  
  theo_ei13<-abs(mean(results_more13$theo_ei))
  bd13<-out_1_13$final
  # 
  # ggplot(data.frame(value = bd13), aes(x = "", y = value)) +
  #   geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  #   geom_hline(yintercept = theo_ei13, color = "red", linetype = "dashed", linewidth = 0.8) +
  #   annotate("text", x = 1.3, y = theo_ei13, 
  #            label = paste0("theo = ", round(theo_ei13, 6)), 
  #            color = "red", size = 3.5, hjust = 0) +
  #   labs(title = "BD", x = "", y = "value") +
  #   theme_bw()
}


##12
{
  
  load(file.path(res_path_note, "S00S10D10.RData"))
  load(file.path(res_path_note, "S0S1D1.RData"))
  load(file.path(res_path_note, "L10.RData"))
  load(file.path(res_path_note, "L1.RData"))
  
  load(file.path(res_path_note, "L2D20_normal.RData"))
  load(file.path(res_path_note, "L2D2_normal.RData"))
  
  
  nn <- 50
  # nn <- 8
  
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
  
  out_1_12 <- get_bd_pair_59(
    D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
    long_var, long_V1, long_V2,
    model_a    = model_a,
    model_b    = model_b,
    admin_col  = admin_col,
    bd_col     = "bd_vardiff",
    pair_label = pair_label,
    aggregate=TRUE
  ) %>% filter(method == "household")
  
  # ggplot(out_1, aes(x = abs(diff.adj), y = final)) +
  #   geom_point(alpha = 0.7) +
  #     geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  #   geom_abline(intercept = 0, slope = 1) +
  #   # facet_wrap(~ .data[[admin_col]], nrow = 2) +
  #   labs(x = "Absolute difference of adjusted score",
  #        y = paste0("Bound")) +
  #   theme_bw()
  
  axis_max <- max(abs(out_1_12$diff.adj), out_1_12$final)
  
  bd12sc<-ggplot(out_1_12 |> mutate(label = "M1 vs M2"), 
                 aes(x = abs(diff.adj), y = final)) +
    geom_point(alpha = 0.7) +
    geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
    coord_equal(xlim = c(0, axis_max), ylim = c(0, axis_max)) +
    facet_wrap(~ label) +          # produces identical grey strip as boxplots
    labs(x = "Absolute difference of adjusted score",
         y = "Bound", tag = "B") +
    theme_bw()
  
  lf_M1 <- get_lf(D22 = D2[D2$model == models[1], ], L22 = L2[L2$model == models[1], ],
                  S0 = S0, admin_col = admin_col)
  lf_M2 <- get_lf(D22 = D2[D2$model == models[2], ], L22 = L2[L2$model == models[2], ],
                  S0 = S0, admin_col = admin_col)
  cov_by_grp_M1 <- get_cov_by_grp(lf_M1, admin_col = admin_col)
  cov_by_grp_M2 <- get_cov_by_grp(lf_M2, admin_col = admin_col)
  areas <- unique(cov_by_grp_M1[[admin_col]])
  
  results_more12 <- compute_results_more(lf_M1, lf_M2, areas, "household")
  
  
  
  theo_bd12<-abs(mean(results_more12$bd_theo))
  
  theo_ei12<-abs(mean(results_more12$theo_ei))
  bd12<-out_1_12$final
  
  # ggplot(data.frame(value = bd12), aes(x = "", y = value)) +
  #   geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  #   geom_hline(yintercept = theo_ei12, color = "red", linetype = "dashed", linewidth = 0.8) +
  #   annotate("text", x = 1.3, y = theo_ei12, 
  #            label = paste0("theo = ", round(theo_ei12, 6)), 
  #            color = "red", size = 3.5, hjust = 0) +
  #   labs(title = "BD", x = "", y = "value") +
  #   theme_bw()
}



# Build long data
plot_df <- bind_rows(
  data.frame(value = bd12, group = "M1 vs M2"),
  data.frame(value = bd13, group = "M1 vs M3")
)

# Theoretical points
theo_df <- data.frame(
  group = c("M1 vs M2", "M1 vs M3"),
  theo  = c(theo_ei12,   theo_ei13)
)

# Theoretical points
theo_bd_df <- data.frame(
  group = c("M1 vs M2", "M1 vs M3"),
  theo_bd  = c(theo_bd12,   theo_bd13)
)

theo<-ggplot(plot_df, aes(x = "", y = value)) +
  geom_boxplot(fill = "lightblue", width = 0.4, outlier.size = 1) +
  geom_point(data = theo_df,
             aes(x = "", y = theo),
             color = "red", shape = 18, size = 4) +
  geom_point(data = theo_bd_df,
             aes(x = "", y = theo_bd),
             color = "blue", shape = 18, size = 4) +
  facet_wrap(~ group) +
  labs(title = "", x = "", y = "" ) +
  theme_bw()



ggsave(file.path(CONFIG$plot_dir, paste0(d,"theo3_national.pdf") ), plot = theo,
       width = 8, height = 6, units = "in", dpi = 300)


