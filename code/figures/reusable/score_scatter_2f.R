source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)
# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
nn        <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
# =============================================================================

# ----------------------------
# Step 1: load data
# ----------------------------

models_use<-c("M1","M2","M3")
load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))

qfile  <- paste0(res_path_note, "/L3D3_2f_ALL.qs")
has_5f <- file.exists(qfile)
if (has_5f) {
  loaded_2f <- qread(qfile)
  L3 <- loaded_2f$L3[loaded_2f$L3$nn <= nn & loaded_2f$L3$model %in% models_use, ]
  D3 <- loaded_2f$D3[loaded_2f$D3$nn <= nn & loaded_2f$D3$model %in% models_use, ]
}


# ---------- shared objects ----------
pop     <- S0[, c(admin_col, "population")]
oracle1 <- oraclee1(S0, L1, admin_col = admin_col)
or_name <- "(M-truth)^2"




oracle1ad1 <- oraclelonghalf1_2f(S0, L3, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]

cv5f_long1 <- cvlong15f_2f(D3, L3, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_2f(D3, L3, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1ad1 %>% select(model, nn, method, true_mse = wmean_se)


df_long <- bind_rows(
  cv5f_long1 %>%
    left_join(oracle_df, by = c("model", "nn", "method")) %>%
    # filter(method == "household") %>%
    select(model, nn,method, true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted")),
  cv5f_long1cov %>%
    left_join(oracle_df, by = c("model", "nn", "method")) %>%
    # filter(method == "household") %>%
    select(model, nn,method, true_mse, cv_score=score_w) %>%
    mutate(estimator = "Adjusted+remainder")
)

df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted", "Adjusted+remainder"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims_A <- c(rng[1] - pad, rng[2] + pad)

# scoreA<-ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
#   geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
#   geom_point(size = 2.5, alpha = 0.5) +
#   facet_wrap(~ estimator, nrow = 1) +
#   scale_x_continuous(limits = lims) +
#   scale_y_continuous(limits = lims) +
#   coord_equal() +
#   labs(x = "Set A oracle error", y = "CV MSE",
#        color = "Model", shape = "Model") +
#   theme_bw(base_size = 12) +
#   theme(panel.grid.minor = element_blank(),
#         legend.position = "right")

scoreA <- ggplot(df_long,
                 aes(x = true_mse, y = cv_score,
                     color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_grid(method ~ estimator) +
  scale_x_continuous(limits = lims_A) +
  scale_y_continuous(limits = lims_A) +
  coord_equal() +
  labs(x = "Set A oracle error", y = "CV MSE",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")





oracle1 <- oraclee1(S0, L1, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]
cv5f_long1 <- cvlong15f_2f(D3, L3, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_2f(D3, L3, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1 %>% select(model, nn, true_mse = wmean_se)

df_longf <- bind_rows(
   cv5f_long1%>%   
     left_join(oracle_df, by = c("model", "nn")) %>%  
     select(model, nn, method,true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted")),
 cv5f_long1cov %>%  
   left_join(oracle_df, by = c("model", "nn")) %>% 
   select(model, nn, method, true_mse, cv_score=score_w) %>%
    mutate(estimator = "Adjusted+remainder")
)





df_longf$estimator <- factor(df_longf$estimator,
                            levels = c("Naive", "Adjusted", "Adjusted+remainder"))

rng  <- range(c(df_longf$true_mse, df_longf$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims_F <- c(rng[1] - pad, rng[2] + pad)

scoreFULL<-ggplot(df_longf,
                  aes(x = true_mse, y = cv_score,
                      color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_grid(method ~ estimator) +
  scale_x_continuous(limits = lims_F) +
  scale_y_continuous(limits = lims_F) +
  coord_equal() +
  labs(x = "Full data oracle error", y = "CV MSE",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")


com<-scoreFULL/scoreA




ggsave(file.path(CONFIG$plot_dir, paste0(d,"score_scatter_national_2f.pdf") ), plot = com,
       width = 8, height = 10, units = "in", dpi = 300)




###new version 04/04



models_use<-c("M1","M2","M3")
load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))

qfile  <- paste0(res_path_note, "/L3D3_2f_ALL.qs")
has_5f <- file.exists(qfile)
if (has_5f) {
  loaded_2f <- qread(qfile)
  L3 <- loaded_2f$L3[loaded_2f$L3$nn <= nn & loaded_2f$L3$model %in% models_use, ]
  D3 <- loaded_2f$D3[loaded_2f$D3$nn <= nn & loaded_2f$D3$model %in% models_use, ]
}

oracle1ad1 <- oraclelonghalf1_2f(S0, L3, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]

cv5f_long1 <- cvlong15f_2f(D3, L3, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_2f(D3, L3, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1ad1 %>% select(model, nn, method, true_mse = wmean_se)


df_long <- bind_rows(
  cv5f_long1 %>%
    left_join(oracle_df, by = c("model", "nn", "method")) %>%
    # filter(method == "household") %>%
    select(model, nn,method, true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted"))
  # cv5f_long1cov %>%
  #   left_join(oracle_df, by = c("model", "nn", "method")) %>%
  #   # filter(method == "household") %>%
  #   select(model, nn,method, true_mse, cv_score=score_w) %>%
  #   mutate(estimator = "Adjusted+remainder")
)

df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims_A <- c(rng[1] - pad, rng[2] + pad)

# scoreA<-ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
#   geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
#   geom_point(size = 2.5, alpha = 0.5) +
#   facet_wrap(~ estimator, nrow = 1) +
#   scale_x_continuous(limits = lims) +
#   scale_y_continuous(limits = lims) +
#   coord_equal() +
#   labs(x = "Set A oracle error", y = "CV MSE",
#        color = "Model", shape = "Model") +
#   theme_bw(base_size = 12) +
#   theme(panel.grid.minor = element_blank(),
#         legend.position = "right")

scoreA <- ggplot(df_long,
                 aes(x = true_mse, y = cv_score,
                     color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  # facet_grid(method ~ estimator) +
  facet_wrap(~ method+estimator, nrow = 1) +
  
  scale_x_continuous(limits = lims_A) +
  scale_y_continuous(limits = lims_A) +
  coord_equal() +
  labs(x = "Set A oracle MSE", y = "CV Score",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")





oracle1 <- oraclee1(S0, L1, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]
cv5f_long1 <- cvlong15f_2f(D3, L3, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_2f(D3, L3, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1 %>% select(model, nn, true_mse = wmean_se)

df_longf <- bind_rows(
  cv5f_long1%>%   
    left_join(oracle_df, by = c("model", "nn")) %>%  
    select(model, nn, method,true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted"))
  # cv5f_long1cov %>%  
  #   left_join(oracle_df, by = c("model", "nn")) %>% 
  #   select(model, nn, method, true_mse, cv_score=score_w) %>%
  #   mutate(estimator = "Adjusted+remainder")
)





df_longf$estimator <- factor(df_longf$estimator,
                             levels = c("Naive", "Adjusted"))

rng  <- range(c(df_longf$true_mse, df_longf$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims_F <- c(rng[1] - pad, rng[2] + pad)

scoreFULL<-ggplot(df_longf,
                  aes(x = true_mse, y = cv_score,
                      color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  # facet_grid(method ~ estimator) +
  facet_wrap(~ method+estimator, nrow = 1) +
  
  scale_x_continuous(limits = lims_F) +
  scale_y_continuous(limits = lims_F) +
  coord_equal() +
  labs(x = "Full data oracle MSE", y = "CV Scores",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")


com<-scoreFULL|scoreA




ggsave(file.path(CONFIG$plot_dir, paste0(d,"score_scatter_national_2f.pdf") ), plot = com,
       width = 12, height = 6, units = "in", dpi = 300)





library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# --- Oracle and CV data ---
oracle1 <- oraclee1(S0, L1, admin_col = admin_col)

pop <- S0[, c(admin_col, "population")]

cv5f_long1    <- cvlong15f_2f(D3, L3, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_2f(D3, L3, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1 %>%
  select(model, nn, true_mse = wmean_se)

# --- Long data for plotting ---
df_longf <- cv5f_long1 %>%
  left_join(oracle_df, by = c("model", "nn")) %>%
  select(model, nn, method, true_mse, score_un_w, score_w) %>%
  pivot_longer(
    cols = c(score_un_w, score_w),
    names_to = "estimator",
    values_to = "cv_score"
  ) %>%
  mutate(
    estimator = recode(
      estimator,
      score_un_w = "Naive",
      score_w    = "Adjusted"
    ),
    estimator = factor(estimator, levels = c("Naive", "Adjusted"))
  )

# --- Shared limits ---
rng <- range(c(df_longf$true_mse, df_longf$cv_score), na.rm = TRUE)
pad <- diff(rng) * 0.05
lims_F <- c(rng[1] - pad, rng[2] + pad)

# --- Full-data plot ---
scoreFULL <- ggplot(
  df_longf,
  aes(x = true_mse, y = cv_score, color = model, shape = model)
) +
  geom_abline(
    slope = 1, intercept = 0,
    linetype = "dashed", color = "gray50"
  ) +
  geom_point(size = 2, alpha = 0.6) +
  facet_wrap(~ method+estimator, nrow = 1) +
  
  # facet_grid(method ~ estimator) +
  coord_equal(xlim = lims_F, ylim = lims_F) +
  labs(
    x = "Full data oracle MSE",
    y = "CV Score",
    color = "Model",
    shape = "Model"
  ) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )



df_long$estimator <- factor(df_long$estimator, levels = c("Naive", "Adjusted"))

rng_A <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad_A <- diff(rng_A) * 0.05
lims_A <- c(rng_A[1] - pad_A, rng_A[2] + pad_A)

scoreA <- ggplot(
  df_long,
  aes(x = true_mse, y = cv_score, color = model, shape = model)
) +
  geom_abline(
    slope = 1, intercept = 0,
    linetype = "dashed", color = "gray50"
  ) +
  geom_point(size = 2, alpha = 0.6) +
  facet_wrap(~ method+estimator, nrow = 1) +
  coord_equal(xlim = lims_A, ylim = lims_A) +
  labs(
    x = "Set A oracle MSE",
    y = "CV Score",
    color = "Model",
    shape = "Model"
  ) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )


com <- scoreFULL/scoreA
com