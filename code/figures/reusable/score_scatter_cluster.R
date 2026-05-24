source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
n_keep    <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
method    <- "cluster"        # this script uses cluster-level CV
# =============================================================================

# ----------------------------
# Step 1: load data
# ----------------------------
load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
# load(file.path(res_path_note, "O1.RData"))
# load(file.path(res_path_note, "O10.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))

D1 <- D1[D1$nn <= n_keep, ]
L1 <- L1[L1$nn <= n_keep, ]
L2 <- L2[L2$nn <= n_keep&  L2$method=="cluster",]
D2 <- D2[D2$nn <= n_keep&  L2$method=="cluster",]


oracle1ad1<- oraclee1_admin(S0, L1, admin_col = admin_col)

cv5f_long1 <- cvlong15f_admin1(D2, L2, pop = NULL, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_ad1(D2, L2, S0,admin_col = admin_col)

df <- cv5f_long1 %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = se, admin_col),
            by = c("model", "nn", admin_col)) %>%
  filter(method == "cluster")

rng  <- range(c(df$true_mse, df$score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

or_name<-"Full data orcale error"

p1 <- ggplot(df, aes(x = true_mse, y = m.se, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Naive", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


p2 <- ggplot(df, aes(x = true_mse, y = error_civi, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


df <- cv5f_long1cov %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = se, admin_col),
            by = c("model", "nn", admin_col)) %>%
  filter(method == "cluster")
p3 <- ggplot(df, aes(x = true_mse, y = error_civi_bisq_last, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted+remainder", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


print(p1 / p2 / p3 + plot_layout(guides = "collect") & theme(legend.position = "right"))







oracle1ad1<- oraclelonghalf1_admin(S0, L2, admin_col = admin_col)

cv5f_long1 <- cvlong15f_admin1(D2, L2, pop = NULL, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov_ad1(D2, L2, S0,admin_col = admin_col)

df <- cv5f_long1 %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = mean_se_by_fold, admin_col,method),
            by = c("model", "nn", admin_col,"method")) %>%
  filter(method == "cluster")

rng  <- range(c(df$true_mse, df$score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

or_name<-"Full data orcale error"

p1 <- ggplot(df, aes(x = true_mse, y = m.se, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Naive", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


p2 <- ggplot(df, aes(x = true_mse, y = error_civi, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


df <- cv5f_long1cov %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = mean_se_by_fold, admin_col,method),
            by = c("model", "nn", admin_col,"method")) %>%
  filter(method == "cluster")
p3 <- ggplot(df, aes(x = true_mse, y = error_civi_bisq_last, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted+remainder", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


print(p1 / p2 / p3 + plot_layout(guides = "collect") & theme(legend.position = "right"))







oracle1ad1<- oraclelonghalf1(S0, L2, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]
cv5f_long1 <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)

df <- cv5f_long1 %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = wmean_se,method),
            by = c("model", "nn", "method")) %>%
  filter(method == "cluster")

rng  <- range(c(df$true_mse, df$score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

or_name<-"Full data orcale error"

p1 <- ggplot(df, aes(x = true_mse, y = score_un_w, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Naive", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


p2 <- ggplot(df, aes(x = true_mse, y = score_w, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())

cv5f_long1cov <- cvlong15f_cov(D2, L2, S0,  pop = pop, admin_col = admin_col)

df <- cv5f_long1cov %>%
  left_join(oracle1ad1 %>% select(model, nn, true_mse = wmean_se,method),
            by = c("model", "nn","method")) %>%
  filter(method == "cluster")
p3 <- ggplot(df, aes(x = true_mse, y = score_w, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  # facet_wrap(~ admin1.name, nrow = 2) +
  scale_x_continuous(limits = lims) + scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = or_name, y = "Adjusted+remainder", color = "Model", shape = "Model") +
  theme_bw(base_size = 12) + theme(panel.grid.minor = element_blank())


print(p1 | p2 | p3 + plot_layout(guides = "collect") & theme(legend.position = "right"))






oracle1ad1 <- oraclelonghalf1(S0, L2, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]

cv5f_long1 <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov(D2, L2, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1ad1 %>% select(model, nn, method, true_mse = wmean_se)

df_long <- bind_rows(
  cv5f_long1 %>%
    left_join(oracle_df, by = c("model", "nn", "method")) %>%
    filter(method == "cluster") %>%
    select(model, nn, true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted")),
  cv5f_long1cov %>%
    left_join(oracle_df, by = c("model", "nn", "method")) %>%
    filter(method == "cluster") %>%
    select(model, nn, true_mse, cv_score=score_w) %>%
    mutate(estimator = "Adjusted+remainder")
)

df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted", "Adjusted+remainder"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

scoreA<-ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ estimator, nrow = 1) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = "Set A oracle error", y = "CV MSE",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")







oracle1 <- oraclee1(S0, L1, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]

cv5f_long1 <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)
cv5f_long1cov <- cvlong15f_cov(D2, L2, S0, pop = pop, admin_col = admin_col)

oracle_df <- oracle1 %>% select(model, nn, true_mse = wmean_se)

df_long <- bind_rows(
  cv5f_long1%>%    filter(method == "cluster") %>%
    left_join(oracle_df, by = c("model", "nn")) %>%
    select(model, nn, true_mse, score_un_w, score_w) %>%
    pivot_longer(c(score_un_w, score_w),
                 names_to = "estimator", values_to = "cv_score") %>%
    mutate(estimator = recode(estimator,
                              score_un_w = "Naive",
                              score_w    = "Adjusted")),
  cv5f_long1cov %>%    filter(method == "cluster") %>%
    
    left_join(oracle_df, by = c("model", "nn")) %>%
    select(model, nn, true_mse, cv_score=score_w) %>%
    mutate(estimator = "Adjusted+remainder")
)





df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted", "Adjusted+remainder"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

scoreFULL<-ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ estimator, nrow = 1) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = "Full data oracle error", y = "CV MSE",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")



com<-scoreFULL/scoreA


ggsave(file.path(CONFIG$plot_dir, paste0(d,"score_scatter_national_cluster.pdf") ), plot = com,
       width = 8, height = 6, units = "in", dpi = 300)











# ----------------------------
# Step 1: load data
# ----------------------------
load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
# load(file.path(res_path_note, "O1.RData"))
# load(file.path(res_path_note, "O10.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))

n_keep <- 50

D1 <- D1[D1$nn <= n_keep, ]
L1 <- L1[L1$nn <= n_keep, ]
L2 <- L2[L2$nn <= n_keep&  L2$method=="cluster",]
D2 <- D2[D2$nn <= n_keep&  L2$method=="cluster",]


oracle1ad1 <- oraclelonghalf1(S0, L2, admin_col = admin_col)
pop <- S0[, c(admin_col, "population")]
cv5f_long1 <- cvlong15f(D2, L2, pop = pop, admin_col = admin_col)

oracle_df <- oracle1ad1 %>% select(model, nn, method, true_mse = wmean_se)

df_long <- cv5f_long1 %>%
  left_join(oracle_df, by = c("model", "nn", "method")) %>%
  filter(method == "cluster") %>%
  select(model, nn, true_mse, score_un_w, score_w) %>%
  pivot_longer(c(score_un_w, score_w),
               names_to = "estimator", values_to = "cv_score") %>%
  mutate(estimator = recode(estimator,
                            score_un_w = "Naive",
                            score_w    = "Adjusted"))

df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

scoreA <- ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ estimator, nrow = 1) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = "Set A oracle MSE", y = "CV score",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")

oracle1 <- oraclee1(S0, L1, admin_col = admin_col)

oracle_df <- oracle1 %>% select(model, nn, true_mse = wmean_se)

df_long <- cv5f_long1 %>%
  filter(method == "cluster") %>%
  left_join(oracle_df, by = c("model", "nn")) %>%
  select(model, nn, true_mse, score_un_w, score_w) %>%
  pivot_longer(c(score_un_w, score_w),
               names_to = "estimator", values_to = "cv_score") %>%
  mutate(estimator = recode(estimator,
                            score_un_w = "Naive",
                            score_w    = "Adjusted"))

df_long$estimator <- factor(df_long$estimator,
                            levels = c("Naive", "Adjusted"))

rng  <- range(c(df_long$true_mse, df_long$cv_score), na.rm = TRUE)
pad  <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)

scoreFULL <- ggplot(df_long, aes(x = true_mse, y = cv_score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  facet_wrap(~ estimator, nrow = 1) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x = "Full data oracle MSE", y = "CV score",
       color = "Model", shape = "Model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "right")

com <- scoreFULL / scoreA



ggsave(file.path(CONFIG$plot_dir, paste0(d,"score_scatter_national_cluster.pdf") ), plot = com,
       width = 8, height = 8, units = "in", dpi = 300)





