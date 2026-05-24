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

load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "O1.RData"))
# load(file.path(res_path_note, "O10.RData"))


nn <- 50
# nn <- 8

D1 <- D1[D1$nn <= nn, ]
L1 <- L1[L1$nn <= nn, ]
O1 <- O1[O1$nn <= nn, ]

qfile <- file.path(res_path_note, "L3D3_2f_ALL.qs")
if (file.exists(qfile)) {
  # Load the first matching file
  loaded_data1 <- qread(qfile)
  L3=loaded_data1$L3
  D3=loaded_data1$D3
}

admin_col="admin1.name"
pop <- S0[, c(admin_col, "population")]

oracle_long <- oraclee1(S0, L1, admin_col = admin_col)

or_name <- "(M-truth)^2"
or_half_name <- "mean( (M_A-truth)^2 )"


# names(O1)[names(O1) == "mean"] <- "direct.est"
loao_long <- LOAO1(O1, D1, pop, method = "LOAO") # admin_col = admin_col,



combined_long <- bind_rows(
  loao_long
)

df <- combined_long %>%
  left_join(
    oracle_long %>% select(model, nn, true_mse = mean_se),
    by = c("model", "nn")
  )

# Set common x/y limits
all_vals <- c(df$true_mse, df$score_w)
rng <- range(all_vals, na.rm = TRUE)
pad <- diff(rng) * 0.05
lims <- c(rng[1] - pad, rng[2] + pad)
df <- df %>%
  mutate(method = factor(method, levels = c("cluster", "household", "LOAO")))

# Create plot#|> mutate(label = "M3 - M1"),
loaoplot<-ggplot(df |> mutate(label = "M3 vs M1"),  aes(x = true_mse, y = score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5, alpha = 0.5) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(
    x = "Oracle MSE", 
    y = "LOAO score", 
    color = "Model", 
    shape = "Model"
  ) +
  facet_wrap(~label) +
  
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )



pairwise_agg_truth13_loao <- make_pairwise_plots_from_oracle(
  combined_long ,
  oracle_long,
  bd = NULL,
  truth_col = "wmean_se",
  score_col = "score_w",
  methods_keep = "LOAO",
  models_use = c("M1", "M3")
)


LOAOALL<-loaoplot|pairwise_agg_truth13_loao

ggsave(file.path(CONFIG$plot_dir, "loao.pdf"), plot = LOAOALL,
       width = 10, height = 5, units = "in", dpi = 300)






