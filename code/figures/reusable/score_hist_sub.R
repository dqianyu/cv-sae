source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION — sample-size setting
d             <- "LIT-3050"
res_path_note <- file.path(CONFIG$zm_res_path, d)#############
####facet admin 1 histgram ####
#############

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
nn        <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
method    <- "household"      # "household" or "cluster"
# =============================================================================

load(file.path(res_path_note, "S00S10D10.RData"))
load(file.path(res_path_note, "S0S1D1.RData"))
load(file.path(res_path_note, "L10.RData"))
load(file.path(res_path_note, "L1.RData"))
load(file.path(res_path_note, "L2D20_normal.RData"))
load(file.path(res_path_note, "L2D2_normal.RData"))

method="household"
method="cluster"

nn <- 50

D1 <- D1[D1$nn <= nn, ]
L1 <- L1[L1$nn <= nn, ]
L2 <- L2[L2$nn <= nn, ]
D2 <- D2[D2$nn <= nn, ]

cv5f_long_ad1 <- cvlong15f_admin1(D2, L2, pop = NULL, admin_col = admin_col)

cv5f_long_ad1 <- cv5f_long_ad1 %>% subset(method == method)

p_hist <- ggplot(cv5f_long_ad1, aes(x = error_civi, fill = model, color = model)) +
  geom_histogram(alpha = 0.4, position = "identity", bins = 50) +
  facet_wrap(~ admin1.name, ncol = 5) +
  scale_fill_manual(values  = c("M1" = "#2166ac", "M2" = "#d6604d", "M3" = "#4dac26")) +
  scale_color_manual(values = c("M1" = "#2166ac", "M2" = "#d6604d", "M3" = "#4dac26")) +
  labs(title = "",
       x = "", y = "", fill = "Model", color = "Model") +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 7),   # shrink panel labels if crowded
    axis.text  = element_text(size = 6)
  )




ggsave(file.path(CONFIG$plot_dir,  paste0(d,"score_hist_sub_cluster.pdf")), plot = p_hist,
       width = 10, height = 6, units = "in", dpi = 300)
