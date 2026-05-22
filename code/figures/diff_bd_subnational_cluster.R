
# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
nn        <- 50               # cap on number of simulation replicates to keep
admin_col <- "admin1.name"    # "admin1.name" (province) | "admin2.name.full" (district)
method    <- "cluster"        # this script uses cluster-level CV
# =============================================================================

###12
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

out_1_12<- get_bd_pair_59(
  D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
  long_var, long_V1, long_V2,
  model_a    = model_a,
  model_b    = model_b,
  admin_col  = admin_col,
  bd_col     = "bd_vardiff",
  pair_label = pair_label,
  aggregate=F
) %>% filter(method == "cluster")
out_1_12$diff.adj=-out_1_12$diff.adj


out_1<-out_1_12


cv5f_long_ad1 <- cvlong15f_admin1(D2, L2, pop = NULL, admin_col = admin_col)

cv5f_long_ad1 <- cv5f_long_ad1 %>% subset(method == "cluster")
oracle_longh <- oraclee1_admin(S0, L1, admin_col = admin_col)



area_levels <- sort(unique(out_1$admin1.name))
n_areas     <- length(area_levels)

# Same shapes as your BD plot
shared_shapes <- c(0:25)[seq_len(n_areas)]

# Same colors as ggplot2 default hue scale
shared_colors <- scales::hue_pal()(n_areas)

names(shared_shapes) <- area_levels
names(shared_colors) <- area_levels



subdiff_m12<-make_pairwise_plots_from_oracle2(
  cv5f_long_ad1,
  oracle_longh,
  admin_col    = "admin1.name",
  truth_col    = "se",
  score_col    = "error_civi",
  methods_keep = "cluster",
  models_use   = c("M1", "M2"),
  highlight    = NULL,
  shapes       = shared_shapes,
  colors       = shared_colors
) + guides(shape = guide_legend(title = "Admin 1"),
           color = guide_legend(title = "Admin 1"))

lim <- max(out_1$diff.adj, abs(out_1$final))

subbd_m12 <- ggplot(out_1 %>% mutate(label = "M2 - M1"),
                    aes(x = final, y = diff.adj, shape = admin1.name, color = admin1.name)) +
  # geom_polygon_pattern(
  #   data    = v_polygon,
  #   aes(x = x, y = y),
  #   pattern          = "stripe",
  #   fill             = "red",
  #   alpha            = 0.15,
  #   pattern_colour   = "red",
  #   pattern_alpha    = 0.2,
  #   pattern_density  = 0.3,
  #   pattern_spacing  = 0.02,
  #   pattern_angle    = 45,
  #   inherit.aes      = FALSE
  # ) +
  geom_ribbon(
    data = data.frame(x = seq(0, lim*3, length.out = 100)),
    aes(x = x, ymin = -x, ymax = x),
    fill = "red", alpha = 0.15, inherit.aes = FALSE
  ) +
  geom_point(size = 2.5, alpha = 0.9) +
  geom_abline(intercept = 0, slope =  1, linetype = "dashed", color = "grey40") +
  geom_abline(intercept = 0, slope = -1, linetype = "dashed", color = "grey40") +
  scale_shape_manual(values = shared_shapes) +
  scale_color_manual(values = shared_colors) +
  labs(x = "Error Bound", y = "CV MSE Difference", shape = "Admin 1", color = "Admin 1") +
  facet_wrap(~label) +
  # coord_cartesian(
  #   xlim = c(0, max(out_1$final) * 1.2),
  #   ylim = c(0, max(abs(out_1$diff.adj)) * 1.1)
  # ) +
  coord_equal(
    xlim = c(0, lim*1),
    ylim = c(-lim*.5, lim*.5)
  ) +
  theme_bw(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "right")


m12<-subdiff_m12|subbd_m12








###13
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

out_1_13<- get_bd_pair_59(
  D1 = D1, L1 = L1, D2 = D2, L2 = L2, S0 = S0,
  long_var, long_V1, long_V2,
  model_a    = model_a,
  model_b    = model_b,
  admin_col  = admin_col,
  bd_col     = "bd_vardiff",
  pair_label = pair_label,
  aggregate=F
) %>% filter(method == "cluster")
out_1_13$diff.adj=-out_1_13$diff.adj


out_1<-out_1_13


cv5f_long_ad1 <- cvlong15f_admin1(D2, L2, pop = NULL, admin_col = admin_col)

cv5f_long_ad1 <- cv5f_long_ad1 %>% subset(method == "cluster")
oracle_longh <- oraclee1_admin(S0, L1, admin_col = admin_col)



area_levels <- sort(unique(out_1$admin1.name))
n_areas     <- length(area_levels)

# Same shapes as your BD plot
shared_shapes <- c(0:25)[seq_len(n_areas)]

# Same colors as ggplot2 default hue scale
shared_colors <- scales::hue_pal()(n_areas)

names(shared_shapes) <- area_levels
names(shared_colors) <- area_levels



subdiff_m13<-make_pairwise_plots_from_oracle2(
  cv5f_long_ad1,
  oracle_longh,
  admin_col    = "admin1.name",
  truth_col    = "se",
  score_col    = "error_civi",
  methods_keep = "cluster",
  models_use   = c("M1", "M3"),
  highlight    = NULL,
  shapes       = shared_shapes,
  colors       = shared_colors
) + guides(shape = guide_legend(title = "Admin 1"),
           color = guide_legend(title = "Admin 1"))


lim <- max(out_1$diff.adj, abs(out_1$final))
subbd_m13 <- ggplot(out_1 %>% mutate(label = "M3 - M1"),
                    aes(x = final, y = diff.adj, shape = admin1.name, color = admin1.name)) +
  # geom_polygon_pattern(
  #   data    = v_polygon,
  #   aes(x = x, y = y),
  #   pattern          = "stripe",
  #   fill             = "red",
  #   alpha            = 0.15,
  #   pattern_colour   = "red",
  #   pattern_alpha    = 0.2,
  #   pattern_density  = 0.3,
  #   pattern_spacing  = 0.02,
  #   pattern_angle    = 45,
  #   inherit.aes      = FALSE
  # ) +
  geom_ribbon(
    data = data.frame(x = seq(0, lim*3, length.out = 100)),
    aes(x = x, ymin = -x, ymax = x),
    fill = "red", alpha = 0.15, inherit.aes = FALSE
  ) +
  geom_point(size = 2.5, alpha = 0.9) +
  geom_abline(intercept = 0, slope =  1, linetype = "dashed", color = "grey40") +
  geom_abline(intercept = 0, slope = -1, linetype = "dashed", color = "grey40") +
  scale_shape_manual(values = shared_shapes) +
  scale_color_manual(values = shared_colors) +
  labs(x = "Error Bound", y = "CV MSE Difference", shape = "Admin 1", color = "Admin 1") +
  facet_wrap(~label) +
  # coord_cartesian(
  #   xlim = c(0, max(out_1$final) * 1.2),
  #   ylim = c(0, max(abs(out_1$diff.adj)) * 1.1)
  # ) +
  coord_equal(
    xlim = c(0, lim*2),
    ylim = c(-lim, lim)
  ) +
  theme_bw(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "right")



m12<-subdiff_m12|subbd_m12

m13<-subdiff_m13|subbd_m13



com <- (m13 / m12) + plot_layout(guides = "collect")
com

library(cowplot)

library(ggplot2)
library(cowplot)

# 1) Main plots: remove legends from all four
p1 <- subdiff_m13 + theme(legend.position = "none")
p2 <- subbd_m13   + theme(legend.position = "none")
p3 <- subdiff_m12 + theme(legend.position = "none")
p4 <- subbd_m12   + theme(legend.position = "none")

# 2) Build one plot only for extracting the legend
legend_plot <- subdiff_m13 +
  scale_shape_manual(
    values = shared_shapes,
    name   = "Admin 1"
  ) +
  scale_color_manual(
    values = shared_colors,
    name   = "Admin 1"
  ) +
  theme(legend.position = "right")

# 3) Extract that legend
leg <- cowplot::get_legend(legend_plot)

# 4) Make the 2x2 grid of plots
grid <- cowplot::plot_grid(
  p1, p2, p3, p4,
  ncol = 2,
  align = "hv"
)

# 5) Add the legend as a separate column on the right
final_plot <- cowplot::plot_grid(
  grid, leg,
  ncol = 2,
  rel_widths = c(1, 0.18)
)

final_plot


ggsave(file.path(CONFIG$plot_dir, paste0(d,"bd_diff_subntl_cluster.pdf")), plot = final_plot,
       width = 9, height = 7, units = "in", dpi = 300)




# Flag 3 representative provinces
# highlight <- c("Northern", "Western", "Copperbelt", "Central")
# 
# out_1 <- out_1 %>%
#   mutate(highlight_grp = ifelse(.data[[admin_col]] %in% highlight,
#                                 .data[[admin_col]], "Other"))
# 
# create a polygon that IS the red V region
# v_polygon <- data.frame(
#   x = c(0,      10,  10,  0),
#   y = c(0,      10, -10,  0)
# )
# 
# 
# subbd_m13=ggplot(out_1, aes(x = final, y = (-diff.adj))) +
#   # Gray cloud for non-highlighted
#   geom_point(data = filter(out_1, highlight_grp == "Other"),
#              color = "grey75", size = 1.2, alpha = 0.5) +
#   geom_polygon_pattern(
#     data    = v_polygon,
#     aes(x = x, y = y),
#     pattern          = "stripe",
#     fill             = "red",
#     alpha            = 0.15,
#     pattern_colour   = "red",
#     pattern_alpha    = 0.2,
#     pattern_density  = 0.3,
#     pattern_spacing  = 0.02,
#     pattern_angle    = 45,
#     inherit.aes      = FALSE
#   ) +
#   # Highlighted provinces
#   geom_point(data = filter(out_1, highlight_grp != "Other"),
#              aes(shape = highlight_grp), size = 2, alpha = 0.8) +
#   geom_abline(intercept = 0, slope = 1,
#               linetype = "dashed", color = "grey40") +
#   geom_abline(intercept = 0, slope = -1,
#               linetype = "dashed", color = "grey40") +
#   scale_shape_manual(values = c(1, 2, 17,18)) +
#   coord_cartesian(
#     xlim = c(0, max(out_1$final) * 1.2),
#     ylim = c(0, max(abs(out_1$diff.adj)) * 1.1)
#   ) +
#   labs(x = "Bound",
#        y = "CV(M3)-CV(M1)",
#        shape = "Admin 1") +
#   theme_bw(base_size = 10) +
#   theme(panel.grid.minor = element_blank(),
#         legend.position = c(0.15, 0.85))





# ###
# 
# # Use all admin areas as shape groups
# out_1 <- out_1 %>%
#   mutate(area = .data[[admin_col]])
# 
# # Define enough shapes for your areas
# shape_vals <- c(0:25)
# 
# out_1 <- out_1 %>%
#   mutate(area = .data[[admin_col]])
# 
# subbd_m13 <- ggplot(out_1 |> mutate(label = "M3 - M1"), aes(x = final, y = -diff.adj, shape = area, color = area)) +
#   geom_polygon_pattern(
#     data    = v_polygon,
#     aes(x = x, y = y),
#     pattern          = "stripe",
#     fill             = "red",
#     alpha            = 0.15,
#     pattern_colour   = "red",
#     pattern_alpha    = 0.2,
#     pattern_density  = 0.3,
#     pattern_spacing  = 0.02,
#     pattern_angle    = 45,
#     inherit.aes      = FALSE
#   ) +
#   geom_point(size = 2.5, alpha = 0.9) +
#   geom_abline(intercept = 0, slope = 1,
#               linetype = "dashed", color = "grey40") +
#   geom_abline(intercept = 0, slope = -1,
#               linetype = "dashed", color = "grey40") +
#   scale_shape_manual(values = c(0:25)[seq_len(n_distinct(out_1$area))]) +
#   labs(
#     x = "Error Bound",
#     y = "CV MSE Difference",
#     shape = "Admin 1",
#     color = "Admin 1"
#   ) +
#   facet_wrap(~label) +
#   
#   coord_cartesian(
#     xlim = c(0, max(out_1$final) * 1.2),
#     ylim = c(0, max(abs(out_1$diff.adj)) * 1.1)
#   ) +
#   theme_bw(base_size = 10) +
#   theme(
#     panel.grid.minor = element_blank(),
#     # legend.position = c(0.15, 0.85)
#     legend.position = "right"
#     
#   )
