source(here::here("code", "figures", "_setup.R"))


intervalPlot1 <- function(admin = 0, compare = FALSE, model = NULL, group = FALSE,
                         sort_by = NULL, decreasing = FALSE, facet = TRUE) {
  if (compare) {
    if (admin == 0) {
      # ---- admin 0 (unchanged) ----
      dt = data.frame(mean = NA, lower = NA, upper = NA, model = NA, group = NA)
      for (i in 1:length(model)) {
        if (!is.null(model[[i]]$agg.natl) && colnames(model[[i]]$agg.natl[1]) == "direct.est") {
          colnames(model[[i]]$agg.natl)[colnames(model[[i]]$agg.natl) == "direct.est"] <- "mean"
          colnames(model[[i]]$agg.natl)[colnames(model[[i]]$agg.natl) == "direct.lower"] <- "lower"
          colnames(model[[i]]$agg.natl)[colnames(model[[i]]$agg.natl) == "direct.upper"] <- "upper"
          model[[i]]$agg.natl$model = names(model[i])
          dt[i, ] = model[[i]]$agg.natl[, c("mean", "lower", "upper", "model")]
        } else if (!is.null(model[[i]]$res.admin0)) {
          colnames(model[[i]]$res.admin0)[colnames(model[[i]]$res.admin0) == "direct.est"] <- "mean"
          colnames(model[[i]]$res.admin0)[colnames(model[[i]]$res.admin0) == "direct.lower"] <- "lower"
          colnames(model[[i]]$res.admin0)[colnames(model[[i]]$res.admin0) == "direct.upper"] <- "upper"
          model[[i]]$res.admin0$model = names(model[i])
          dt[i, ] = model[[i]]$res.admin0[, c("mean", "lower", "upper", "model")]
        } else {
          model[[i]]$agg.natl$model = names(model[i])
          dt[i, ] = model[[i]]$agg.natl[, c("mean", "lower", "upper", "model")]
        }
      }
      if (group) {
        allgroup <- NULL
        for (i in 1:length(model)) {
          dt[i, ]$group = model[[i]]$group
          allgroup <- c(allgroup, model[[i]]$group)
        }
        dt$group <- factor(dt$group, levels = unique(allgroup))
      }
      rownames(dt) <- dt$model
      dt$model <- factor(dt$model, levels = names(model))
      if (group) {
        ggplot(dt, aes(y = model, x = mean, group = group)) +
          geom_point(aes(shape = group)) +
          geom_errorbarh(aes(xmin = lower, xmax = upper), alpha = 1, height = 0.1) +
          theme_bw()
      } else {
        ggplot(dt, aes(y = model, x = mean)) +
          geom_point() +
          geom_errorbarh(aes(xmin = lower, xmax = upper), alpha = 1, height = 0.1) +
          theme_bw()
      }
      
    } else if (admin == 1) {
      # ---- admin 1 (unchanged) ----
      n.region.all <- 0
      for (i in 1:length(model)) {
        n.region <- dim(model[[i]]$agg.admin1)[1]
        if (is.null(n.region)) n.region <- dim(model[[i]]$res.admin1)[1]
        if (is.null(n.region)) stop(paste0("Cannot parse model object: ", i))
        n.region.all <- n.region.all + n.region
      }
      dt <- data.frame(admin1.name = rep(NA, n.region.all),
                       mean = rep(NA, n.region.all), lower = rep(NA, n.region.all),
                       upper = rep(NA, n.region.all), model = rep(NA, n.region.all),
                       group = rep(NA, n.region.all))
      allgroup <- NULL; counter <- 1
      for (i in 1:length(model)) {
        if (is.null(model[[i]]$agg.admin1)) {
          if (colnames(model[[i]]$res.admin1)[2] == "direct.est") {
            colnames(model[[i]]$res.admin1)[colnames(model[[i]]$res.admin1) == "direct.est"] <- "mean"
            colnames(model[[i]]$res.admin1)[colnames(model[[i]]$res.admin1) == "direct.lower"] <- "lower"
            colnames(model[[i]]$res.admin1)[colnames(model[[i]]$res.admin1) == "direct.upper"] <- "upper"
          }
          model[[i]]$res.admin1$model = names(model[i])
          if (!is.null(model[[i]]$res.admin1$type))
            model[[i]]$res.admin1 = model[[i]]$res.admin1[model[[i]]$res.admin1$type == "full", ]
          dd = dim(model[[i]]$res.admin1)[1]
          dt[counter:(counter + dd - 1), ] = model[[i]]$res.admin1[, c("admin1.name", "mean", "lower", "upper", "model")]
          counter <- counter + dd
        } else {
          if (colnames(model[[i]]$agg.admin1)[2] == "direct.est") {
            colnames(model[[i]]$agg.admin1)[colnames(model[[i]]$agg.admin1) == "direct.est"] <- "mean"
            colnames(model[[i]]$agg.admin1)[colnames(model[[i]]$agg.admin1) == "direct.lower"] <- "lower"
            colnames(model[[i]]$agg.admin1)[colnames(model[[i]]$agg.admin1) == "direct.upper"] <- "upper"
          }
          model[[i]]$agg.admin1$model = names(model[i])
          if (!is.null(model[[i]]$agg.admin1$type))
            model[[i]]$agg.admin1 = model[[i]]$agg.admin1[model[[i]]$agg.admin1$type == "full", ]
          dd = dim(model[[i]]$agg.admin1)[1]
          dt[counter:(counter + dd - 1), 1:5] = model[[i]]$agg.admin1[, c("admin1.name", "mean", "lower", "upper", "model")]
          counter <- counter + dd
        }
        if (group) {
          if (is.null(model[[i]]$group)) stop(paste0("Input model ", i, " missing group info"))
          dt[(1 + (i - 1) * dd):(i * dd), ]$group = model[[i]]$group
          allgroup <- c(allgroup, model[[i]]$group)
        }
      }
      dt <- dt[!is.na(dt$model), ]
      dt$model <- factor(dt$model, levels = names(model))
      if (!is.null(group)) dt$group <- factor(dt$group, levels = unique(allgroup))
      if (!is.null(sort_by) && sort_by %in% dt$model) {
        tmp <- subset(dt, model == sort_by)
        tmp$mean_to_order <- tmp$mean
        tmp$mean_to_order[is.na(tmp$mean_to_order)] <- min(tmp$mean, na.rm = TRUE)
        dt <- left_join(dt, tmp[, c("admin1.name", "mean_to_order")])
      } else {
        dt$mean_to_order <- NA
      }
      ggplot(dt, aes(x = reorder(admin1.name, mean_to_order, decreasing = decreasing),
                     y = mean, group = model, color = model)) +
        geom_point(position = position_dodge(width = 0.8)) +
        geom_errorbar(aes(ymin = lower, ymax = upper, group = model),
                      alpha = 0.8, position = position_dodge(width = 0.8), width = 0.1) +
        scale_color_brewer(palette = "Set1") + theme_bw() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
              axis.text.y = element_text(size = 10),
              legend.title = element_text(size = 10),
              legend.text = element_text(size = 10),
              legend.key.size = unit(1.5, "lines")) +
        labs(title = "", x = "Region", y = "value")
      
    } else if (admin == 2) {
      # ---- admin 2 ----
      n.region.all <- 0
      for (i in 1:length(model)) {
        n.region <- dim(model[[i]]$res.admin2)[1]
        n.region.all <- n.region.all + n.region
      }
      dt <- data.frame(admin2.name.full = rep(NA, n.region.all),
                       mean = rep(NA, n.region.all), lower = rep(NA, n.region.all),
                       upper = rep(NA, n.region.all), model = rep(NA, n.region.all),
                       group = rep(NA, n.region.all), admin1.name = rep(NA, n.region.all),
                       admin2.name = rep(NA, n.region.all))
      allgroup <- NULL; counter <- 1
      for (i in 1:length(model)) {
        if (colnames(model[[i]]$res.admin2)[2] == "direct.est") {
          colnames(model[[i]]$res.admin2)[colnames(model[[i]]$res.admin2) == "direct.est"] <- "mean"
          colnames(model[[i]]$res.admin2)[colnames(model[[i]]$res.admin2) == "direct.lower"] <- "lower"
          colnames(model[[i]]$res.admin2)[colnames(model[[i]]$res.admin2) == "direct.upper"] <- "upper"
        }
        model[[i]]$res.admin2$model = names(model[i])
        if (!is.null(model[[i]]$res.admin2$type))
          model[[i]]$res.admin2 = model[[i]]$res.admin2[model[[i]]$res.admin2$type == "full", ]
        dd = dim(model[[i]]$res.admin2)[1]
        dt[counter:(counter + dd - 1), c(1:5, 7, 8)] = model[[i]]$res.admin2[,
                                                                             c("admin2.name.full", "mean", "lower", "upper", "model", "admin1.name", "admin2.name")]
        counter <- counter + dd
        if (group) {
          if (is.null(model[[i]]$group)) stop(paste0("Input model ", i, " missing group info"))
          dt[(1 + (i - 1) * dd):(i * dd), ]$group = model[[i]]$group
          allgroup <- c(allgroup, model[[i]]$group)
        }
      }
      dt <- dt[!is.na(dt$model), ]
      dt$model <- factor(dt$model, levels = names(model))
      if (!is.null(group)) dt$group <- factor(dt$group, levels = unique(allgroup))
      
      if (!is.null(sort_by) && sort_by %in% dt$model) {
        tmp <- subset(dt, model == sort_by)
        tmp$mean_to_order <- tmp$mean
        tmp$mean_to_order[is.na(tmp$mean_to_order)] <- min(tmp$mean, na.rm = TRUE)
        dt <- left_join(dt, tmp[, c("admin2.name.full", "mean_to_order")])
      } else {
        dt$mean_to_order <- NA
      }
      
      # ---- NEW: single panel when facet = FALSE ----
      if (!facet) {
        ggplot(dt, aes(x = reorder(admin2.name.full, mean_to_order,
                                   decreasing = decreasing),
                       y = mean, group = model, color = model)) +
          geom_point(position = position_dodge(width = 0.8), size = 0.8) +
          geom_errorbar(aes(ymin = lower, ymax = upper, group = model),
                        alpha = 0.8, position = position_dodge(width = 0.8),
                        width = 0.1) +
          scale_color_brewer(palette = "Set1") + theme_bw() +
          theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 5),
                axis.text.y = element_text(size = 10),
                legend.title = element_text(size = 10),
                legend.text  = element_text(size = 10),
                legend.key.size = unit(1.5, "lines")) +
          labs(title = "", x = "District", y = "value")
        
      } else if (group) {
        ggplot(dt, aes(x = reorder(admin2.name, mean_to_order, decreasing = decreasing),
                       y = mean, color = group, shape = model)) +
          geom_point(position = position_dodge(width = 0.8)) +
          scale_shape_manual(values = c(0:5, 15:25)) +
          geom_errorbar(aes(ymin = lower, ymax = upper),
                        alpha = 0.8, position = position_dodge(width = 0.8), width = 0.1) +
          scale_color_brewer(palette = "Set1") + theme_bw() +
          theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
                axis.text.y = element_text(size = 10),
                legend.title = element_text(size = 10),
                legend.text = element_text(size = 10),
                legend.key.size = unit(1.5, "lines")) +
          labs(title = "", x = "Region", y = "value") +
          facet_wrap(~admin1.name, scales = "free_x")
        
      } else {
        ggplot(dt, aes(x = reorder(admin2.name, mean_to_order, decreasing = decreasing),
                       y = mean, group = model, color = model)) +
          geom_point(position = position_dodge(width = 0.8)) +
          scale_shape_manual(values = c(0:5, 15:25)) +
          geom_errorbar(aes(ymin = lower, ymax = upper, group = model),
                        alpha = 0.8, position = position_dodge(width = 0.8), width = 0.1) +
          scale_color_brewer(palette = "Set1") + theme_bw() +
          theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
                axis.text.y = element_text(size = 10),
                legend.title = element_text(size = 10),
                legend.text = element_text(size = 10),
                legend.key.size = unit(1.5, "lines")) +
          labs(title = "", x = "Region", y = "value") +
          facet_wrap(~admin1.name, scales = "free_x")
      }
    }
  }
}


# =============================================================================
# Setup
# =============================================================================
library(sf)
library(ggplot2)
library(dplyr)
library(patchwork)
library(cowplot)
library(qs)
library(surveyPrev)
library(SUMMER)
library(here)

source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "help.real.R"))

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
indicator <- CONFIG$zm_indicator  # DHS indicator code (women who are literate)
# =============================================================================

# Paths
results_path <- CONFIG$zm_indicator_dir
res_path     <- CONFIG$zm_res_path
data_path    <- CONFIG$zm_data_path
plot.path    <- CONFIG$plot_dir

# Spatial objects: geo (cluster GPS) from basic.Rdata; polygons from poly.adm.RData
load(file.path(results_path, "basic.Rdata"))  # geo
load(here(data_path, "poly.adm.RData"))        # poly.adm1, poly.adm2

# Admin info
cluster.info <- surveyPrev::clusterInfo(geo = geo, poly.adm1 = poly.adm1, poly.adm2 = poly.adm2)
admin.info1  <- surveyPrev::adminInfo(poly.adm = poly.adm1, admin = 1,
                                      by.adm = "NAME_1", agg.pop = ZambiaPopWomen$admin1_pop)

# =============================================================================
# Load models
# =============================================================================
indicator <- "ED_LITR_W_LIT"

# Admin-1 CV bundle: DD, M11, M21, M31, M11c/M21c/M31c, M11h/M21h/M31h
models_ad1 <- qs::qread(file.path(res_path, paste0(indicator, "_models_ad1m1m3.qs")))
list2env(models_ad1, envir = .GlobalEnv)

# Aliases used in intervalPlot and compute_out calls below
M1 <- M11
M2 <- M21
M3 <- M31

# Admin-2 bundle: DD, M1, M2, M3, M1c/M2c/M3c, M1h/M2h/M3h
# Rename with "2" suffix to avoid clobbering admin-1 objects
models_ad2 <- qs::qread(file.path(res_path, paste0(indicator, "_models_ad2_2024_three.qs")))
DD2  <- models_ad2$DD
M12  <- models_ad2$M1
M22  <- models_ad2$M2
M32  <- models_ad2$M3
M12h <- models_ad2$M1h
M22h <- models_ad2$M2h
M32h <- models_ad2$M3h

# =============================================================================
# Plot 1: int_real6.pdf
# =============================================================================
int_real <- intervalPlot(
  admin = 1, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "Direct estimates",
  model = list(
    "Direct estimates" = DD,
    "M1"       = M1,
    "M2"      = M2,
    "M3"    = M3
  )
) +
  labs(y = "Proportion of women who are literate", x = NULL, color = NULL) +
  theme(
    legend.position   = c(0.84, 0.82),
    legend.background = element_rect(fill = "white", color = "grey80"),
    aspect.ratio      = 0.8
  )

ggsave(file.path(plot.path, "int_real6.pdf"), plot = int_real,
       width = 6, height = 6, units = "in", dpi = 300)

# =============================================================================
# Plot 2: final_plot_real1.pdf
# =============================================================================
ind <- indicator

# --- M1 vs M3 ---
out <- compute_out( M31h,M11h, DD = DD, M1 = M21, M2 = M31,
                   "M3-M1", admin_col = "admin1.name") %>%
  mutate(indicator = ind)
out$bdtotalpost=out$bdtotalpost
sc1  <- make_scatter(out, ei = "diffmse2", metric = "bdtotalpost") +
  coord_equal(xlim = c(0, 0.05), ylim = c(-0.025, 0.025))
dat1 <- make_map_dat(out, "M3-M1", ei = "diffmse2", metric = "bdtotalpost")
map1 <- make_map(dat1, "M3-M1", "", legend_name = "Score difference")

# --- M1 vs M2 ---
out <- compute_out(M21h, M11h, DD = DD, M1 = M21, M2 = M11,
                   "M2-M1", admin_col = "admin1.name") %>%
  mutate(indicator = ind)
out$bdtotalpost=out$bdtotalpost

sc2  <- make_scatter(out, ei = "diffmse2", metric = "bdtotalpost") +
  coord_equal(xlim = c(0, 0.006), ylim = c(-0.003, 0.003))
dat2 <- make_map_dat(out, "M2-M1", ei = "diffmse2", metric = "bdtotalpost")
map2 <- make_map(dat2, "M2-M1", "", legend_name = "Score difference")

# --- Compose ---
sc_legend <- get_legend(
  sc1 + theme(legend.position = "bottom", legend.direction = "horizontal")
)

row1 <- (sc1 + theme(legend.position = "none")) | (map1 + theme(legend.position = "right"))
row2 <- (sc2 + theme(legend.position = "none")) | (map2 + theme(legend.position = "right"))

final_plot <- plot_grid(
  row1 / row2,
  sc_legend,
  ncol = 1, rel_heights = c(1, 0.06)
)

ggsave(file.path(plot.path, "final_plot_real1.pdf"), plot = final_plot,
       width = 8, height = 6, units = "in", dpi = 300)






# =============================================================================
# Plot 3: int_real6_ad2.pdf (Admin 2)
# =============================================================================
int_real_ad2 <- intervalPlot1(
  admin = 2, group = FALSE, compare = TRUE,facet = FALSE,
  decreasing = TRUE, sort_by = "Direct estimates",
  model = list(
    "Direct estimates" = DD2,
    "Fay-Herriot"      = M22,
    "Unit-level"       = M12,
    "Over-smoothed"    = M32
  )
) +
  labs(y = "Proportion of women who are literate", x = NULL, color = NULL) +
  theme(aspect.ratio = 0.4)+
  theme(
    legend.position  = "bottom",
    legend.direction = "horizontal"
  ) +
  theme(
    axis.title.y    = element_text(size = 16),
    legend.text     = element_text(size = 18),
    legend.key.size = unit(2, "lines")
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))




ggsave(file.path(plot.path, "int_real6_ad2.pdf"), plot = int_real_ad2,
       width = 14, height = 7, units = "in", dpi = 300)

# =============================================================================
# Plot 4: final_plot_real1_ad2.pdf (Admin 2, CV household)
# =============================================================================




# --- M1 vs M3 ---
out_ad2 <- compute_out( M32h,M12h, DD = DD2, M1 = M12, M2 = M32,
                       "M3-M1", admin_col = "admin2.name.full") %>%
  mutate(indicator = ind)
# out_ad2$diffmse2=-out_ad2$diffmse2

sc1_ad2  <- make_scatter(out_ad2, ei = "diffmse2", metric = "bdtotalpost")+
  coord_equal(xlim = c(0, 0.2), ylim = c(-0.1, 0.1))
dat1_ad2 <- make_map_dat2(out_ad2, "M3-M1", ei = "diffmse2", metric = "bdtotalpost")
map1_ad2 <- make_map2(dat1_ad2, "M3-M1", "", legend_name = "Score difference")

# --- M1 vs M2 ---
out_ad2 <- compute_out(M22h, M12h, DD = DD2, M1 = M22, M2 = M12,
                       "M2-M1", admin_col = "admin2.name.full") %>%
  mutate(indicator = ind)
# out_ad2$diffmse2=-out_ad2$diffmse2

sc2_ad2  <- make_scatter(out_ad2, ei = "diffmse2", metric = "bdtotalpost")+
  coord_equal(xlim = c(0, 0.12), ylim = c(-0.06, 0.06))
dat2_ad2 <- make_map_dat2(out_ad2, "M2-M1", ei = "diffmse2", metric = "bdtotalpost")
map2_ad2 <- make_map2(dat2_ad2, "M2-M1", "", legend_name = "Score difference")

# --- Compose ---
sc_legend_ad2 <- get_legend(
  sc1_ad2 + theme(legend.position = "bottom", legend.direction = "horizontal")
)

row1_ad2 <- (sc1_ad2 + theme(legend.position = "none")) | (map1_ad2 + theme(legend.position = "right"))
row2_ad2 <- (sc2_ad2 + theme(legend.position = "none")) | (map2_ad2 + theme(legend.position = "right"))

final_plot_ad2 <- plot_grid(
  row1_ad2 / row2_ad2, sc_legend_ad2,
  ncol = 1, rel_heights = c(1, 0.06)
)

ggsave(file.path(plot.path, "final_plot_real1_ad2.pdf"), plot = final_plot_ad2,
       width = 8, height = 8, units = "in", dpi = 300)