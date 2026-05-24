# =============================================================================
# fit_real_data.R — fit all real-data models for the female literacy indicator
#
# Prerequisite: run code/simulation/get_ED_LITR_W_LIT.R once to produce
#   Zambia_data/ED_LITR_W_LIT/2024/basic.Rdata
#   Zambia_data/ED_LITR_W_LIT/2024/ED_LITR_W_LIT.qs
#
# Outputs written to Zambia_results/:
#   <indicator>_models_ad1m1m3.qs      admin-1 CV bundle (real_data_zm_simple_plot_only.R)
#   <indicator>_models_ad1_withagg.qs  admin-1 slim bundle (map_ad1_ad2.R, loao_real_int.R)
#   <indicator>_models_ad2_2024_three.qs  admin-2 full bundle (map_ad1_ad2.R, real_data_zm_simple_plot_only.R)
# =============================================================================

library(sf)
library(qs)
library(dplyr)
library(surveyPrev)
library(SUMMER)
library(INLA)
library(here)

source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "help.real.R"))

# =============================================================================
# Paths and shared objects
# =============================================================================
indicator    <- "ED_LITR_W_LIT"
model        <- "iid"
results_path <- here("Zambia_data", indicator, "2024")
res_path     <- here("Zambia_results")
data_path    <- here("Zambia_data")

# Spatial objects: geo + canonical admin polygons
load(file.path(results_path, "basic.Rdata"))  # geo (cluster GPS)
load(here(data_path, "poly.adm.RData"))        # poly.adm1, poly.adm2

cluster.info <- surveyPrev::clusterInfo(
  geo = geo, poly.adm1 = poly.adm1, poly.adm2 = poly.adm2
)
admin.info1 <- surveyPrev::adminInfo(
  poly.adm = poly.adm1, admin = 1,
  by.adm   = "NAME_1",
  agg.pop  = ZambiaPopWomen$admin1_pop
)
admin.info2 <- surveyPrev::adminInfo(
  poly.adm     = poly.adm2, admin = 2,
  by.adm       = "NAME_2", by.adm.upper = "NAME_1",
  agg.pop      = ZambiaPopWomen$admin2_pop
)

# Data: load indicator, drop incomplete rows, create 5-fold CV split
data    <- qs::qread(file.path(results_path, paste0(indicator, ".qs")))
data    <- data[rowSums(is.na(data)) == 0, ]
data_fd <- get_fold(data = data, nfold = 5, strata = "v022")
data_fd$LONGNUM <- NULL

# =============================================================================
# ADMIN-1 MODELS (province level, 10 areas)
# =============================================================================
message("=== Admin-1 models ===")

# ---- Direct estimate --------------------------------------------------------
DD <-  tryCatch(
  surveyPrev::directEST(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info1, admin = 1,
    aggregation = TRUE, var.fix = TRUE, nested = FALSE
  ),
  error = function(e) { message("  DD1 failed: ", e$message); NULL }
)


# ---- Unit-level (BetaBinomial IID): aggregation=FALSE keeps cluster---- 
#      posteriors for CV scoring; model saved to ad1m1m3.qs
M11 <- tryCatch(
  surveyPrev::clusterModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info1, admin = 1,
    model = model, aggregation = TRUE, nested = FALSE
  ),
  error = function(e) { message("  M11_agg failed: ", e$message); NULL }
)

# ---- Fay-Herriot (area-level) with variance fixed --------------------------
M21 <- tryCatch(
  fhModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info1, admin = 1,
    model = model, aggregation = TRUE, var.fix = TRUE
  ),
  error = function(e) { message("  M21 failed: ", e$message); NULL }
)

# ---- Unit-level over-smoothed (tight PC prior) -----------------------------
M31 <- tryCatch(
  surveyPrev::clusterModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info1, admin = 1,
    model = model, aggregation = TRUE, nested = FALSE,
    pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M31 failed: ", e$message); NULL }
)

# ---- Admin-1 CV: cluster-level splits --------------------------------------
message("  Admin-1 CV: cluster splits")

M11c <- tryCatch(
  cv.unit(
    data = data_fd, type = "cluster", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    nested = FALSE, model = model
  ),
  error = function(e) { message("  M11c failed: ", e$message); NULL }
)

M21c <- tryCatch(
  cv.fh(
    data = data_fd, type = "cluster", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    model = model
  ),
  error = function(e) { message("  M21c failed: ", e$message); NULL }
)

M31c <- tryCatch(
  cv.unit(
    data = data_fd, type = "cluster", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    nested = FALSE, pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M31c failed: ", e$message); NULL }
)

# ---- Admin-1 CV: household-level splits ------------------------------------
message("  Admin-1 CV: household splits")

M11h <- tryCatch(
  cv.unit(
    data = data_fd, type = "household", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    nested = FALSE, model = model
  ),
  error = function(e) { message("  M11h failed: ", e$message); NULL }
)

M21h <- tryCatch(
  cv.fh(
    data = data_fd, type = "household", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    model = model
  ),
  error = function(e) { message("  M21h failed: ", e$message); NULL }
)

M31h <- tryCatch(
  cv.unit(
    data = data_fd, type = "household", nfold = 5, admin = 1,
    cluster.info = cluster.info, admin.info = admin.info1,
    nested = FALSE, pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M31h failed: ", e$message); NULL }
)

# ---- Save: admin-1 CV bundle -----------------------------------------------
qs::qsave(
  list(
    DD   = DD,  M11 = M11,  M21 = M21,  M31 = M31,
    M11c = M11c, M21c = M21c, M31c = M31c,
    M11h = M11h, M21h = M21h, M31h = M31h
  ),
  file.path(res_path, paste0(indicator, "_models_ad1m1m3.qs"))
)
message("Saved: ", indicator, "_models_ad1m1m3.qs")
gc()




# =============================================================================
# ADMIN-2 MODELS (district level, 115 areas)
# =============================================================================
message("=== Admin-2 models ===")
model        <- "bym2"

# ---- Direct estimate --------------------------------------------------------
DD <- tryCatch(
  surveyPrev::directEST(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info2, admin = 2,
    aggregation = TRUE, var.fix = TRUE, nested = FALSE
  ),
  error = function(e) { message("  DD failed: ", e$message); NULL }
)

# ---- Unit-level (BetaBinomial IID) -----------------------------------------
M1 <- tryCatch(
  surveyPrev::clusterModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info2, admin = 2,
    model = model, aggregation = FALSE, nested = FALSE
  ),
  error = function(e) { message("  M1 failed: ", e$message); NULL }
)

# ---- Fay-Herriot (area-level) with variance fixed --------------------------
M2 <- tryCatch(
  fhModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info2, admin = 2,
    model = model, aggregation = TRUE, var.fix = TRUE
  ),
  error = function(e) { message("  M2 failed: ", e$message); NULL }
)

# ---- Unit-level over-smoothed (tight PC prior) -----------------------------
M3 <- tryCatch(
  surveyPrev::clusterModel(
    data = data, CI = 0.9,
    cluster.info = cluster.info, admin.info = admin.info2, admin = 2,
    model = model, aggregation = FALSE, nested = FALSE,
    pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M3 failed: ", e$message); NULL }
)

# ---- Admin-2 CV: cluster-level splits --------------------------------------
message("  Admin-2 CV: cluster splits")

M1c <- tryCatch(
  cv.unit(
    data = data_fd, type = "cluster", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, model = model
  ),
  error = function(e) { message("  M1c failed: ", e$message); NULL }
)

M2c <- tryCatch(
  cv.fh(
    data = data_fd, type = "cluster", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, var.fix = TRUE, model = model, use_old_fh = FALSE
  ),
  error = function(e) { message("  M2c failed: ", e$message); NULL }
)

M3c <- tryCatch(
  cv.unit(
    data = data_fd, type = "cluster", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M3c failed: ", e$message); NULL }
)

# ---- Admin-2 CV: household-level splits ------------------------------------
message("  Admin-2 CV: household splits")

M1h <- tryCatch(
  cv.unit(
    data = data_fd, type = "household", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, model = model
  ),
  error = function(e) { message("  M1h failed: ", e$message); NULL }
)

M2h <- tryCatch(
  cv.fh(
    data = data_fd, type = "household", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, model = model, use_old_fh = FALSE, var.fix = TRUE
  ),
  error = function(e) { message("  M2h failed: ", e$message); NULL }
)

M3h <- tryCatch(
  cv.unit(
    data = data_fd, type = "household", nfold = 5, admin = 2,
    cluster.info = cluster.info, admin.info = admin.info2,
    nested = FALSE, pc.u = 0.01, pc.alpha = 0.05
  ),
  error = function(e) { message("  M3h failed: ", e$message); NULL }
)

# ---- Save: admin-2 full bundle ---------------------------------------------
# Names match what map_ad1_ad2.R expects: model2$DD, model2$M1, model2$M2, ...
# real_data_zm_simple_plot_only.R loads this file and renames to DD2, M12, M22, etc.
qs::qsave(
  list(
    DD  = DD,  M1  = M1,  M2  = M2,  M3  = M3,
    M1c = M1c, M2c = M2c, M3c = M3c,
    M1h = M1h, M2h = M2h, M3h = M3h,
    data_fd = data_fd
  ),
  file.path(res_path, paste0(indicator, "_models_ad2_2024_three.qs"))
)
message("Saved: ", indicator, "_models_ad2_2024_three.qs")
gc()

message("Done — all outputs in ", res_path)
