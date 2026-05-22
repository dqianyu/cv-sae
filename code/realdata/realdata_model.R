# =============================================================================
# Setup
# =============================================================================
library(sf)
library(ggplot2)
library(dplyr)
library(qs)
library(surveyPrev)
library(SUMMER)
library(INLA)
library(here)

source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "help.real.R"))

# Paths
source_path  <- "/Users/qianyudong/Dropbox/binary_code/pcg/GATES"
results_path <- file.path(source_path, "Gates-results/Results", "Zambia", 2024)
res_path     <- here("Zambia_results")
data_path    <- here("Zambia_data")

# Spatial objects & admin info
load(here(data_path, "poly.adm.RData"))
cluster.info <- surveyPrev::clusterInfo(geo = geo, poly.adm1 = poly.adm1, poly.adm2 = poly.adm2)
admin.info1  <- surveyPrev::adminInfo(poly.adm = poly.adm1, admin = 1,
                                      by.adm = "NAME_1", agg.pop = ZambiaPopWomen$admin1_pop)

# =============================================================================
# Load & prep data
# =============================================================================
indicator <- "ED_LITR_W_LIT"
model     <- "iid"

data    <- qs::qread(file.path(results_path, paste0(indicator, ".qs")))
data    <- data[rowSums(is.na(data)) == 0, ]
data_fd <- get_fold(data = data, nfold = 5, strata = "v022")
data_fd$LONGNUM <- NULL

# =============================================================================
# Full models (admin 1)
# =============================================================================
DD <- surveyPrev::directEST(data = data, CI = 0.9, cluster.info = cluster.info,
                            admin.info = admin.info1, admin = 1)

M11 <- surveyPrev::clusterModel(data = data, CI = 0.9, cluster.info = cluster.info,
                                admin.info = admin.info1, admin = 1, model = model,
                                aggregation = FALSE, nested = TRUE)

M21 <- fhModel(data = data, CI = 0.9, cluster.info = cluster.info,
               admin.info = admin.info1, admin = 1, model = model,
               aggregation = TRUE, var.fix = TRUE)

M31 <- surveyPrev::clusterModel(data = data, CI = 0.9, cluster.info = cluster.info,
                                admin.info = admin.info1, admin = 1, model = model,
                                aggregation = TRUE, nested = FALSE,
                                pc.u = 0.01, pc.alpha = 0.05)

# =============================================================================
# CV models: cluster-level (commented out in original — these will be NULL)
# =============================================================================
M11c <- NULL
M21c <- NULL
M31c <- NULL

# =============================================================================
# CV models: household-level
# =============================================================================
M11h <- cv.unit(data = data_fd, type = "household", nfold = 5, admin = 1,
                cluster.info = cluster.info, admin.info = admin.info1,
                nested = FALSE, model = model)

M21h <- cv.fh(data = data_fd, type = "household", nfold = 5, admin = 1,
              cluster.info = cluster.info, admin.info = admin.info1, model = model)

M31h <- cv.unit(data = data_fd, type = "household", nfold = 5, admin = 1,
                cluster.info = cluster.info, admin.info = admin.info1,
                nested = FALSE, model = model, pc.u = 0.01, pc.alpha = 0.05)

# =============================================================================
# Save
# =============================================================================
model_file2 <- file.path(res_path, paste0(indicator, "_models_ad1m1m3.qs"))
qs::qsave(
  list(DD = DD, M11 = M11, M31 = M31, M21 = M21,
       # M11c = M11c, M21c = M21c, M31c = M31c,
       M11h = M11h, M21h = M21h, M31h = M31h),
  model_file2
)






# =============================================================================
# Admin 2: Full models
# =============================================================================
model="bym2"
DD2 <- surveyPrev::directEST(data = data, CI = 0.9, cluster.info = cluster.info,
                             admin.info = admin.info2, admin = 2,
                             aggregation = TRUE, var.fix = TRUE, nested = FALSE)

M12 <- surveyPrev::clusterModel(data = data, CI = 0.9, cluster.info = cluster.info,
                                admin.info = admin.info2, admin = 2, model = model,
                                aggregation = FALSE, nested = FALSE)

M22 <- fhModel(data = data, CI = 0.9, cluster.info = cluster.info,
               admin.info = admin.info2, admin = 2, model = model,
               aggregation = TRUE, var.fix = TRUE)

M32 <- surveyPrev::clusterModel(data = data, CI = 0.9, cluster.info = cluster.info,
                                admin.info = admin.info2, admin = 2, model = model,
                                aggregation = TRUE, nested = FALSE,
                                pc.u = 0.01, pc.alpha = 0.05)



# Admin 2: CV household
M12h <- cv.unit(data = data_fd, type = "household", nfold = 5, admin = 2,
                cluster.info = cluster.info, admin.info = admin.info2,
                nested = FALSE, model = model)

M22h <- cv.fh(data = data_fd, type = "household", nfold = 5, admin = 2,
              cluster.info = cluster.info, admin.info = admin.info2,
              nested = FALSE, model = model, use_old_fh = FALSE, var.fix = TRUE)

M32h <- cv.unit(data = data_fd, type = "household", nfold = 5, admin = 2,
                cluster.info = cluster.info, admin.info = admin.info2,
                nested = FALSE, pc.u = 0.01, pc.alpha = 0.05)

# =============================================================================
# Save
# =============================================================================
model_file_ad1 <- file.path(res_path, paste0(indicator, "_models_ad1m1m3.qs"))
qs::qsave(
  list(DD = DD1, M11 = M11, M21 = M21, M31 = M31,
       M11c = M11c, M21c = M21c, M31c = M31c,
       M11h = M11h, M21h = M21h, M31h = M31h),
  model_file_ad1
)

model_file_ad2 <- file.path(res_path, paste0(indicator, "_models_ad2m1m3.qs"))
qs::qsave(
  list(DD = DD2, M12 = M12, M22 = M22, M32 = M32,
       M12c = M12c, M22c = M22c, M32c = M32c,
       M12h = M12h, M22h = M22h, M32h = M32h,
       data_fd = data_fd),
  model_file_ad2
)

message("Saved admin 1 and admin 2 models for: ", indicator)
gc()
