# =============================================================================
# one_sample_test_ZM_ad2.R
#
# Admin-2 simulation test for Zambia.
# Each model runs in its own section — comment/uncomment or select sections
# to run any combination of models.
#
# Models:
#   M2    : clusterModel (no covariates)
#   M3    : fhModel (standard, var.fix = TRUE)
#   M3old : old_fhModel (cluster filtering, var.fix = FALSE)
#   M4    : clusterModel (PC priors)
# =============================================================================

library(surveyPrev)
library(SUMMER)
library(patchwork)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(here)

main_path <- here::here()

pop_cluster_set <- readRDS(here("Zambia_data", "pop_cluster_set.rds"))
load(here("Zambia_data", "poly.adm.RData"))

data_path <- here("Zambia_data")
res_path  <- here("Zambia_results")

# ============================================================
# Helper SETUP
# ============================================================

make_cluster_info <- function(sampled_data) {
  ci <- list()
  ci$data <- sampled_data %>%
    dplyr::distinct(cluster, .keep_all = TRUE) %>%
    dplyr::select(cluster, v024, NAME_2) %>%
    as.data.frame() %>%
    dplyr::rename(admin1.name = v024, admin2.name = NAME_2) %>%
    dplyr::mutate(
      LONGNUM          = 0,
      admin2.name.full = paste0(admin1.name, "_", admin2.name)
    )
  ci
}

prep_sampled_data <- function(sd) {
  sd <- dplyr::rename(sd, v024 = NAME_1)
  sd$admin1.name       <- NULL
  sd$admin2.name.full  <- NULL
  as.data.frame(sd)
}

# ============================================================
# SIMULATION SETUP
# ============================================================

nIndiv   <- 30
nCluster <- rep(60, 10)    # 10 Zambia provinces
nfold    <- 5
nn       <- 5
JJ       <- 5              # re-splits for 2-fold CV
admin    <- 2
model_choice <- "bym2"

pc.u     <- 0.01
pc.alpha <- 0.01

d <- paste0("LIT-", nIndiv, mean(nCluster), "-ad2")
dir.create(here(data_path, d), recursive = TRUE)
dir.create(here(res_path,  d), recursive = TRUE)
out_dir <- here(res_path, d)

# Source helpers: helper.model.R first (for cv.unit), then helper.R
# (overrides cv.fh with the version that supports use_old_fh / old_fhModel),
# then helper_ad2.R (overrides get_long functions with admin-2 versions).
source(here("code","helpers", "helper.model.R"))
source(here("code","helpers", "helper.R"))
source(here("code","helpers", "helper.score.R"))
source(here("code","helpers", "helper_ad2.R"))

load(here(data_path, "poly.adm.RData"))



# ============================================================
# DATA GENERATION
# ============================================================

full_betabino <- getBernoulli(full = full)

admin1_pop <- full %>%
  dplyr::select(admin1.name = "NAME_1", population = eh) %>%
  distinct()

admin2_pop <- full %>%
  dplyr::select(admin1.name = "NAME_1", admin2.name = "NAME_2", population = eh2) %>%
  distinct()
admin2_pop$admin2.name.full <- paste0(admin2_pop$admin1.name, "_", admin2_pop$admin2.name)

admin.info2 <- adminInfo(poly.adm = poly.adm1, admin = 1,
                         by.adm = "NAME_1", agg.pop = admin1_pop)

admin.info2 <- adminInfo(poly.adm = poly.adm2, admin = 2,
                         by.adm = "NAME_2", by.adm.upper = "NAME_1",
                         agg.pop = admin2_pop)

data.list    <- vector("list", nn)
full_direct  <- vector("list", nn)

for (ii in seq_len(nn)) {
  
  ppssrs <- pps_srs(n = nCluster, n2 = nIndiv, full = full, FOLD = nfold)
  
  raw <- tryCatch(
    getSample(
      cluidlist      = ppssrs$cluidlist,
      full_betabino  = full_betabino,
      split          = ppssrs$split,
      fold           = ppssrs$fold
    ),
    error = function(e) { message("getSample failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  raw$cv_within <- NA
  for (zz in unique(raw$cluster)) {
    idx <- which(raw$cluster == zz)
    raw$cv_within[sample(idx)] <- (seq_along(idx) %% nfold) + 1
  }
  
  sd           <- prep_sampled_data(raw)
  cluster.info <- make_cluster_info(sd)
  
  direct2 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info,
              admin.info = admin.info2, admin = 2,
              alt.strata = "v024", aggregation = FALSE, var.fix = TRUE),
    error = function(e) { message("directEST (admin2) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  direct1 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info,
              admin.info = admin.info2, admin = 1,
              alt.strata = "v024", aggregation = FALSE),
    error = function(e) { message("directEST (admin1) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  direct0 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info, admin = 0),
    error = function(e) { message("directEST (natl) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  full_direct[[ii]] <- list(fdirect0 = direct0, fdirect1 = direct1, fdirect2 = direct2)
  data.list[[ii]]   <- sd
}




for (ii in seq_len(nn)) {
  

  direct2 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info,
              admin.info = admin.info2, admin = 2,
              alt.strata = "v024", aggregation = FALSE, var.fix = TRUE),
    error = function(e) { message("directEST (admin2) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  direct1 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info,
              admin.info = admin.info2, admin = 1,
              alt.strata = "v024", aggregation = FALSE),
    error = function(e) { message("directEST (admin1) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  direct0 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info, admin = 0),
    error = function(e) { message("directEST (natl) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  full_direct[[ii]] <- list(fdirect0 = direct0, fdirect1 = direct1, fdirect2 = direct2)
  data.list[[ii]]   <- sd
}



save(data.list, file = here(data_path, d, "data.list.RData"))

truth <- getTruth(full = full)

load(here(data_path, d, "data.list.RData"))


# ============================================================
# AGGREGATE VALIDATION & TRUTH
# ============================================================

collect_direct1 <- function(direct_list) {
  purrr::imap_dfr(direct_list, function(x, ii) {
    res <- x$fdirect2$res.admin
    if (is.null(res)) return(NULL)
    res[, c("admin2.name.full", "direct.est", "direct.se")] %>% dplyr::mutate(nn = ii)
  })
}

collect_direct0 <- function(direct_list) {
  purrr::imap_dfr(direct_list, function(x, ii) {
    res <- x$fdirect0$res.natl
    if (is.null(res)) return(NULL)
    res[, c("direct.est", "direct.se")] %>% dplyr::mutate(nn = ii)
  })
}

S0  <- truth$truth$res.admin2[, c("admin2.name.full", "mean", "population")] %>%
  dplyr::rename(truth = mean)
# S1  <- collect_direct1(validation_direct)
D1  <- collect_direct1(full_direct)
S00 <- truth$truth$agg.natl[, "mean"]
# S10 <- collect_direct0(validation_direct)
D10 <- collect_direct0(full_direct)

save(S0, D1,    file = here(res_path, d, "S0S1D1.RData"))
save(S00, D10, file = here(res_path, d, "S00S10D10.RData"))



load(here(res_path, d, "S0S1D1.RData"))



# ============================================================
# INTERVAL PLOT (admin-2, first dataset vs truth)
# ============================================================

truth$truth$res.admin2 <- truth$truth$res.admin2 %>%
  mutate(admin2.name = gsub(".*_", "", admin2.name.full))
truth$truth$res.admin2 <- truth$truth$res.admin2 %>%
  mutate(admin1.name = gsub("_.*", "", admin2.name.full))

surveyPrev::intervalPlot(
  admin      = 2,
  group      = FALSE,
  compare    = TRUE,
  decreasing = TRUE,
  sort_by    = "truth",
  model      = list(
    d1    = full_direct[[2]]$fdirect2,
    truth = truth$truth
  )
)

nad2=c()
for (ii in 1:50) {
  
  nad2[ii]<-  length(unique(full_direct[[ii]]$fdirect2$res.admin2$admin2.name.full))


}

mean(nad2)

ii=1
out0 <- full_direct[[ii]]$fdirect2$res.admin2[, c("admin2.name.full", "direct.est")]
out0$model <- "Direct estimate"
colnames(out0)[2] <- "mean"
out1 <- M1[[ii]]$res.admin2[, c("admin2.name.full", "mean")]
out1$model <- "Unit-level"
out2 <- M2[[ii]]$res.admin2[, c("admin2.name.full", "mean")]
out2$model <- "Area-level"
out3 <- M3[[ii]]$res.admin2[, c("admin2.name.full", "mean")]
out3$model <- "Over-smoothed"

out_ad2 <- rbind(out0, out1, out2,out3)
out_ad2$model <- factor(out_ad2$model, levels = unique(out_ad2$model))

map2=mapPlot(
  data       = out_ad2,
  geo        = poly.adm2,
  by.data    = "admin2.name.full",
  by.geo     = "admin2.name.full",
  is.long    = TRUE,
  variable   = "model",
  value      = "mean",
  legend.label = "Mean",
  direction  = -1,
  ncol       = 2,
  size       = .05,
  border     = "gray50"
)


ggsave(file.path(CONFIG$plot_dir, paste0(d,"sim_map2.pdf")), plot = map2,
       width = 7, height = 7, units = "in", dpi = 300)

# ============================================================
# FULL MODEL FITTING — M1 (cluster, default prior)
# ============================================================

M1 <- vector("list", nn)
length(M1) <- 50
for (ii in 1:50) {
  start <- Sys.time()
  message("Full model M1 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M1[[ii]] <- tryCatch(
    clusterModel(
      nested = T,
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info2,
      model          = model_choice,
      stratification = FALSE,
      admin          = admin,
      aggregation    = TRUE,
      CI             = 0.95
    ),
    error = function(e) { message("M1 failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  if (!is.null(M1[[ii]])) { M1[[ii]]$IC <- M1[[ii]]$inla$waic$waic; M1[[ii]]$samp <- NULL; M1[[ii]]$inla <- NULL }
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}

save(M1, file = here(res_path, d, "M1_full.RData"))


# ============================================================
# FULL MODEL FITTING — M2 (Fay-Herriot)
# ============================================================


M2<- vector("list", nn)
# length(M1) <- 50
for (ii in 1:50) {
  start <- Sys.time()
  message("Full model M1 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M2[[ii]] <- tryCatch(
    clusterModel(
      # nested = T,
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info2,
      model          = "iid",
      stratification = FALSE,
      admin          = admin,
      aggregation    = TRUE,
      CI             = 0.95
    ),
    error = function(e) { message("M1 failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  if (!is.null(M2[[ii]])) { M2[[ii]]$IC <- M2[[ii]]$inla$waic$waic; M2[[ii]]$samp <- NULL; M2[[ii]]$inla <- NULL }
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}

save(M2, file = here(res_path, d, "M2_full.RData"))

#fh
M2 <- vector("list", nn)
length(M2) <- 50
for (ii in  1:50) {
  start <- Sys.time()
  message("Full model M2 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M2[[ii]] <- tryCatch(
    fhModel(
      data         = sd,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = admin,
      model        = model_choice,
      aggregation  = TRUE,
      var.fix = T
      
    ),
    error = function(e) { message("M2 failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  if (!is.null(M2[[ii]])) { M2[[ii]]$IC <- M2[[ii]]$model$fit$dic$dic }
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}

save(M2, file = here(res_path, d, "M2_full.RData"))


# ============================================================
# FULL MODEL FITTING — M3 (cluster, PC prior)
# ============================================================

M33 <- vector("list", nn)
pc.u     <- 0.005
pc.alpha <- 0.005
for (ii in  18) {
  start <- Sys.time()
  message("Full model M3 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M3[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info2,
      model          = model_choice,
      stratification = FALSE,
      admin          = admin,
      aggregation    = TRUE,
      CI             = 0.95,
      pc.u           = pc.u,
      pc.alpha       = pc.alpha
    ),
    error = function(e) { message("M3 failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  if (!is.null(M3[[ii]])) { M3[[ii]]$IC <- M3[[ii]]$inla$waic$waic; M3[[ii]]$samp <- NULL; M3[[ii]]$inla <- NULL }
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}

save(M3, file = here(res_path, d, "M3_full.RData"))

ii=19 #16#39 #18
for (ii in 1:5) {
  p <- intervalPlot(
    admin = 2, group = FALSE, compare = TRUE,
    decreasing = TRUE, sort_by = "truth",
    model = list(
      "truth" = truth$truth,
      "M1"    = M1[[ii]],
      
      "M2"    = M2[[ii]],
      "M3"    = M3[[ii]]
    )
  )
  print(p)  # or ggsave if it returns a ggplot
}

for (ii in 1:50) {
  p <- intervalPlot(
    admin = 0, group = FALSE, compare = TRUE,
    decreasing = TRUE, sort_by = "truth",
    model = list(
      "truth" = truth$truth,
      "M1"    = M1[[ii]],
      "M3"    = M3[[ii]]
    )
  )
  print(p)  # or ggsave if it returns a ggplot
}


# ============================================================
# COMBINE FULL MODEL RESULTS
# ============================================================

load(here(res_path, d, "M1_full.RData"))
load(here(res_path, d, "M2_full.RData"))
load(here(res_path, d, "M3_full.RData"))
a=50
L1  <- purrr::map2_dfr(list(M1[1:a], M2[1:a], M3[1:a]), c("M1","M2","M3"), get_long1)

L10 <- purrr::map2_dfr(list(M1[1:a], M2[1:a], M3[1:a]), c("M1","M2","M3"), get_long0)

save(L1,  file = here(res_path, d, "L1.RData"))
save(L10, file = here(res_path, d, "L10.RData"))

make_lvar_lcov <- function(Ma, Mb, n_iter, admin_name_vec) {
  # Ma / Mb : character model names matching existing objects, e.g. "M1", "M3"
  #           The function uses get(Ma) / get(Mb) to reach M1, M2, M3, M4, etc.
  #           directly from the calling environment — no model_list needed.
  # n_iter         : number of simulation iterations
  # admin_name_vec : character vector of area names (same order as posterior columns)
  
  obj_a <- get(Ma)   # e.g. resolves to the object named M1
  obj_b <- get(Mb)   # e.g. resolves to the object named M3
  
  pair_tag <- paste0(Ma, Mb)   # e.g. "M1M3"
  
  LVAR <- lapply(seq_len(n_iter), function(ii) {
    post_a <- as.matrix(obj_a[[ii]]$admin2_post)
    post_b <- as.matrix(obj_b[[ii]]$admin2_post)
    data.frame(
      admin2.name.full = admin_name_vec,
      colvar      = matrixStats::colVars(post_a - post_b, na.rm = TRUE)
    )
  })
  
  Lvarcov <- lapply(seq_len(n_iter), function(ii) {
    A <- as.matrix(obj_a[[ii]]$admin2_post)
    B <- as.matrix(obj_b[[ii]]$admin2_post)
    
    varA  <- apply(A, 2, var)
    varB  <- apply(B, 2, var)
    covAB <- diag(cov(A, B))
    
    df <- data.frame(admin2.name.full = admin_name_vec,
                     varA, varB, covAB)
    names(df)[names(df) == "varA"]  <- paste0("var_", Ma)
    names(df)[names(df) == "varB"]  <- paste0("var_", Mb)
    names(df)[names(df) == "covAB"] <- "cov"
    df
  })
  
  list(LVAR = LVAR, Lvarcov = Lvarcov, pair_tag = pair_tag)
}

# ── Example usage ──────────────────────────────────────────────────────────
# Assumes you have:
#   model_list  – a named list: model_list[["M1"]], model_list[["M2"]], etc.
#                 where each element is a list of nn simulation results.
#   res_path, d – your existing path variables
#   here()      – from the `here` package

# Define all pairs you want to save
pairs <- list(
  c("M1", "M3"),   # → LVAR_M1M3.RData / Lcov_M1M3.RData
  c("M1", "M2")    # → LVAR_M1M2.RData / Lcov_M1M2.RData
)
# Admin area names — taken from M1 (same for all models)
admin_name_vec <- M1[[1]]$res.admin2$admin2.name.full
# n_iter         <- length(M1)
n_iter         <- a
for (pair in pairs) {
  Ma <- pair[1]
  Mb <- pair[2]
  
  out     <- make_lvar_lcov(Ma, Mb, n_iter, admin_name_vec)
  LVAR    <- out$LVAR
  Lvarcov <- out$Lvarcov
  tag     <- out$pair_tag   # e.g. "M1M3"
  
  save(LVAR,    file = here(res_path, d, paste0("LVAR_", tag, ".RData")))
  save(Lvarcov, file = here(res_path, d, paste0("Lcov_", tag, ".RData")))
  
  message("Saved LVAR_", tag, ".RData and Lcov_", tag, ".RData")
}




# ============================================================
# 5-FOLD CV — M1
# ============================================================

FOLD <- 5
admin=2
for (ii in 1:50) {
  start <- Sys.time()
  message("5-fold CV M1 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  m1c <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info2, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = admin, type = "cluster"),
    error = function(e) { message("M1c [ii=",ii,"]: ",e$message); NULL })
  
  m1h <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info2, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = admin, type = "household"),
    error = function(e) { message("M1h [ii=",ii,"]: ",e$message); NULL })
  
  iter_M1 <- tryCatch(
    list(
      L2  = dplyr::bind_rows(get_long_CV1    (list(m1c), "M1", "cluster"),
                             get_long_CV1    (list(m1h), "M1", "household")),
      D2  = dplyr::bind_rows(get_long_CV_dir1(list(m1c), "M1", "cluster"),
                             get_long_CV_dir1(list(m1h), "M1", "household")),
      L20 = dplyr::bind_rows(get_long_CV0    (list(m1c), "M1", "cluster"),
                             get_long_CV0    (list(m1h), "M1", "household")),
      D20 = dplyr::bind_rows(get_long_CV_dir0(list(m1c), "M1", "cluster"),
                             get_long_CV_dir0(list(m1h), "M1", "household"))
    ),
    error = function(e) { message("M1 5F aggregation [ii=", ii, "]: ", e$message); NULL })
  
  if (!is.null(iter_M1))
    save(iter_M1, file = here(res_path, d, paste0("5f_M1_iter_", ii, ".RData")))
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}


# ============================================================
# 5-FOLD CV — M2
# ============================================================

for (ii in 1:50) {
  start <- Sys.time()
  message("5-fold CV M2 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  m2c <- tryCatch(
    cv.fh(data = sd, admin.info = admin.info2, rerun = FALSE,
          nCluster = nCluster, nfold = FOLD, model = model_choice,
          cluster.info = cluster.info, admin = admin, type = "cluster"),
    error = function(e) { message("M2c [ii=",ii,"]: ",e$message); NULL })
  
  m2h <- tryCatch(
    cv.fh(data = sd, admin.info = admin.info2, rerun = FALSE,
          nCluster = nCluster, nfold = FOLD, model = model_choice,
          cluster.info = cluster.info, admin = admin, type = "household"),
    error = function(e) { message("M2h [ii=",ii,"]: ",e$message); NULL })
  
  iter_M2 <- tryCatch(
    list(
      L2  = dplyr::bind_rows(get_long_CV1    (list(m2c), "M2", "cluster"),
                             get_long_CV1    (list(m2h), "M2", "household")),
      D2  = dplyr::bind_rows(get_long_CV_dir1(list(m2c), "M2", "cluster"),
                             get_long_CV_dir1(list(m2h), "M2", "household")),
      L20 = dplyr::bind_rows(get_long_CV0    (list(m2c), "M2", "cluster"),
                             get_long_CV0    (list(m2h), "M2", "household")),
      D20 = dplyr::bind_rows(get_long_CV_dir0(list(m2c), "M2", "cluster"),
                             get_long_CV_dir0(list(m2h), "M2", "household"))
    ),
    error = function(e) { message("M2 5F aggregation [ii=", ii, "]: ", e$message); NULL })
  
  if (!is.null(iter_M2))
    save(iter_M2, file = here(res_path, d, paste0("5f_M2_iter_", ii, ".RData")))
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}


# ============================================================
# 5-FOLD CV — M3
# ============================================================


for (ii in 1:50) {
  start <- Sys.time()
  message("5-fold CV M3 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  m3c <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info2, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = admin, type = "cluster",
            pc.u = pc.u, pc.alpha = pc.alpha),
    error = function(e) { message("M3c [ii=",ii,"]: ",e$message); NULL })
  intervalPlot(
    admin = 1, group = FALSE, compare = TRUE,
    decreasing = TRUE, sort_by = "truth",
    model = list(
      "truth" = truth$truth,
      "F1"    = m3c$funit[[1]],
      "F2"    = m3c$funit[[2]],
      "F3"    = m3c$funit[[3]],
      "F4"    = m3c$funit[[4]],
      "F5"    = m3c$funit[[5]]
    )
  )
  m3h <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info2, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = admin, type = "household",
            pc.u = pc.u, pc.alpha = pc.alpha),
    error = function(e) { message("M3h [ii=",ii,"]: ",e$message); NULL })
  
  iter_M3 <- tryCatch(
    list(
      L2  = dplyr::bind_rows(get_long_CV1    (list(m3c), "M3", "cluster"),
                             get_long_CV1    (list(m3h), "M3", "household")),
      D2  = dplyr::bind_rows(get_long_CV_dir1(list(m3c), "M3", "cluster"),
                             get_long_CV_dir1(list(m3h), "M3", "household")),
      L20 = dplyr::bind_rows(get_long_CV0    (list(m3c), "M3", "cluster"),
                             get_long_CV0    (list(m3h), "M3", "household")),
      D20 = dplyr::bind_rows(get_long_CV_dir0(list(m3c), "M3", "cluster"),
                             get_long_CV_dir0(list(m3h), "M3", "household"))
    ),
    error = function(e) { message("M3 5F aggregation [ii=", ii, "]: ", e$message); NULL })
  
  if (!is.null(iter_M3))
    save(iter_M3, file = here(res_path, d, paste0("5f_M3_iter_", ii, ".RData")))
  
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}



# ============================================================
# COMBINE 5-FOLD CV RESULTS
# ============================================================


nn=50
combine_5f <- function(model_tag, field) {
  dplyr::bind_rows(lapply(seq_len(nn), function(ii) {
    fpath    <- here(res_path, d, paste0("5f_", model_tag, "_iter_", ii, ".RData"))
    obj_name <- paste0("iter_", model_tag)
    if (!file.exists(fpath)) { message("Missing 5F ", model_tag, " file ii=", ii); return(NULL) }
    e <- new.env()
    load(fpath, envir = e)
    get(obj_name, envir = e)[[field]] %>% dplyr::mutate(nn = ii)
  }))
}

L2  <- dplyr::bind_rows(combine_5f("M1","L2"),  combine_5f("M2","L2"),  combine_5f("M3","L2"))
D2  <- dplyr::bind_rows(combine_5f("M1","D2"),  combine_5f("M2","D2"),  combine_5f("M3","D2"))
L20 <- dplyr::bind_rows(combine_5f("M1","L20"), combine_5f("M2","L20"), combine_5f("M3","L20"))
D20 <- dplyr::bind_rows(combine_5f("M1","D20"), combine_5f("M2","D20"), combine_5f("M3","D20"))

save(L2,  D2,  file = here(res_path, d, "L2D2_normal.RData"))
save(L20, D20, file = here(res_path, d, "L2D20_normal.RData"))

