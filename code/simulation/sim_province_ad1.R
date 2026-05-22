# install_github("richardli/surveyPrev",force = T)
# install_github("richardli/SUMMER")
library(surveyPrev)
library(SUMMER)
library(patchwork)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(here)

main_path <- here::here()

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

assign_cluster_folds <- function(data, nfold, strata_var = "v024") {
  data %>%
    dplyr::distinct(cluster, .data[[strata_var]]) %>%
    dplyr::group_by(.data[[strata_var]]) %>%
    dplyr::mutate(cv5f = sample(rep_len(seq_len(nfold), dplyr::n()))) %>%
    dplyr::ungroup()
}

assign_within_cluster_folds <- function(data, nfold) {
  data %>%
    dplyr::group_by(cluster) %>%
    dplyr::mutate(cv_within = sample(rep_len(seq_len(nfold), dplyr::n()))) %>%
    dplyr::ungroup()
}

print_fold_balance <- function(data) {
  cat("\n========================================\n")
  cat("FOLD BALANCE REPORT\n")
  cat("========================================\n")
  cat("\n[cv5f] Overall fold counts:\n")
  data %>% dplyr::count(cv5f) %>%
    mutate(pct = round(n / sum(n) * 100, 1)) %>% print()
  cat("\n[cv_within] Overall fold counts:\n")
  data %>% dplyr::count(cv_within) %>%
    mutate(pct = round(n / sum(n) * 100, 1)) %>% print()
  cat("\n[Independence] cv_within x cv5f cross-tab (should look uniform):\n")
  data %>%
    dplyr::count(cv_within, cv5f) %>%
    tidyr::pivot_wider(names_from = cv5f, values_from = n, names_prefix = "cv5f_") %>%
    print()
}


# ============================================================
# SIMULATION SETUP
# ============================================================

nIndiv   <- 30
nCluster <- rep(50, 10)    # 10 Zambia provinces 
# nCluster <- rep(40, 10)    # 10 Zambia provinces (small-sample setting)
nfold    <- 5
nn       <- 50
JJ       <- 5              # number of re-splits for 2-fold CV
admin    <- 1
model_choice <- "iid"

# PC prior for M3: p(sig > pc.u) = pc.alpha
pc.u     <- 0.01
pc.alpha <- 0.01

d <- paste0("LIT-", nIndiv, mean(nCluster))

dir.create(here(data_path, d), recursive = TRUE)
dir.create(here(res_path,  d), recursive = TRUE)
out_dir <- here(res_path, d)

source(here("code","helpers", "helper.R"))
source(here("code","helpers",  "helper.model.R"))
source(here("code","helpers", "helper.score.R"))

load(here(data_path, "poly.adm.RData"))
load(here(data_path, "LIT-3050", "basic.RData"))


# ============================================================
# DATA GENERATION
# ============================================================

full_betabino <- getBernoulli(full = full)

admin1_pop <- full %>%
  dplyr::select(admin1.name = "NAME_1", population = eh) %>%
  distinct()

admin.info1 <- adminInfo(
  poly.adm = poly.adm1,
  admin    = 1,
  by.adm   = "NAME_1",
  agg.pop  = admin1_pop
)

data.list   <- vector("list", nn)
full_direct <- vector("list", nn)

for (ii in seq_len(nn)) {
  
  ppssrs <- pps_srs(n = nCluster, n2 = nIndiv, full = full, FOLD = nfold)
  
  raw <- tryCatch(
    getSample(
      cluidlist     = ppssrs$cluidlist,
      full_betabino = full_betabino,
      split         = ppssrs$split,
      fold          = ppssrs$fold
    ),
    error = function(e) { message("getSample failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  sd           <- prep_sampled_data(raw)
  sd           <- as.data.frame(get_fold(sd, nfold = nfold, strata = "v024"))
  cluster.info <- make_cluster_info(sd)
  
  direct1 <- tryCatch(
    directEST(
      data         = sd,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      alt.strata   = "v024",
      aggregation  = FALSE
    ),
    error = function(e) { message("directEST (admin1) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  direct0 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info, admin = 0),
    error = function(e) { message("directEST (natl) failed [ii=", ii, "]: ", e$message); NULL }
  )
  
  full_direct[[ii]] <- list(fdirect0 = direct0, fdirect1 = direct1)
  data.list[[ii]]   <- sd
}

save(data.list, file = here(data_path, d, "data.list.RData"))
save(full, nCluster, nIndiv, truth, p.eta_d, admin.info1,
     file = here(data_path, d, "basic.RData"))

load(here(data_path, d, "data.list.RData"))
load(here(data_path, d, "basic.RData"))


# ============================================================
# VALIDATION DATASETS & DIRECT ESTIMATES
# ============================================================

validation_direct    <- vector("list", nn)
validation.data.list <- vector("list", nn)

for (ii in seq_len(nn)) {
  
  ppssrs <- pps_srs(n = nCluster, n2 = nIndiv, full = full, FOLD = nfold)
  
  raw <- tryCatch(
    getSample(
      cluidlist     = ppssrs$cluidlist,
      full_betabino = full_betabino,
      split         = ppssrs$split,
      fold          = ppssrs$fold
    ),
    error = function(e) { message("getSample failed [val ii=", ii, "]: ", e$message); NULL }
  )
  
  sd           <- prep_sampled_data(raw)
  sd           <- get_fold(sd, nfold = nfold, strata = "v024")
  cluster.info <- make_cluster_info(sd)
  
  validation.data.list[[ii]] <- sd
  
  vdirect1 <- tryCatch(
    directEST(
      data         = as.data.frame(sd),
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      alt.strata   = "v024",
      aggregation  = FALSE
    ),
    error = function(e) { message("directEST (admin1) failed [val ii=", ii, "]: ", e$message); NULL }
  )
  
  vdirect0 <- tryCatch(
    directEST(data = sd, cluster.info = cluster.info, admin = 0),
    error = function(e) { message("directEST (natl) failed [val ii=", ii, "]: ", e$message); NULL }
  )
  
  validation_direct[[ii]] <- list(fdirect0 = vdirect0, fdirect1 = vdirect1)
}


# ============================================================
# AGGREGATE VALIDATION & TRUTH
# ============================================================

collect_direct1 <- function(direct_list) {
  purrr::imap_dfr(direct_list, function(x, ii) {
    res <- x$fdirect1$res.admin
    if (is.null(res)) return(NULL)
    res[, c("admin1.name", "direct.est", "direct.se")] %>% dplyr::mutate(nn = ii)
  })
}

collect_direct0 <- function(direct_list) {
  purrr::imap_dfr(direct_list, function(x, ii) {
    res <- x$fdirect0$res.natl
    if (is.null(res)) return(NULL)
    res[, c("direct.est", "direct.se")] %>% dplyr::mutate(nn = ii)
  })
}

S0  <- truth$truth$res.admin1[, c("admin1.name", "mean", "population")] %>%
  dplyr::rename(truth = mean)
S1  <- collect_direct1(validation_direct)
D1  <- collect_direct1(full_direct)
S00 <- truth$truth$agg.natl[, "mean"]
S10 <- collect_direct0(validation_direct)
D10 <- collect_direct0(full_direct)

save(S0, S1, D1,    file = here(res_path, d, "S0S1D1.RData"))
save(S00, S10, D10, file = here(res_path, d, "S00S10D10.RData"))

load(here(res_path, d, "S0S1D1.RData"))


# ============================================================
# FULL MODEL FITTING — M1 (cluster, default prior)
# ============================================================

M1 <- vector("list", nn)
# length(M1) <- 50
for (ii in 1:50) {
  start <- Sys.time()
  message("Full model M1 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M1[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info1,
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
      admin.info   = admin.info1,
      admin        = admin,
      model        = model_choice,
      aggregation  = TRUE
      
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

M3 <- vector("list", nn)
pc.u     <- 0.01
pc.alpha <- 0.01
for (ii in  1:50) {
  start <- Sys.time()
  message("Full model M3 ii = ", ii)
  
  sd           <- as.data.frame(data.list[[ii]])
  cluster.info <- make_cluster_info(sd)
  
  M3[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info1,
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

# ============================================================
# COMBINE FULL MODEL RESULTS
# ============================================================

load(here(res_path, d, "M1_full.RData"))
load(here(res_path, d, "M2_full.RData"))
load(here(res_path, d, "M3_full.RData"))

L1  <- purrr::map2_dfr(list(M1, M2, M3), c("M1","M2","M3"), get_long1)
L10 <- purrr::map2_dfr(list(M1, M2, M3), c("M1","M2","M3"), get_long0)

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
    post_a <- as.matrix(obj_a[[ii]]$admin1_post)
    post_b <- as.matrix(obj_b[[ii]]$admin1_post)
    data.frame(
      admin1.name = admin_name_vec,
      colvar      = matrixStats::colVars(post_a - post_b, na.rm = TRUE)
    )
  })
  
  Lvarcov <- lapply(seq_len(n_iter), function(ii) {
    A <- as.matrix(obj_a[[ii]]$admin1_post)
    B <- as.matrix(obj_b[[ii]]$admin1_post)
    
    varA  <- apply(A, 2, var)
    varB  <- apply(B, 2, var)
    covAB <- diag(cov(A, B))
    
    df <- data.frame(admin1.name = admin_name_vec,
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
admin_name_vec <- M1[[1]]$res.admin1$admin1.name
# n_iter         <- length(M1)
n_iter         <- 10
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

for (ii in 1:50) {
  start <- Sys.time()
  message("5-fold CV M1 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  m1c <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "cluster"),
    error = function(e) { message("M1c [ii=",ii,"]: ",e$message); NULL })
  
  m1h <- tryCatch(
    cv.unit(data = sd, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "household"),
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
    cv.fh(data = sd, admin.info = admin.info1, rerun = FALSE,
          nCluster = nCluster, nfold = FOLD, model = model_choice,
          cluster.info = cluster.info, admin = 1, type = "cluster"),
    error = function(e) { message("M2c [ii=",ii,"]: ",e$message); NULL })
  
  m2h <- tryCatch(
    cv.fh(data = sd, admin.info = admin.info1, rerun = FALSE,
          nCluster = nCluster, nfold = FOLD, model = model_choice,
          cluster.info = cluster.info, admin = 1, type = "household"),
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
    cv.unit(data = sd, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "cluster",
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
    cv.unit(data = sd, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = FOLD, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "household",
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


# ============================================================
# 2-FOLD CV WITH RE-SPLITTING — M1
# ============================================================



for (ii in 1:nn) {
  start <- Sys.time()
  message("2-fold CV M1 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  M1c_j <- vector("list", JJ)
  M1h_j <- vector("list", JJ)
  
  for (j in seq_len(JJ)) {
    nfold_j <- 2
    sd_j    <- as.data.frame(get_fold(sd, nfold = nfold_j, strata = "v024"))
    
    M1c_j[[j]] <- tryCatch(
      cv.unit(data = sd_j, admin.info = admin.info1, rerun = FALSE,
              nCluster = nCluster, nfold = nfold_j, model = model_choice,
              cluster.info = cluster.info, admin = 1, type = "cluster"),
      error = function(e) { message("M1c 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
    
    M1h_j[[j]] <- tryCatch(
      cv.unit(data = sd_j, admin.info = admin.info1, rerun = FALSE,
              nCluster = nCluster, nfold = nfold_j, model = model_choice,
              cluster.info = cluster.info, admin = 1, type = "household"),
      error = function(e) { message("M1h 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
  }
  
  L3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV1_resplit    (M1c_j[seq_len(JJ)], "M1", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV1_resplit    (M1h_j[seq_len(JJ)], "M1", "household"), nn = ii)
  )
  
  D3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV_dir1_resplit(M1c_j[seq_len(JJ)], "M1", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV_dir1_resplit(M1h_j[seq_len(JJ)], "M1", "household"), nn = ii)
  ) %>%
    dplyr::left_join(
      S0 %>% dplyr::select(admin1.name, population) %>%
        dplyr::distinct(admin1.name, .keep_all = TRUE),
      by = "admin1.name"
    )
  
  qs::qsave(list(ii = ii, L3 = L3_i, D3 = D3_i),
            file.path(out_dir, sprintf("L3D3_2f_M1_j%d_ii%03d.qs", JJ, ii)))
  
  gc()
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}


# ============================================================
# 2-FOLD CV WITH RE-SPLITTING — M2
# ============================================================

for (ii in 1:nn) {
  start <- Sys.time()
  message("2-fold CV M2 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  M2c_j <- vector("list", JJ)
  M2h_j <- vector("list", JJ)
  
  for (j in seq_len(JJ)) {
    nfold_j <- 2
    sd_j    <- as.data.frame(get_fold(sd, nfold = nfold_j, strata = "v024"))
    
    M2c_j[[j]] <- tryCatch(
      cv.fh(data = sd_j, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = nfold_j, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "cluster"),
      error = function(e) { message("M2c 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
    
    M2h_j[[j]] <- tryCatch(
      cv.fh(data = sd_j, admin.info = admin.info1, rerun = FALSE,
            nCluster = nCluster, nfold = nfold_j, model = model_choice,
            cluster.info = cluster.info, admin = 1, type = "household"),
      error = function(e) { message("M2h 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
  }
  
  L3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV1_resplit    (M2c_j[seq_len(JJ)], "M2", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV1_resplit    (M2h_j[seq_len(JJ)], "M2", "household"), nn = ii)
  )
  
  D3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV_dir1_resplit(M2c_j[seq_len(JJ)], "M2", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV_dir1_resplit(M2h_j[seq_len(JJ)], "M2", "household"), nn = ii)
  ) %>%
    dplyr::left_join(
      S0 %>% dplyr::select(admin1.name, population) %>%
        dplyr::distinct(admin1.name, .keep_all = TRUE),
      by = "admin1.name"
    )
  
  qs::qsave(list(ii = ii, L3 = L3_i, D3 = D3_i),
            file.path(out_dir, sprintf("L3D3_2f_M2_j%d_ii%03d.qs", JJ, ii)))
  
  gc()
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}


# ============================================================
# 2-FOLD CV WITH RE-SPLITTING — M3
# ============================================================

# pc.u=pc.alpha=1

for (ii in 1:nn) {
  start <- Sys.time()
  message("2-fold CV M3 ii = ", ii)
  
  sd           <- data.list[[ii]]
  cluster.info <- make_cluster_info(sd)
  
  M3c_j <- vector("list", JJ)
  M3h_j <- vector("list", JJ)
  
  for (j in seq_len(JJ)) {
    nfold_j <- 2
    sd_j    <- as.data.frame(get_fold(sd, nfold = nfold_j, strata = "v024"))
    
    M3c_j[[j]] <- tryCatch(
      cv.unit(data = sd_j, admin.info = admin.info1, rerun = FALSE,
              nCluster = nCluster, nfold = nfold_j, model = model_choice,
              cluster.info = cluster.info, admin = 1, type = "cluster",
              pc.u = pc.u, pc.alpha = pc.alpha),
      error = function(e) { message("M3c 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
    
    M3h_j[[j]] <- tryCatch(
      cv.unit(data = sd_j, admin.info = admin.info1, rerun = FALSE,
              nCluster = nCluster, nfold = nfold_j, model = model_choice,
              cluster.info = cluster.info, admin = 1, type = "household",
              pc.u = pc.u, pc.alpha = pc.alpha),
      error = function(e) { message("M3h 2F [ii=",ii," j=",j,"]: ",e$message); NULL })
  }
  
  L3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV1_resplit    (M3c_j[seq_len(JJ)], "M3", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV1_resplit    (M3h_j[seq_len(JJ)], "M3", "household"), nn = ii)
  )
  
  D3_i <- dplyr::bind_rows(
    dplyr::mutate(get_long_CV_dir1_resplit(M3c_j[seq_len(JJ)], "M3", "cluster"),   nn = ii),
    dplyr::mutate(get_long_CV_dir1_resplit(M3h_j[seq_len(JJ)], "M3", "household"), nn = ii)
  ) %>%
    dplyr::left_join(
      S0 %>% dplyr::select(admin1.name, population) %>%
        dplyr::distinct(admin1.name, .keep_all = TRUE),
      by = "admin1.name"
    )
  
  qs::qsave(list(ii = ii, L3 = L3_i, D3 = D3_i),
            file.path(out_dir, sprintf("L3D3_2f_M3_j%d_ii%03d.qs", JJ, ii)))
  
  gc()
  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}



# ============================================================
# COMBINE 2-FOLD CV RESULTS
# ============================================================



combine_2f <- function(model_tag) {
  pat    <- sprintf("^L3D3_2f_%s_j\\d+_ii\\d+\\.qs$", model_tag)
  files  <- list.files(out_dir, pattern = pat, full.names = TRUE)
  chunks <- lapply(files, qs::qread)
  list(
    L3 = dplyr::bind_rows(lapply(chunks, `[[`, "L3")),
    D3 = dplyr::bind_rows(lapply(chunks, `[[`, "D3"))
  )
}

res_M1 <- combine_2f("M1")
res_M2 <- combine_2f("M2")
res_M3 <- combine_2f("M3")

L3_all <- dplyr::bind_rows(res_M1$L3, res_M2$L3, res_M3$L3)
D3_all <- dplyr::bind_rows(res_M1$D3, res_M2$D3, res_M3$D3)

qs::qsave(list(L3 = L3_all, D3 = D3_all),
          file.path(out_dir, "L3D3_2f_ALL.qs"))

message("\n=== ALL DONE ===")
message("Output files in: ", out_dir)










lM1=lM3=lM2=lM4=vector("list", 50)
modelres=M1[[1]]
modelresfh=M2[[1]]

for (ii in 6:50) {
  start_time_total <- Sys.time()
  print(ii)
  
  sampled_data <- data.list[[ii]]
  sampled_data$admin2.name.full=NULL
  
  cluster.info <- make_cluster_info(sampled_data)
  
  
  lM1[[ii]]  <- tryCatch({
    loao.unit(
      data=sampled_data,
      modelres=M1[[1]],
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1
      
      
    )
    
    
    
  }, error = function(e) {
    message("M1 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  lM2[[ii]]  <- tryCatch({
    loao.fh(
      data=sampled_data,
      modelres=modelresfh,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1  
    )
    
    
    
  }, error = function(e) {
    message("M2 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  
  
  
  lM3[[ii]]  <- tryCatch({
    loao.unit(       data=sampled_data,
                     modelres=M1[[1]],
                     admin=1,
                     cluster.info = cluster.info,
                     admin.info1 = admin.info1,
                     pc.u=0.01,
                     pc.alpha=0.01
                     
    )
  }, error = function(e) {
    message("M1 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  
  lM4[[ii]]  <- tryCatch({
    loao.fh(
      data=sampled_data,
      modelres=modelresfh,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1 ,
      pc.u=0.01,
      pc.alpha=0.01
    )
    
    
    
  }, error = function(e) {
    message("M2 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  
  message("All models attempted at ii = ", ii)
  
  
  
  end_time_total <- Sys.time()
  timeused <- end_time_total - start_time_total
  message("Time used for ii = ", ii, ": ", timeused)
}


nn=50
#lalo model
{
  O1 <- purrr::map2_dfr(
    list(lM1[1:nn],lM2[1:nn],lM3[1:nn],lM4[1:nn]),
    c("M1","M2","M3","M4"),
    get_long1
  )
  
}
save(O1,file = here(res_path,d,"O1.RData")  )


{ 
  get_long0loao <- function(M, name) {
    tibble::tibble(
      mean = sapply(M, function(x) x$agg.natl$mean),
      nn = seq_along(M),
      model = name,
      fold = "full",
      resplit = NA
    )
  }
  
  O10 <- purrr::map2_dfr(
    list(lM1[1:nn],lM2[1:nn],lM3[1:nn],lM4[1:nn]),
    c("M1","M2","M3","M4"),
    get_long0loao
  )
  
}

save(O10,file = here(res_path,d,"O10.RData")  )


