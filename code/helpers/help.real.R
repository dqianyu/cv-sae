




cvlong15f<- function(D2, L2, pop = NULL, admin_col = "admin1.name") {
  
  lf <- L2 %>%
    dplyr::select(all_of(admin_col), fold, nn, method, model, estimate = mean, sd) %>%
    left_join(
      D2[, c(admin_col, "fold", "nn", "method", "direct.est", "model")], 
      by = c(admin_col, "fold", "nn", "method", "model")
    ) %>%
    mutate(se = (estimate - direct.est)^2)
  lf=na.omit(lf)
  
  cov_by_grp <- lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
      cov = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      var = mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
    )
  
  cov_by_grp$error <- cov_by_grp$m.se + 2 * cov_by_grp$cov - cov_by_grp$var
  
  # Only join population data if provided
  if (!is.null(pop)) {
    cov_by_grp <- left_join(cov_by_grp, pop, by = admin_col)
  }
  
  # Calculate scores - weighted only if pop is provided
  if (!is.null(pop)) {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(error),
        score_un = mean(m.se),
        score_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(error, w = population, na.rm = TRUE),
          NA_real_
        ),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_w, score_un, method)
  } else {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(error),
        score_un = mean(m.se),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_un, method)
  }
  
  return(res)
}
get_long_CV1<-function(M, name, method, admin = 1) {
  funits <- M$funit
  res_col <- paste0("res.admin", admin)
  admin_col <- if (admin == 1) "admin1.name" else "admin2.name.full"
  do.call(rbind, lapply(seq_along(funits), function(f) {
    res <- funits[[f]][[res_col]]
    if (is.null(res)) return(NULL)
    rs <- res[, c(admin_col, "mean", "sd"), drop = FALSE]
    colnames(rs)[1] <- admin_col
    rs$nn <- 1; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- NA;
    rs
  }))
  
}
get_long_CV_dir1<-function(M, name, method, admin = 1) {
  dir_col <- paste0("fdirect", admin)
  res_col <- paste0("res.admin", admin)
  admin_col <- if (admin == 1) "admin1.name" else "admin2.name.full"
  funits <- M[[dir_col]]
  do.call(rbind, lapply(seq_along(funits), function(f) {
    res <- funits[[f]][[res_col]]
    if (is.null(res)) return(NULL)
    rs <- res[, c(admin_col, "direct.est", "direct.se"), drop = FALSE]
    colnames(rs)[1] <- admin_col
    rs$nn <- 1; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- NA
    rs
  }))
}


old_fhModel <- function(data, cluster.info, admin.info, admin = 2,
                        model = "bym2", aggregation = FALSE,
                        var.thresh = 1e-8, ...) {
  res_dir <- directEST(data = data,
                       cluster.info = cluster.info,
                       admin = admin,
                       aggregation = FALSE)

  res_col <- paste0("res.admin", admin)
  dir_res <- res_dir[[res_col]]

  area_col <- if (admin == 2) "admin2.name.full" else "admin1.name"
  bad_names <- subset(dir_res, direct.var < var.thresh)[[area_col]]
  bad_clusters <- cluster.info$data[cluster.info$data[[area_col]] %in% bad_names, "cluster"]
  fhModel(subset(data, !cluster %in% bad_clusters),
          cluster.info = cluster.info,
          admin.info = admin.info,
          admin = admin,
          model = model,
          aggregation = aggregation,
          var.fix = F,
          ...)
}


cv.fh <- function(data, X = NULL, nfold = 5, type = c("cluster", "household"), 
                  rerun = FALSE, admin = 2, admin.info, 
                  cluster.info, admin_col = "admin1.name",
                  model = "bym2", var.fix = (admin == 2),
                  use_old_fh = FALSE, var.thresh = 1e-30, ...) {

  start_time <- proc.time()

  cv_col <- if(type == "cluster") "cv5f" else "cv_within"
  
  funit <- fdirect0 <- fdirect1 <- fdirect2 <- vector("list", nfold)
  
  for (f in 1:nfold) {
    sampled_data_train <- data[data[[cv_col]] != f, ]
    sampled_data_TEST <- data[data[[cv_col]] == f, ]
    
    fdirect0[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 0, 
                               aggregation = FALSE)
    fdirect1[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 1, 
                               aggregation = FALSE)
    fdirect2[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 2, 
                               aggregation = FALSE, var.fix = TRUE)
    
    train_data <- if(type == "cluster") subset(sampled_data_train) else sampled_data_train

    if (use_old_fh) {
      funit[[f]] <- old_fhModel(
        data = train_data,
        cluster.info = cluster.info,
        admin.info = admin.info,
        admin = admin,
        model = model,
        aggregation = FALSE,
        var.thresh = var.thresh,
        control.inla = list(cmin = 0)
      )
    } else {
      funit[[f]] <- fhModel(
        train_data,
        cluster.info = cluster.info,
        admin.info = admin.info,
        admin = admin,
        model = model,
        var.fix = var.fix,
        control.inla = list(cmin = 0)
      )
    }
  }
  

  
  
  # Return results
 M= list(
    funit = funit,
    fdirect0 = fdirect0,
    fdirect1 = fdirect1,
    fdirect2 = fdirect2,
    para = list(
      nfold = nfold,
      # nCluster = nCluster,
      type = type,
      time = proc.time() - start_time
    )
  )
  
 L2= get_long_CV1(M,"M",type, admin = admin)
 D2= get_long_CV_dir1(M,"M",type, admin = admin)
 
  
 # result <- cvlong15f(D2, L2, admin_col = "admin2.name.full")
 
 
 return( M= list(
   # result=result,
   funit = funit,
   fdirect0 = fdirect0,
   fdirect1 = fdirect1,
   fdirect2 = fdirect2,
   D2=D2,
   L2=L2,
   para = list(
     nfold = nfold,
     # nCluster = nCluster,
     type = type,
     time = proc.time() - start_time
   )
 )) 
}



cv.unit <- function(data, X = NULL, nfold = 2, type = c("cluster", "household"), model="bym2",
                    rerun = FALSE, admin = 2, admin.info, cluster.info, 
                    hyper = NULL, pc.u = 1, pc.alpha = 0.01, pop = NULL, 
                    admin_col = "admin1.name", ...) {
  
  start_time <- proc.time()
  
  # Generate folds if needed
  if (rerun) {
    data <- get_fold(data = data, 
                     cluster.info = cluster.info,
                     nfold = nfold,
                     type = type)
  }
  
  # Determine CV column based on type
  cv_col <- if(type == "cluster") "cv5f" else "cv_within"
  
  # Initialize result lists
  funit <- fdirect0 <- fdirect1 <- fdirect2 <- vector("list", nfold)
  
  # Main CV loop
  for (f in 1:nfold) {
    # Split data
    sampled_data_train <- data[data[[cv_col]] != f, ]
    sampled_data_TEST <- data[data[[cv_col]] == f, ]
    
    # Compute direct estimates on test data
    fdirect0[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 0, 
                               aggregation = FALSE)
    fdirect1[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 1, 
                               aggregation = FALSE)
    fdirect2[[f]] <- directEST(sampled_data_TEST, cluster.info, admin = 2, 
                               aggregation = FALSE, var.fix = TRUE)
    
    # Fit model on training data
    if (is.null(hyper)) {
      funit[[f]] <- clusterModel(
        data = sampled_data_train,
        X = X,
        model=model,
        cluster.info = cluster.info,
        admin.info = admin.info,
        stratification = FALSE,
        admin = admin,
        # aggregation = TRUE,
        CI = 0.95,
        pc.alpha = pc.alpha,
        pc.u = pc.u,
        control.inla = list(cmin = 0)
        ,
        ...
      )
      funit[[f]]$inla <- funit[[f]]$inla$waic$waic
      funit[[f]]$samp <- NULL
    } else {
      funit[[f]] <- clusterModel_hyper(
        data = sampled_data_train,
        X = X,
        cluster.info = cluster.info,
        admin.info = admin.info,
        stratification = FALSE,
        admin = admin,
        aggregation = TRUE,
        CI = 0.95,
        hyper = hyper,
        inla.include = FALSE,
        samp.include = FALSE,
        control.inla = list(cmin = 0),
        ...
      )
      funit[[f]]$inla <- funit[[f]]$inla$waic$waic
    }
  }
  
  # Prepare results object
  M <- list(
    funit = funit,
    fdirect0 = fdirect0,
    fdirect1 = fdirect1,
    fdirect2 = fdirect2,
    para = list(
      nfold = nfold,
      hyper = hyper,
      type = type,
      time = proc.time() - start_time
    )
  )
  
  # Calculate scores
  L2 <- get_long_CV1(M, "M", type, admin = admin)
  D2 <- get_long_CV_dir1(M, "M", type, admin = admin)
  
  # result <- cvlong15f(D2, L2, pop = ZambiaPopWomen$admin1_pop, admin_col = admin_col)
  
  
  
  
  # Return combined results
  return(list(
    # result = result,
    funit = funit,
    fdirect0 = fdirect0,
    fdirect1 = fdirect1,
    fdirect2 = fdirect2,
    D2=D2,
    L2=L2,
    para = list(
      nfold = nfold,
      hyper = hyper,
      type = type,
      time = proc.time() - start_time
    )
  ))
}

# ============================================================
# HELPERS: Cross-validation comparison utilities
# ============================================================

get_lf <- function(D22, L22, admin_col = "admin1.name") {
  tr <- D22 %>% dplyr::select(-any_of(c("population", "resplit")))
  
  L22 %>%
    dplyr::select(all_of(admin_col), fold, nn, model, method, estimate = mean) %>%
    dplyr::left_join(tr, by = c(admin_col, "fold", "nn", "method", "model")) %>%
    mutate(se = (estimate - direct.est)^2)
}


get_cov_by_grp <- function(lf, admin_col = "admin1.name") {
  lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
      n    = sum(!is.na(se)),
      m.se = mean(se,                                          na.rm = TRUE),
      vi   = mean((direct.est - mean(direct.est, na.rm=TRUE))^2, na.rm = TRUE),
      ci   = mean((direct.est - mean(direct.est, na.rm=TRUE)) * 
                    (estimate  - mean(estimate,   na.rm=TRUE)),  na.rm = TRUE),
      var  = mean((direct.est - mean(direct.est, na.rm=TRUE))^2, na.rm = TRUE),
      .groups = "drop"
    )
}


get_any_diff <- function(dt1, dt2, key, diffby, diffname = "diff") {
  stopifnot(is.data.frame(dt1), is.data.frame(dt2))
  if (!is.character(key)      || length(key)      == 0) stop("`key` must be a non-empty character vector.")
  if (!is.character(diffby)   || length(diffby)   != 1) stop("`diffby` must be a single column name.")
  if (!is.character(diffname) || length(diffname) != 1) stop("`diffname` must be a single string.")
  
  miss1 <- setdiff(c(key, diffby), names(dt1))
  miss2 <- setdiff(c(key, diffby), names(dt2))
  if (length(miss1)) stop("dt1 is missing columns: ", paste(miss1, collapse = ", "))
  if (length(miss2)) stop("dt2 is missing columns: ", paste(miss2, collapse = ", "))
  
  dplyr::left_join(
    dplyr::select(dt1, all_of(key), dt1_target = all_of(diffby)),
    dplyr::select(dt2, all_of(key), dt2_target = all_of(diffby)),
    by = key
  ) %>%
    mutate("{diffname}" := dt1_target - dt2_target)
}


# get_diff_theo21 <- function(lf_M1, lf_M2, admin_col = "admin1.name") {
#   join_keys <- c(admin_col, "fold", "nn", "method")
#   
#   lf_M1 %>%
#     inner_join(lf_M2, by = join_keys, suffix = c("_M1", "_M2")) %>%
#     mutate(
#       est_diff   = estimate_M1   - estimate_M2,
#       est_diff2   = estimate_M1   - estimate_M2,
#       estimate   = estimate_M1,
#       direct.est = direct.est_M1,
#       direct.se  = direct.se_M1
#     ) %>%
#     group_by(across(all_of(admin_col)), method, nn) %>%
#     summarise(
#       n    = n(),
#       bd3  = mean((direct.est - mean(direct.est))^2) * mean(est_diff^2),
#       bd4  =  var(direct.est) * mean(est_diff^2),
#       bd   = var(direct.est) *var(est_diff),
#       bd2  = mean(direct.se^2) * mean(est_diff^2),
#       estdiff = mean(est_diff),
#       .groups = "drop"
#     )
# }



get_bd_9_REAL<-function(DD, M1, M2, admin_col = "admin1.name"){
  

  if(admin_col=="admin1.name"){
  
    A <- as.matrix(M1$admin1_post)
    B <- as.matrix(M2$admin1_post)
    
    varA  <- apply(A, 2, var)      # Var(M4)
    varB  <- apply(B, 2, var)      # Var(M2)
    covAB <- diag(cov(A, B))       # Cov(M4, M2)
    
   set<- data.frame(
      admin1.name = M2$res.admin1$admin1.name,
      var_M1 = varA,
      var_M2 = varB,
      cov = covAB,
      colvar = matrixStats::colVars(
        as.matrix(M2$admin1_post - M1$admin1_post),
        na.rm = TRUE
      )
    )
 
    term1<-DD$res.admin1%>%dplyr::select(all_of(admin_col), direct.var)
    
    # term21<-M1$res.admin1%>%dplyr::mutate(var1=sd^2)%>%dplyr::select(all_of(admin_col), var1)
    # term22<-M2$res.admin1%>%dplyr::mutate(var3=sd^2)%>%dplyr::select(all_of(admin_col), var3)
    bd<-term1%>%inner_join(set,by=admin_col)%>%
      plyr::mutate(bdtotalpost=direct.var *(var_M1+var_M2),
                   bdvardiff=direct.var *(colvar),
                   )%>%dplyr::select(all_of(admin_col), bdtotalpost,bdvardiff)
    
  }else{
    
    A <- as.matrix(M1$admin2_post)
    B <- as.matrix(M2$admin2_post)
    
    varA  <- apply(A, 2, var)      # Var(M4)
    varB  <- apply(B, 2, var)      # Var(M2)
    covAB <- diag(cov(A, B))       # Cov(M4, M2)
    
    set<- data.frame(
      admin2.name.full = M2$res.admin2$admin2.name.full,
      var_M1 = varA,
      var_M2 = varB,
      cov = covAB,
      colvar = matrixStats::colVars(
        as.matrix(M2$admin2_post - M1$admin2_post),
        na.rm = TRUE
      )
    )
    
    
    term1<-DD$res.admin2%>%dplyr::select(all_of(admin_col), direct.var)
    # term21<-M1$res.admin2%>%dplyr::mutate(var1=sd^2)%>%dplyr::select(all_of(admin_col), var1)
    # term22<-M2$res.admin2%>%dplyr::mutate(var3=sd^2)%>%dplyr::select(all_of(admin_col), var3)
    bd<-term1%>%inner_join(set,by=admin_col)%>%
      plyr::mutate(bdtotalpost= 2*direct.var *(var_M1+var_M2),
                   bdvardiff=direct.var *(colvar),
      )%>%dplyr::select(all_of(admin_col), bdtotalpost,bdvardiff)
  }
  

bd 
}




get_diff_theo21 <- function(lf_M1, lf_M2, admin_col = "admin1.name") {
  join_keys <- c(admin_col, "fold", "nn", "method")
  
  lf_M1 %>%
    inner_join(lf_M2, by = join_keys, suffix = c("_M1", "_M2")) %>%
    mutate(
      est_diff   = estimate_M1 - estimate_M2,
      est_diff2  = estimate_M1 - estimate_M2,
      estimate   = estimate_M1,
      direct.est = direct.est_M1,
      direct.se  = direct.se_M1
    ) %>%
    filter(!is.na(direct.est) & !is.na(direct.se)) %>%
    group_by(across(all_of(admin_col)), method, nn) %>%
    summarise(
      n       = sum(!is.na(est_diff)),
      # bd3     = mean((direct.est - mean(direct.est, na.rm=TRUE))^2, na.rm=TRUE) * mean(est_diff^2, na.rm=TRUE),
      bd51     = var(direct.est,  na.rm=TRUE) * mean(est_diff^2, na.rm=TRUE),
      # bd      = var(direct.est,  na.rm=TRUE) * var(est_diff,    na.rm=TRUE),
      bd52     = mean(direct.se^2, na.rm=TRUE) * mean(est_diff^2, na.rm=TRUE),
      estdiff = mean(est_diff,   na.rm=TRUE),
      .groups = "drop"
    )
}
# Helper: join two cov_by_grp tables and compute mse difference
get_mse_diff <- function(cov_M1, cov_M2, admin_col = "admin1.name",
                         keys  = c(admin_col, "model", "method", "nn"),
                         keys2 = c(admin_col, "method", "nn")) {
  cov_M1 %>%
    dplyr::select(all_of(keys), ci_M1 = ci, m.se_M1 = m.se) %>%
    inner_join(
      cov_M2 %>% dplyr::select(all_of(keys2), ci_M2 = ci, m.se_M2 = m.se),
      by = keys2
    ) %>%
    mutate(diffmse = m.se_M1 - m.se_M2,
           diffmse2 = (m.se_M1+ 2*ci_M1) - (m.se_M2+  2*ci_M2)) %>%

    dplyr::select(all_of(keys2), diffmse,diffmse2)
}


# compute_out(M1c, M3c, "cluster")
# M11=M1c
# M33=M3c
# cv_type_label="cluster"
compute_out <- function(M11, M33, DD=DD, M1=M1, M2=M3, cv_type_label, admin_col = "admin1.name") {
  lf_M1  <- get_lf(M11$D2, M11$L2, admin_col = admin_col)
  lf_M2  <- get_lf(M33$D2, M33$L2, admin_col = admin_col)
  cov_M1 <- get_cov_by_grp(lf_M1, admin_col = admin_col)
  cov_M2 <- get_cov_by_grp(lf_M2, admin_col = admin_col)
  
  get_mse_diff(cov_M1, cov_M2, admin_col = admin_col) %>%
    left_join(get_diff_theo21(lf_M1, lf_M2, admin_col = admin_col), by = c(admin_col, "method", "nn")) %>%
    left_join(get_bd_9_REAL(DD, M1, M2,admin_col = admin_col), by = c(admin_col)) %>%
    
    tidyr::drop_na() %>%
    mutate(cv_type = cv_type_label)
}
# compute_out(M1c, M3c,  DD=DD, M1=M1, M2=M3,"cluster",admin_col = "admin1.name")


# ============================================================
# SHARED PLOT HELPER
# ============================================================


# 
# make_map_dat <- function(out, cv_type_label, ei="diffmse2" ,metric = "bd") {
#   out %>%
#     filter(cv_type == cv_type_label) %>%
#     mutate(value = ifelse(abs(.data[[ei]]) > 2*sqrt(.data[[metric]]), abs(.data[[ei]]), NA_real_)) %>%
#     dplyr::select(admin1.name, value) %>%
#     rename("{cv_type_label}" := value)
# }

make_map_dat <- function(out, cv_type_label, ei = "diffmse2", metric = "bd51") {
  out %>%
    filter(cv_type == cv_type_label) %>%
    mutate(
      ei_val    = .data[[ei]],
      threshold = 2 * sqrt(.data[[metric]]),
      value     = ifelse(abs(ei_val) > threshold, ei_val, NA_real_)
    ) %>%
    dplyr::select(admin1.name, value) %>%
    rename("{cv_type_label}" := value)
}


# 
# make_map_dat2 <- function(out, cv_type_label, ei="diffmse2" ,metric = "bd") {
#   out %>%
#     filter(cv_type == cv_type_label) %>%
#     mutate(value = ifelse(abs(.data[[ei]]) > 2*sqrt(.data[[metric]]), abs(.data[[ei]]), NA_real_)) %>%
#     dplyr::select(admin2.name.full, value) %>%
#     rename("{cv_type_label}" := value)
# }

make_map_dat2 <- function(out, cv_type_label, ei = "diffmse2", metric = "bd51") {
  out %>%
    filter(cv_type == cv_type_label) %>%
    mutate(
      ei_val    = .data[[ei]],
      threshold = 2 * sqrt(.data[[metric]]),
      value     = ifelse(abs(ei_val) > threshold, ei_val, NA_real_)
    ) %>%
    dplyr::select(admin2.name.full, value) %>%
    rename("{cv_type_label}" := value)
}




# ── Convenience wrapper: build df_admin + df_agg and call scatter_plot_combined
make_scatter <- function(out, ei, metric, title = "",a=7) {
  df_admin <- out %>% mutate(x = (.data[[ei]]), y = 2 * sqrt(.data[[metric]]))
  df_agg   <- out %>%
    group_by(cv_type, nn) %>%
    summarise(x =mean((.data[[ei]])),
              # x = mean(abs(.data[[ei]])),
              y = 2 * mean(sqrt(.data[[metric]])),
              .groups = "drop")
  scatter_plot_combined(df_admin, df_agg, title = title)
}



# ── Scatter plot: admin-level points + aggregated overlay ─────────────────────
#a to control lim
scatter_plot_combined <- function(df_admin, df_agg, title = "",a=7) {
  
  df_combined <- bind_rows(
    df_admin %>% mutate(level = "Subnational"),
    df_agg   %>% mutate(level = "Aggregated")
  )
  
  lims <- range(c(df_combined$x, df_combined$y), na.rm = TRUE)
  # 
  # df_combined %>%
  #   mutate(above = y > x) %>%
  #   ggplot(aes(x = x, y = y)) +
  #   geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  #   geom_point(data = ~ filter(.x, level == "Subnational"),
  #              aes(color = above, shape = level), size = 1,alpha=0.5) +
  #   geom_point(data = ~ filter(.x, level == "Aggregated"),
  #              aes(shape = level), size = 3, stroke = 1.5, color = "darkgreen") +
  #   scale_color_manual(
  #     values = c("TRUE" = "red", "FALSE" = "black"),
  #     labels = c("TRUE" = "Difference above bound", "FALSE" = "Difference below bound"),
  #     name   = NULL
  #   ) +
  #   scale_shape_manual(values = c("Subnational" = 16, "Aggregated" = 8), name = NULL) +
  #   facet_wrap(~ cv_type, nrow = 1) +
  #   scale_x_continuous(limits = lims) +
  #   scale_y_continuous(limits = lims) +
  #   coord_equal() +
  #   labs(title = title, x = "abs(score difference)", y = "Threshold") +
  #   theme_bw(base_size = 12) +
  #   theme(panel.grid.minor = element_blank(),
  #         legend.position  = "bottom",
  #         legend.box       = "horizontal") +
  #   guides(
  #     color = guide_legend(order = 1,
  #                          override.aes = list(shape = 16, size = 3, alpha = 0.5)),
  #     shape = guide_legend(order = 2,
  #                          override.aes = list(
  #                            color  = c("grey40", "darkgreen"),
  #                            size   = c(2, 3),
  #                            stroke = c(0, 1.5),
  #                            alpha  = c(0.7, 1)
  #                          ))
  #   )
  # df_combined %>%
  #   mutate(
  #     label = cv_type,  # or whatever facet label you want
  #     level = factor(level, levels = c("Aggregated", "Subnational"))
  #   ) %>%
  #   ggplot(aes(x = y, y = diffmse2)) +          # x = Error Bound, y = signed diff
  #   geom_ribbon(
  #     data = data.frame(x = seq(0, max(df_combined$y) * 1.3, length.out = 200)),
  #     aes(x = x, ymin = -x, ymax = x),
  #     fill = "red", alpha = 0.15, inherit.aes = FALSE
  #   ) +
  #   geom_abline(intercept = 0, slope =  1, linetype = "dashed", color = "grey40") +
  #   geom_abline(intercept = 0, slope = -1, linetype = "dashed", color = "grey40") +
  #   # Subnational points: colored/shaped by region
  #   geom_point(
  #     data = ~ filter(.x, level == "Subnational"),
  #     aes(color = admin1.name, shape = admin1.name),
  #     size = 2, alpha = 0.9
  #   ) +
  #   # Aggregated point: fixed dark green asterisk, no region mapping
  #   geom_point(
  #     data = ~ filter(.x, level == "Aggregated"),
  #     shape = 8, size = 3, stroke = 1.5, color = "darkgreen",
  #     inherit.aes = TRUE
  #   ) +
  #   scale_shape_manual(values = shared_shapes) +
  #   scale_color_manual(values = shared_colors) +
  #   facet_wrap(~ cv_type, nrow = 1) +
  #   coord_equal(
  #     xlim = c(0,    max(df_combined$y) * 1.1),
  #     ylim = c(-max(df_combined$y) * 0.6,
  #              max(df_combined$y) * 0.6)
  #   ) +
  #   labs(
  #     title  = title,
  #     x      = "Error Bound",
  #     y      = "CV MSE Difference",
  #     shape  = "Admin 1",
  #     color  = "Admin 1"
  #   ) +
  #   theme_bw(base_size = 10) +
  #   theme(panel.grid.minor = element_blank(),
  #         legend.position  = "right")
  # 
  # df_combined %>%
  #   mutate(
  #     above = y > x,
  #     level = factor(level, levels = c("Aggregated", "Subnational"))
  #   ) %>%
  #   ggplot(aes(x = x, y = y)) +
  #   geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  #   geom_point(data = ~ filter(.x, level == "Subnational"),
  #              aes(color = above, shape = level), size = 1.5, alpha = 0.7) +
  #   geom_point(data = ~ filter(.x, level == "Aggregated"),
  #              aes(shape = level), size = 2.5, stroke = 1.5, color = "darkgreen") +
  #   scale_color_manual(
  #     values = c("TRUE" = "red", "FALSE" = "black"),
  #     guide  = "none"
  #   ) +
  #   scale_shape_manual(
  #     values = c("Aggregated" = 8, "Subnational" = 16),
  #     name   = NULL
  #   ) +
  #   facet_wrap(~ cv_type, nrow = 1) +
  #   scale_x_continuous(limits = lims) +
  #   scale_y_continuous(limits = lims) +
  #   coord_equal() +
  #   labs(title = title, x = "abs(score difference)", y = "Error Bound") +
  #   theme_bw(base_size = 12) +
  #   theme(panel.grid.minor = element_blank(),
  #         legend.position  = "right") +
  #   guides(
  #     shape = guide_legend(
  #       override.aes = list(
  #         colour = c("black", "black")
  #       )
  #     )
  #   )

  # 
  # df_combined %>%
  #   mutate(level = factor(level, levels = c("Aggregated", "Subnational"))) %>%
  #   ggplot(aes(x = y, y = x)) +
  #   geom_ribbon(
  #     data = data.frame(x = seq(0, max(df_combined$y) * 10, length.out = 200)),
  #     aes(x = x, ymin = -x, ymax = x),
  #     fill = "red", alpha = 0.15, inherit.aes = FALSE
  #   ) +
  #   geom_abline(intercept = 0, slope =  1, linetype = "dashed", color = "grey40") +
  #   geom_abline(intercept = 0, slope = -1, linetype = "dashed", color = "grey40") +
  #   geom_point(aes(color = level, shape = level), size = 2.5, alpha = 0.9) +
  #   scale_shape_manual(values = c("Subnational" = 16, "Aggregated" = 8)) +
  #   scale_color_manual(values = c("Subnational" = "black", "Aggregated" = "darkgreen")) +
  #   facet_wrap(~ cv_type, nrow = 1) +
  #   coord_equal(
  #     xlim = c(0,    max(df_combined$y) * 1.1*a),
  #     ylim = c(-max(df_combined$y) * 0.6*a,
  #              max(df_combined$y) * 0.6*a)
  #   ) +
  #   labs(
  #     title = title,
  #     x     = "Error Bound",
  #     y     = "CV MSE Difference",
  #     color = NULL,
  #     shape = NULL
  #   ) +
  #   theme_bw(base_size = 10) +
  #   theme(panel.grid.minor = element_blank(),
  #         legend.position  = "right")
  
  # a=7
  df_combined %>%
    mutate(
      level   = factor(level, levels = c("Aggregated", "Subnational")),
      outside = abs(x) > y          # TRUE = in red region (|CV MSE Diff| > Error Bound)
    ) %>%
    ggplot(aes(x = y, y = x)) +
    geom_ribbon(
      data = data.frame(x = seq(0, max(df_combined$y) * 50, length.out = 200)),
      aes(x = x, ymin = -x, ymax = x),
      fill = "red", alpha = 0.15, inherit.aes = FALSE
    ) +
    geom_abline(intercept = 0, slope =  1, linetype = "dashed", color = "grey40") +
    geom_abline(intercept = 0, slope = -1, linetype = "dashed", color = "grey40") +
    # Subnational: small, red if outside bound
    geom_point(
      data = ~ filter(.x, level == "Subnational"),
      aes(color = outside, shape = level),
      size = 2, alpha = 0.4
    ) +
    # Aggregated: large star, always darkgreen
    geom_point(
      data = ~ filter(.x, level == "Aggregated"),
      aes(shape = level),
      size = 2.5, stroke = 1.5, color = "darkgreen", alpha = 0.7
    ) +
    scale_shape_manual(values = c("Subnational" = 16, "Aggregated" = 8), name = NULL) +
    scale_color_manual(
      values = c("TRUE" = "black", "FALSE" = "red"),
      guide  = "none"
    ) +
    facet_wrap(~ cv_type, nrow = 1) +
    coord_equal(
      xlim = c(0,    max(df_combined$y) * 1.1 * a),
      ylim = c(-max(df_combined$y) * 0.6 * a,
               max(df_combined$y) * 0.6 * a)
    ) +
    labs(
      title = title,
      x     = "Error Bound",
      y     = "CV MSE Difference",
      shape = NULL
    ) +
    theme_bw(base_size = 10) +
    theme(panel.grid.minor = element_blank(),
          legend.position  = "right") +
    guides(
      shape = guide_legend(override.aes = list(colour = c("darkgreen", "black")))
    )
  
  
  }

# ── Admin-1 map helpers ───────────────────────────────────────────────────────
make_map_dat <- function(out, cv_type_label, ei = "diffmse2", metric = "bd51") {
  out %>%
    filter(cv_type == cv_type_label) %>%
    mutate(
      ei_val    = .data[[ei]],
      threshold = 2 * sqrt(.data[[metric]]),
      value     = ifelse(abs(ei_val) > threshold, ei_val, NA_real_)
    ) %>%
    dplyr::select(admin1.name, value) %>%
    rename("{cv_type_label}" := value)
}

make_map <- function(dat, var_name, title = "", legend_name = "difference") {
  vals      <- dat[[var_name]]
  val_range <- range(vals, na.rm = TRUE)
  lim <- if (all(is.na(vals)) || diff(val_range) == 0) {
    c(-1, 1) * max(abs(val_range), 1e-6)
  } else {
    c(-1, 1) * max(abs(val_range))
  }
  
  mapPlot(
    data         = dat,
    geo          = poly.adm1,
    by.data      = "admin1.name",
    by.geo       = "NAME_1",
    is.long      = FALSE,
    variable     = var_name,
    value        = var_name,
    legend.label = "",
    size         = 0.1,
    border       = "gray40",
    ncol         = 1
  ) +
    ggtitle(title) +
    scale_fill_gradient2(
      low      = "blue",
      mid      = "white",
      high     = "red",
      midpoint = 0,
      limits   = lim,
      na.value = "grey80",
      name     = legend_name
    )
}
# ── Admin-2 map helpers ───────────────────────────────────────────────────────
make_map_dat2 <- function(out, cv_type_label, ei = "diffmse2", metric = "bd51") {
  out %>%
    filter(cv_type == cv_type_label) %>%
    mutate(
      ei_val    = .data[[ei]],
      threshold = 2 * sqrt(.data[[metric]]),
      value     = ifelse(abs(ei_val) > threshold, ei_val, NA_real_)
    ) %>%
    dplyr::select(admin2.name.full, value) %>%
    rename("{cv_type_label}" := value)
}


make_map2 <- function(dat, var_name, title = "", legend_name = "difference") {
  vals      <- dat[[var_name]]
  val_range <- range(vals, na.rm = TRUE)
  lim <- if (all(is.na(vals)) || diff(val_range) == 0) {
    c(-1, 1) * max(abs(val_range), 1e-6)
  } else {
    c(-1, 1) * max(abs(val_range))
  }
  
  mapPlot(
    data         = dat,
    geo          = poly.adm2,
    by.data      = "admin2.name.full",
    by.geo       = "admin2.name.full",
    is.long      = FALSE,
    variable     = var_name,
    value        = var_name,
    legend.label = "",
    size         = 0.1,
    border       = "gray40",
    ncol         = 1
  ) +
    ggtitle(title) +
    scale_fill_gradient2(
      low      = "blue",
      mid      = "white",
      high     = "red",
      midpoint = 0,
      limits   = lim,
      na.value = "grey80",
      name     = legend_name
    )
}





