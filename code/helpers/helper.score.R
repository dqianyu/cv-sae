
  # ---
  # 
  # ## 2. Get Score
  # 
  # | Function | Level | Description |
  # |---|---|---|
  # | `oraclee1()` | Subnational | Oracle MSE, aggregated |
  # | `oraclee1_admin()` | Subnational | Oracle MSE by admin area |
  # | `oraclelonghalf1()` | Subnational | Oracle MSE via CV folds |
  # | `oraclelonghalf1_admin()` | Subnational | Oracle MSE via CV folds, by admin area |
  # | `oraclee0()` | National | Oracle MSE |
  # | `oraclelonghalf0()` | National | Oracle MSE via CV folds |
  # | `cvlong15f()` | Subnational | Standard 5-fold CV score |
  # | `cvlong15f0()` | National | Standard 5-fold CV score |
  # | `cvlong15f_cov()` | Subnational | CV score with covariance correction (Theorem 1) |
  # | `externall1()` | Subnational | External validation |
  # | `externall0()` | National | External validation |
  # | `externall1_agg()` | Subnational | External validation with bias correction |
  # | `doubledip1()` | Subnational | Double-dip validation |
  # | `doubledip0()` | National | Double-dip validation |
  # | `doubledip1_agg()` | Subnational | Double-dip with bias correction |
  # 
  # ---
  # 
  # ## 3. Get Difference
  # 
  # | Function | Description |
  # |---|---|
  # | `get_lf()` | Build long-format fold-level frame with SE and bias columns |
  # | `get_cov_by_grp()` | Covariance decomposition summaries by (area, model, method, nn) |
  # | `get_diff_theo21()` | Fold-level MSE differences between two models |
  # | `get_any_diff()` | Generic column difference between two data frames |
  # | `get_line_diffs()` | Per-area differences in line5, line6, line9, and MSE across two models |





# ---
# 
# ## 2. Get Score
# ---


# ==============================================================================
#  oracle ALL TYPE
# ==============================================================================

#' Calculate oracle error (aggregated)
#'
#' @param S0 Data frame with admin area, truth, and population
#' @param L1 Data frame with model predictions
#' @param admin_col Character string, name of admin column (e.g., "admin1.name", "admin2.name.full")
#' @return Data frame with mean_se by model and nn
oraclee1 <- function(S0, L1, admin_col) {
  tem <- left_join(L1, S0, by = admin_col)
  tem$se <- (tem$mean - tem$truth)^2
  pop_w <- S0 %>%
    dplyr::select(dplyr::all_of(admin_col), population) %>%
    dplyr::distinct()
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se = mean(se, na.rm = TRUE),
      wmean_se = weighted.mean(se, w = population, na.rm = TRUE),
      
      .groups = "drop"
    )
  
  return(by_model_nn)
}

#' Calculate oracle error using CV folds
#'
#' @param S0 Data frame with admin area and truth
#' @param L2 Data frame with CV fold predictions
#' @param admin_col Character string, name of admin column
#' @return Data frame with wmean_se by model, method, and nn
# oraclelonghalf1 <- function(S0, L2, admin_col) {
#   # Prepare truth
#   tr <- S0
#   tr$population <- 1
#   
#   # Join, compute squared error and weight
#   lf <- L2 %>%
#     select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
#     left_join(tr, by = admin_col) %>%
#     filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
#     mutate(
#       se = (estimate - truth)^2,
#       wse = se * population
#     )
#   
#   # Population-weighted SE within each fold
#   per_fold <- lf %>%
#     group_by(model, method, nn, fold) %>%
#     summarise(weighted_se = sum(wse) / sum(population), .groups = "drop")
#   
#   # Average over folds
#   by_model_iter <- per_fold %>%
#     group_by(method, nn, model) %>%
#     summarise(wmean_se = mean(weighted_se), .groups = "drop") %>%
#     arrange(model, method, nn, wmean_se)
#   
#   return(by_model_iter)
# }


oraclelonghalf1 <- function(S0, L2, admin_col) {
  # Join estimates with truth
  lf <- L2 %>%
    select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
    left_join(S0, by = admin_col) %>%
    filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
    mutate(se = (estimate - truth)^2)
  
  # Step 1: Average SE per admin area across folds
  per_admin <- lf %>%
    group_by(model, method, nn, across(all_of(admin_col))) %>%
    summarise(
      mean_se_by_fold = mean(se),        # unweighted avg over folds
      population      = first(population),
      .groups = "drop"
    )
  
  # Step 2: Aggregate across admin areas
  by_model_iter <- per_admin %>%
    group_by(model, method, nn) %>%
    summarise(
      wmean_se = sum(mean_se_by_fold * population) / sum(population),
      mean_se  = mean(mean_se_by_fold),
      .groups = "drop"
    ) %>%
    arrange(model, method, nn)
  
  return(by_model_iter)
}


oraclelonghalf1_2f <- function(S0, L3, admin_col) {
  # Join estimates with truth
  lf <- L3 %>%
    select(all_of(admin_col), model, fold, nn,resplit, method, estimate = mean) %>%
    left_join(S0, by = admin_col) %>%
    filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
    mutate(se = (estimate - truth)^2)
  
  # Step 1: Average SE per admin area across folds
  per_admin <- lf %>%
    group_by(model, method, nn, across(all_of(admin_col))) %>%
    summarise(
      mean_se_by_fold = mean(se),        # unweighted avg over folds
      population      = first(population),
      .groups = "drop"
    )
  
  # Step 2: Aggregate across admin areas
  by_model_iter <- per_admin %>%
    group_by(model, method, nn) %>%
    summarise(
      wmean_se = sum(mean_se_by_fold * population) / sum(population),
      mean_se  = mean(mean_se_by_fold),
      .groups = "drop"
    ) %>%
    arrange(model, method, nn)
  
  return(by_model_iter)
}

oraclelonghalf1_admin <- function(S0, L2, admin_col) {
  # Join estimates with truth
  lf <- L2 %>%
    select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
    left_join(S0, by = admin_col) %>%
    filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
    mutate(se = (estimate - truth)^2)
  
  # Step 1: Average SE per admin area across folds
  per_admin <- lf %>%
    group_by(model, method, nn, across(all_of(admin_col))) %>%
    summarise(
      mean_se_by_fold = mean(se),        # unweighted avg over folds
      population      = first(population),
      .groups = "drop"
    )
  
  return(per_admin)
}




oraclee1_admin<-function(S0,L1,admin_col){
  
  
  tem=left_join(L1,S0,by=admin_col)
  
  tem$se=(tem$mean-tem$truth)^2
  
  
  tem
  
}





#' Calculate oracle error at national level
#'
#' @param S00 Numeric scalar - national truth value
#' @param L10 Data frame with national predictions
#' @return Data frame with mean_se by model and nn
oraclee0 <- function(S00, L10) {
  L10$se <- (L10$mean - S00)^2
  
  by_model_nn <- L10 %>%
    group_by(model, nn) %>%
    summarise(
      mean_se = mean(se, na.rm = TRUE),
      .groups = "drop"
    )
  
  return(by_model_nn)
}

#' Calculate oracle error using CV folds at national level
#'
#' @param S00 Numeric scalar - national truth value
#' @param L20 Data frame with national CV fold predictions
#' @return Data frame with mean_se by model, method, and nn
oraclelonghalf0 <- function(S00, L20) {
  lf <- L20 %>%
    select(model, fold, nn, method, estimate = mean) %>%
    filter(!is.na(estimate)) %>%
    mutate(se = (estimate - S00)^2)
  
  per_fold <- lf %>%
    group_by(model, method, nn, fold) %>%
    summarise(se_fold = mean(se), .groups = "drop")
  
  by_model_iter <- per_fold %>%
    group_by(method, nn, model) %>%
    summarise(mean_se = mean(se_fold), .groups = "drop") %>%
    arrange(model, method, nn, mean_se)
  
  return(by_model_iter)
}


# ==============================================================================
#  CROSS VALIDATE
# ==============================================================================

#' Standard 5-fold CV score
#'
#' @param D2 Direct estimates by fold
#' @param L2 Model predictions by fold
#' @param pop Population weights
#' @param admin_col Character string, name of admin column
#' @return Data frame with scores by model, method, and nn

cvlong15f<- function(D2, L2, pop = NULL, admin_col) {
  
  lf <- L2 %>%
    select(all_of(admin_col), fold, nn, method, model, estimate = mean, sd) %>%
    left_join(
      D2[, c(admin_col, "fold", "nn", "method", "direct.est", "model")], 
      by = c(admin_col, "fold", "nn", "method", "model")
    ) %>%
    mutate(se = (estimate - direct.est)^2)
  lf=na.omit(lf)
  
  cov_by_grp <- lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
    #  n=n(),
     # cov1= (n-1)/n*cov(direct.est,estimate),
      cov = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      var = mean((direct.est - mean(direct.est))^2),
      # var = mean((direct.est - mean(direct.est)))^2,  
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
        score_un_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(m.se, w = population, na.rm = TRUE),
          NA_real_
        ),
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




cvlong15f_2f<- function(D3, L3, pop = NULL, admin_col) {
  
  lf <- L3 %>%
    select(all_of(admin_col), fold, nn, method,resplit, model, estimate = mean, sd) %>%
    left_join(
      D3[, c(admin_col, "fold", "nn", "method", "direct.est", "model","resplit")], 
      by = c(admin_col, "fold", "nn", "method", "model","resplit")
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
        score_un_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(m.se, w = population, na.rm = TRUE),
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
      dplyr::relocate(model, nn, score, score_un, score_un_w,score_w, method)
  }
  
  return(res)
}


cvlong15f_admin1<- function(D2, L2, pop = NULL, admin_col) {
  
  lf <- L2 %>%
    select(all_of(admin_col), fold, nn, method, model, estimate = mean, sd) %>%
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
  
  cov_by_grp$error_ci <- cov_by_grp$m.se + 2 * cov_by_grp$cov #- cov_by_grp$var
  cov_by_grp$error_civi <- cov_by_grp$m.se + 2 * cov_by_grp$cov - cov_by_grp$var
  

  
  return(cov_by_grp)
}



#' 5-fold CV score with truth
#'
#' @param D2 Direct estimates by fold
#' @param L2 Model predictions by fold
#' @param S0 Truth data
#' @param admin_col Character string, name of admin column
#' @param rotate Logical, whether to rotate folds
#' @return Data frame with score by model, method, and nn
# cvlong15f_cov <- function(D2, L2, S0, admin_col, rotate = FALSE) {
#   
#   if (rotate == TRUE) {
#     L2t <- L2
#     L2t$fold <- dplyr::recode(L2$fold, `1` = 2L, `2` = 3L, `3` = 4L, `4` = 5L, `5` = 1L)
#     L2 <- L2t
#   }
#   
#   tr <- left_join(D2, S0, by = admin_col)
#   tr$population <- NULL
#   tr$resplit <- NULL
#   
#   lf <- L2 %>%
#     select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
#     left_join(tr, by = c(admin_col, "fold", "nn", "method", "model")) %>%
#     mutate(
#       se = (estimate - direct.est)^2,
#       bias1 = truth - direct.est,
#       bias2 = truth - estimate,
#       sq2 = (truth - direct.est)^2,
#       cov3 = (estimate - truth) * (direct.est - truth)
#     )
#   
#   lf <- na.omit(lf)
#   
#   cov_by_grp <- lf %>%
#     group_by(across(all_of(admin_col)), model, method, nn) %>%
#     summarise(
#       n = n(),
#       line6 = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
#       m.se = mean(se),
#       m.bias1 = mean(bias1)^2,
#       line9 = mean((mean(direct.est) - truth) * (mean(estimate) - truth)),
#       line5 = mean(cov3),
#       var = mean((direct.est - mean(direct.est))^2),
#       .groups = "drop"
#     )
#   
#   cov_by_grp$n <- NULL
#   cov_by_grp$score <- cov_by_grp$m.se + 2 * cov_by_grp$line9 + 
#     2 * cov_by_grp$line6 - cov_by_grp$var - cov_by_grp$m.bias1
#   cov_by_grp$population <- 1
#   
#   res <- cov_by_grp %>%
#     group_by(model, method, nn) %>%
#     summarise(score_w = sum(score) / sum(population), .groups = "drop")
#   
#   return(res)
# }

cvlong15f_cov <- function(D2, L2, S0, pop = NULL, admin_col) {
  
  tr <- left_join(D2, S0, by = admin_col)
  tr$population <- NULL
  tr$resplit <- NULL
  
  lf <- L2 %>%
    select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
    left_join(tr, by = c(admin_col, "fold", "nn", "method", "model")) %>%
    mutate(
      se = (estimate - direct.est)^2,
      bias1 = truth - direct.est,
      bias2 = truth - estimate,
      sq2 = (truth - direct.est)^2,
      cov3 = (estimate - truth) * (direct.est - truth)
    )
  
  lf <- na.omit(lf)
  
  cov_by_grp <- lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
      line6 = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      m.bias1 = mean(bias1)^2,
      line9 = mean((mean(direct.est) - truth) * (mean(estimate) - truth)),
      line5 = mean(cov3),
      var = mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
    )
  
  cov_by_grp$scores <- cov_by_grp$m.se + 2 * cov_by_grp$line9 +
    2 * cov_by_grp$line6 - cov_by_grp$var - cov_by_grp$m.bias1
  
  if (!is.null(pop)) {
    cov_by_grp <- left_join(cov_by_grp, pop, by = admin_col)
  }
  
  if (!is.null(pop)) {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(scores),
        score_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(scores, w = population, na.rm = TRUE),
          NA_real_
        ),
        score_un = mean(m.se),
        score_un_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(m.se, w = population, na.rm = TRUE),
          NA_real_
        ),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_w, score_un, method)
  } else {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(score),
        score_un = mean(m.se),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_un, method)
  }
  
  return(res)
}


cvlong15f_cov_2f <- function(D3, L3, S0, pop = NULL, admin_col) {
  
  D3$population=NULL
  tr <- left_join(D3, S0, by = admin_col)
  
 lf <- L3 %>%
    select(all_of(admin_col), fold, nn, method, resplit,model, estimate = mean, sd) %>%
    left_join(
      tr[, c(admin_col, "fold", "resplit", "nn", "method", "direct.est", "model","truth")], 
      by = c(admin_col, "fold",  "resplit", "nn", "method", "model")
    )%>%
    mutate(
      se = (estimate - direct.est)^2,
      bias1 = truth - direct.est,
      bias2 = truth - estimate,
      sq2 = (truth - direct.est)^2,
      cov3 = (estimate - truth) * (direct.est - truth)
    )
  
  lf <- na.omit(lf)
  
  cov_by_grp <- lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
      line6 = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      m.bias1 = mean(bias1)^2,
      line9 = mean((mean(direct.est) - truth) * (mean(estimate) - truth)),
      line5 = mean(cov3),
      var = mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
    )
  
  cov_by_grp$scores <- cov_by_grp$m.se + 2 * cov_by_grp$line9 +
    2 * cov_by_grp$line6 - cov_by_grp$var - cov_by_grp$m.bias1
  
  if (!is.null(pop)) {
    cov_by_grp <- left_join(cov_by_grp, pop, by = admin_col)
  }
  
  if (!is.null(pop)) {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(scores),
        score_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(scores, w = population, na.rm = TRUE),
          NA_real_
        ),
        score_un = mean(m.se),
        score_un_w = if_else(
          sum(population, na.rm = TRUE) > 0,
          weighted.mean(m.se, w = population, na.rm = TRUE),
          NA_real_
        ),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_w, score_un, method)
  } else {
    res <- cov_by_grp %>%
      group_by(model, method, nn) %>%
      summarise(
        score = mean(score),
        score_un = mean(m.se),
        .groups = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_un, method)
  }
  
  return(res)
}



cvlong15f_cov_ad1 <- function(D2, L2, S0, admin_col, rotate = FALSE) {
  
  if (rotate == TRUE) {
    L2t <- L2
    L2t$fold <- dplyr::recode(L2$fold, `1` = 2L, `2` = 3L, `3` = 4L, `4` = 5L, `5` = 1L)
    L2 <- L2t
  }
  
  tr <- left_join(D2, S0, by = admin_col)
  tr$population <- NULL
  tr$resplit <- NULL
  
  lf <- L2 %>%
    select(all_of(admin_col), model, fold, nn, method, estimate = mean) %>%
    left_join(tr, by = c(admin_col, "fold", "nn", "method", "model")) %>%
    mutate(
      se = (estimate - direct.est)^2,
      bias1 = truth - direct.est,
      bias2 = truth - estimate,
      sq2 = (truth - direct.est)^2,
      cov3 = (estimate - truth) * (direct.est - truth)
    )
  
  lf <- na.omit(lf)
  
  cov_by_grp <- lf %>%
    group_by(across(all_of(admin_col)), model, method, nn) %>%
    summarise(
      cov = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      var = mean((direct.est - mean(direct.est))^2),
      # line6 = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      # m.se = mean(se),
      m.bias1 = mean(bias1)^2,
      line9 = mean((mean(direct.est) - truth) * (mean(estimate) - truth)),
      line5 = mean(cov3),
      var = mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
    )
  
  cov_by_grp$n <- NULL
  cov_by_grp$error_ci <- cov_by_grp$m.se + 2 * cov_by_grp$cov #- cov_by_grp$var
  cov_by_grp$error_civi <- cov_by_grp$m.se + 2 * cov_by_grp$cov - cov_by_grp$var
  
  cov_by_grp$error_civi_bisq <- cov_by_grp$m.se + 2 * cov_by_grp$cov - cov_by_grp$var  - cov_by_grp$m.bias1
  cov_by_grp$error_civi_bisq_last <- cov_by_grp$m.se + 2 * cov_by_grp$cov - cov_by_grp$var  - cov_by_grp$m.bias1  + 2 * cov_by_grp$line9
  
  
  
  return(cov_by_grp)
}




#' Standard 5-fold CV score at national level
#'
#' @param D20 National direct estimates by fold
#' @param L20 National model predictions by fold
#' @return Data frame with scores by model, method, and nn
cvlong15f0 <- function(D20, L20) {
  
  lf <- L20 %>%
    select(fold, nn, method, model, estimate = mean, sd) %>%
    left_join(
      D20 %>% select(fold, nn, method, direct.est, model), 
      by = c("fold", "nn", "method", "model")
    ) %>%
    mutate(se = (estimate - direct.est)^2)
  
  cov_by_grp <- lf %>%
    group_by(model, method, nn) %>%
    summarise(
      cov = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      m.se = mean(se),
      var = mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
    )
  
  cov_by_grp$error <- cov_by_grp$m.se + 2 * cov_by_grp$cov
  
  res <- cov_by_grp %>%
    mutate(
      score = error,
      score_un = m.se
    ) %>%
    select(model, nn, score, score_un, method)
  
  return(res)
}

# ==============================================================================
# External
# ==============================================================================

#' External validation
#'
#' @param S1 Data frame with external direct estimates
#' @param L1 Data frame with model predictions
#' @param pop Data frame with population weights
#' @param admin_col Character string, name of admin column
#' @return Data frame with scores by model and nn
externall1 <- function(S1, L1, pop, admin_col) {
  tem <- left_join(L1, S1, by = c(admin_col, "nn"))
  tem <- left_join(tem, pop, by = admin_col)
  
  tem$se <- (tem$mean - tem$direct.est)^2
  
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score = mean(se, na.rm = TRUE),
      score_w = if_else(
        sum(population, na.rm = TRUE) > 0,
        weighted.mean(se, w = population, na.rm = TRUE),
        NA_real_
      ),
      method = "External",
      .groups = "drop"
    ) %>%
    dplyr::relocate(model, nn, score, score_w, method)
  
  return(by_model_nn)
}

#' External validation at national level
#'
#' @param S10 Data frame with national direct estimates
#' @param L10 Data frame with national predictions
#' @return Data frame with scores by model and nn
externall0 <- function(S10, L10) {
  tem <- left_join(L10, S10, by = "nn")
  tem$se <- (tem$mean - tem$direct.est)^2
  
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score = mean(se, na.rm = TRUE),
      method = "External",
      .groups = "drop"
    ) %>%
    dplyr::relocate(model, nn, score, method)
  
  return(by_model_nn)
}



#' External validation at subnational level with bias correction
#'
#' @param S1 Data frame with external estimates
#' @param L1 Data frame with model predictions
#' @param S0 Data frame with truth values
#' @return Data frame with bias-corrected scores
externall1_agg <- function(S1, L1, S0) {
  S1$population <- NULL
  tem <- left_join(S1, L1, by = c("nn", "admin1.name")) %>%
    left_join(S0, by = c("admin1.name"))
  
  tem$tse <- (tem$mean - tem$truth)^2
  tem$var <- tem$direct.se^2
  tem$se <- (tem$mean - tem$direct.est)^2
  tem$bias1 <- (tem$truth - tem$direct.est)
  tem$bias2 <- (tem$truth - tem$mean)
  
  # Bias-corrected estimate
  tem$est <- tem$se - tem$bias1^2 + 2 * tem$bias2 * tem$bias1
  
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se  = mean(est, na.rm = TRUE),
      wmean_se = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(est, population, na.rm = TRUE)
      else NA_real_,
      .groups = "drop"
    )
  
  return(by_model_nn)
}

# ==============================================================================
# LOAO - Using same-data direct estimates
# ==============================================================================

LOAO1 <- function(O1, D1, pop, method = "LOAO") {
  tem <- O1 %>%
    select(admin1.name, nn, model, mean) %>%
    left_join(
      D1 %>% select(admin1.name, nn, direct.est),
      by = c("admin1.name", "nn"),
      keep = FALSE
    ) %>%
    mutate(se = (mean - direct.est)^2)
  
  tem <- left_join(tem, pop, by = c("admin1.name"))
  
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score  = mean(se, na.rm = TRUE),
      score_w = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(se, population, na.rm = TRUE)
      else NA_real_,
      method = method,
      .groups = "drop"
    ) %>%
    dplyr::relocate(model, nn, score, score_w, method)
  
  return(by_model_nn)
}






# ==============================================================================
# DOUBLE DIP / LOAO - Using same-data direct estimates
# ==============================================================================

#' Compute double-dip scores for a single model
#'
#' Joins model estimates from \code{L1} with direct estimates from \code{D1},
#' computes squared errors, and returns unweighted and population-weighted mean
#' scores aggregated by model and \code{nn}.
#'
#' @param D1 A data frame of direct estimates containing at least
#'   \code{admin_col}, \code{nn}, and \code{direct.est}.
#' @param L1 A data frame of model estimates containing at least
#'   \code{admin_col}, \code{nn}, \code{model}, and \code{mean}.
#' @param pop A data frame with population weights, joined on \code{admin_col}.
#'   Must contain a \code{population} column.
#' @param method A single string label for the method, written into the output
#'   \code{method} column. Defaults to \code{"Double dip"}.
#' @param admin_col A single string giving the name of the area identifier
#'   column. Defaults to \code{"admin1.name"}.
#'
#' @return A data frame with one row per (model, nn) combination and columns
#'   \code{model}, \code{nn}, \code{score}, \code{score_w}, and \code{method}.
#'
#' @importFrom dplyr select left_join mutate group_by summaries relocate
#' @importFrom stats weighted.mean
doubledip1 <- function(D1, L1, pop, method = "Double dip", admin_col) {
  tem <- L1 %>%
    select(all_of(admin_col), nn, model, mean) %>%
    left_join(
      D1 %>% select(all_of(admin_col), nn, direct.est),
      by = c(admin_col, "nn"),
      keep = FALSE
    ) %>%
    mutate(se = (mean - direct.est)^2)
  
  
  tem %>%
    group_by(model, nn) %>%
    summarise(
      score   = mean(se, na.rm = TRUE),
      # score_w = if (sum(population, na.rm = TRUE) > 0)
      #   weighted.mean(se, population, na.rm = TRUE)
      # else NA_real_,
      method  = method,
      .groups = "drop"
    ) %>%
    relocate(model, nn, score,  method)
}
#' Double dip validation at subnational level with bias correction
#'
#' @param D1 Data frame with direct estimates
#' @param L1 Data frame with model predictions
#' @param S0 Data frame with truth values
#' @return Data frame with bias-corrected scores
doubledip1_agg <- function(D1, L1, S0) {
  D1$model <- NULL
  tem <- left_join(D1, L1, by = c("nn", "admin1.name", "fold")) %>%
    left_join(S0, by = c("admin1.name"))
  
  tem$tse <- (tem$mean - tem$truth)^2
  tem$var <- tem$direct.se^2
  tem$se <- (tem$mean - tem$direct.est)^2
  tem$bias1 <- (tem$truth - tem$direct.est)
  tem$bias2 <- (tem$truth - tem$mean)
  
  # Bias-corrected estimate
  tem$est <- tem$se - tem$bias1^2 + 2 * tem$bias2 * tem$bias1
  
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se  = mean(est, na.rm = TRUE),
      wmean_se = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(est, population, na.rm = TRUE)
      else NA_real_,
      .groups = "drop"
    )
  
  return(by_model_nn)
}

#' Double dip validation at national level
#'
#' @param D10 Data frame with national direct estimates
#' @param L10 Data frame with national predictions
#' @param method Character string for method name (default "Double dip")
#' @return Data frame with scores by model and nn
doubledip0 <- function(D10, L10, method = "Double dip") {
  tem <- L10 %>%
    select(nn, model, mean) %>%
    left_join(
      D10 %>% select(nn, direct.est),
      by = "nn",
      keep = FALSE
    ) %>%
    mutate(se = (mean - direct.est)^2)
  
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score  = mean(se, na.rm = TRUE),
      method = method,
      .groups = "drop"
    ) %>%
    dplyr::relocate(model, nn, score, method)
  
  return(by_model_nn)
}




# ---
# 
# ## 2. Get threshold
# ---

#' Helper: Get long format data for Theorem 2
#'
#' @param D22 Direct estimates
#' @param L22 Model predictions
#' @return Long format data frame
get_lf <- function(D22, L22, S0, admin_col) {
  tr <- left_join(D22, S0, by = admin_col)
  tr$population <- NULL
  tr$resplit     <- NULL
  
  L22 %>%
    select(all_of(admin_col), fold, nn, model, method, estimate = mean, sd) %>%
    left_join(tr, by = c(admin_col, "fold", "nn", "method", "model")) %>%
    mutate(
      se  = (estimate - direct.est)^2,
      bii = truth - direct.est,
      dii = truth - estimate,
      sq2 = (truth - direct.est)^2,
      sd=sd
    )
}



get_lf_2f <- function(D33, L33, S0, admin_col) {
  tr <- left_join(D33, S0, by = admin_col)
  tr$population <- NULL

  L33 %>%
    select(all_of(admin_col), fold, nn, model, method, estimate = mean, sd,resplit) %>%
    left_join(tr, by = c(admin_col, "fold", "nn", "method", "model","resplit")) %>%
    mutate(
      se  = (estimate - direct.est)^2,
      bii = truth - direct.est,
      dii = truth - estimate,
      sq2 = (truth - direct.est)^2,
      sd=sd
    )
}



get_lf_1 <- function(D11, L11, S0, admin_col) {
  tr <- left_join(D11, S0, by = admin_col)
  tr$population <- NULL
  tr$resplit     <- NULL
  
  L11 %>%
    select(all_of(admin_col),  nn, sd=sd, estimate = mean) %>%
    left_join(tr, by = c(admin_col, "nn")) %>%
    mutate(
      sd=sd,
      se  = (estimate - direct.est)^2,
      bii = truth - direct.est,
      dii = truth - estimate,
      sq2 = (truth - direct.est)^2
    )
}



get_lf_R <- function(D22, L22, S0, admin_col) {
  # Join D22 with S0 to get truth, drop population (keep resplit this time)
  tr <- dplyr::left_join(D22, S0, by = admin_col)
  tr$population <- NULL
  
  L22 %>%
    dplyr::select(all_of(admin_col), fold, nn, model, method, resplit,
                  estimate = mean) %>%
    dplyr::left_join(
      tr %>% dplyr::select(all_of(admin_col), fold, nn, model, method, resplit,
                           direct.est, direct.se, truth),
      by = c(admin_col, "fold", "nn", "model", "method", "resplit")
    ) %>%
    dplyr::mutate(
      se  = (estimate - direct.est)^2,
      bii = truth - direct.est,
      dii = truth - estimate,
      sq2 = (truth - direct.est)^2
    )
}#' Helper: Get covariance by group for Theorem 2
#'
#' @param lf Long format data from get_lf
#' @return Aggregated data by area
get_cov_by_grp <- function(lf, admin_col) {
  lf %>%
    group_by(across(all_of(c(admin_col, "model", "method", "nn")))) %>%
    summarise(
      n      = n(),
      m.se   = mean(se),
      vi     = mean((direct.est - mean(direct.est))^2),
      ci     = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      line9  = mean((mean(direct.est) - truth) * (mean(estimate) - truth)),
      line3  = mean(sq2),
      line5  = mean(bii * dii),
      var    = mean((direct.est - mean(direct.est))^2),
      bi.sq  = mean(bii)^2,
      bidi   = mean(bii) * mean(dii),
      tar.se = mean(dii^2),
      bi=mean(bii),
      di=mean(dii),
      .groups = "drop"
    )
}


#' Aggregate fold-level MSE differences between two models
#'
#' Inner-joins two fold-level frames on area, fold, nn, and method, computes
#' per-fold differences in estimates and squared errors, then aggregates to the
#' (area, method, nn) level, returning several bias-variance cross-product
#' summaries.
#'
#' @param lf_M1 A data frame as returned by \code{\link{get_lf}} for model 1.
#'   Must contain \code{admin_col}, \code{fold}, \code{nn}, \code{method},
#'   \code{di}, \code{se}, \code{estimate}, \code{bi}, \code{direct.est}, and
#'   \code{direct.se}.
#' @param lf_M2 A data frame as returned by \code{\link{get_lf}} for model 2,
#'   with the same columns as \code{lf_M1}.
#' @param admin_col A single string giving the name of the area identifier
#'   column. Defaults to \code{"admin1.name"}.
#'
#' @return A data frame aggregated to (area, method, nn) level with columns
#'   including \code{bhat}, \code{di_diff_hat}, \code{Ei}, \code{m.se.diff},
#'   \code{line5_diff_hat}, \code{line6_diff_hat}, \code{line9_diff_hat},
#'   \code{estdiff}, and several bound terms (\code{bd}, \code{bd1}–\code{bd4}).
#'
#' @importFrom dplyr inner_join mutate group_by across all_of summarise

get_bd5 <- function(lf_M1, lf_M2, admin_col) {
  join_keys <- c(admin_col, "fold", "nn", "method")
  
  diff <- lf_M1 %>%
    inner_join(lf_M2, by = join_keys, suffix = c("_M1", "_M2")) %>%
    mutate(
      # di_diff    = di_M1    - di_M2,
      se_diff    = se_M1    - se_M2,
      est_diff   = estimate_M1 - estimate_M2,
      bii         = bii_M1,
      estimate   = estimate_M1,
      direct.est = direct.est_M1,
      direct.se  = direct.se_M1,
      totalpost=  se_M1^2+se_M2^2
    )
  
  # Pre-compute mean_bii at fold level, then join back
  mean_bii_by_fold <- diff %>%
    group_by(fold) %>%
    summarise(mean_bii = mean(bii, na.rm = TRUE), .groups = "drop")
  
  
  diff %>%
    left_join(mean_bii_by_fold, by = "fold") %>%
    group_by(across(all_of(c(admin_col, "method", "nn")))) %>%
    summarise(
      bd5est_term2= mean(est_diff^2),
      bd5est_term1= var(direct.est),
      bd5est_term12= mean(direct.se^2),
      bd             =  var(direct.est) *var(est_diff),
      bd51          = var(direct.est)*mean(est_diff^2),
      bd52          = mean(direct.se^2)*mean(est_diff^2),

      .groups = "drop"
    )
}





#' Compute the difference in a single column between two data frames
#'
#' Left-joins \code{dt1} and \code{dt2} on \code{key} and returns the
#' row-wise difference \code{dt1[[diffby]] - dt2[[diffby]]}.
#'
#' @param dt1 A data frame containing \code{key} and \code{diffby} columns.
#' @param dt2 A data frame containing \code{key} and \code{diffby} columns.
#' @param key A character vector of one or more column names used as the join
#'   key.
#' @param diffby A single string naming the column whose values are to be
#'   subtracted.
#' @param diffname A single string giving the name of the resulting difference
#'   column. Defaults to \code{"diff"}.
#'
#' @return A data frame with the \code{key} columns, the two source columns
#'   (\code{dt1_target}, \code{dt2_target}), and the new \code{diffname}
#'   column.
#'
#' @importFrom dplyr left_join select all_of
get_any_diff <- function(dt1, dt2, key, diffby, diffname = "diff") {
  stopifnot(is.data.frame(dt1), is.data.frame(dt2))
  if (!is.character(key)      || length(key) == 0)      stop("`key` must be a non-empty character vector.")
  if (!is.character(diffby)   || length(diffby) != 1)   stop("`diffby` must be a single column name (character).")
  if (!is.character(diffname) || length(diffname) != 1) stop("`diffname` must be a single string.")
  
  miss1 <- setdiff(c(key, diffby), names(dt1))
  miss2 <- setdiff(c(key, diffby), names(dt2))
  if (length(miss1)) stop("dt1 is missing: ", paste(miss1, collapse = ", "))
  if (length(miss2)) stop("dt2 is missing: ", paste(miss2, collapse = ", "))
  
  joint <- left_join(
    select(dt1, all_of(key), dt1_target = all_of(diffby)),
    select(dt2, all_of(key), dt2_target = all_of(diffby)),
    by = key
  )
  
  joint[[diffname]] <- joint$dt1_target - joint$dt2_target
  joint
}




#' Compare MSE-decomposition lines across two models
#'
#' Joins the group-level summaries from two models
#' (produced by \code{\link{get_cov_by_grp}}) and the fold-level difference
#' aggregates (produced by \code{\link{get_diff_theo21}}), then returns
#' per-area differences in \code{line5}, \code{ci} (line 6), \code{line9},
#' and mean squared error.
#'
#' @param cov_by_grp_M1 A data frame as returned by
#'   \code{\link{get_cov_by_grp}} for model 1.
#' @param cov_by_grp_M2 A data frame as returned by
#'   \code{\link{get_cov_by_grp}} for model 2.
#' @param diff A data frame as returned by \code{\link{get_diff_theo21}},
#'   used to append fold-level difference summaries.
#' @param admin_col A single string giving the name of the area identifier
#'   column. Defaults to \code{"admin1.name"}.s
#'
#' @return A data frame keyed by (\code{admin_col}, \code{method}, \code{nn})
#'   with difference columns \code{diff5}, \code{diff6}, \code{diff9},
#'   \code{diffmse}, \code{diffmse2}, and all columns from \code{diff}.
#'
#' @importFrom dplyr select inner_join left_join mutate all_of
get_line_diffs <- function(cov_by_grp_M1, cov_by_grp_M2, diff,
                           admin_col) {
  keys  <- c(admin_col, "model", "method", "nn")
  keys2 <- c(admin_col, "method", "nn")
  
  line_diffs <- cov_by_grp_M1 %>%
    select(all_of(keys),
           line5_M1 = line5,
           ci_M1    = ci,
           line9_M1 = line9,
           m.se_M1  = m.se,
           tar.mse_m1=tar.se,
           di_M1=di,
           bi=bi
           ) %>%
    inner_join(
      cov_by_grp_M2 %>%
        select(all_of(keys2),
               line5_M2 = line5,
               ci_M2    = ci,
               line9_M2 = line9,
               m.se_M2  = m.se,
               tar.mse_m2=tar.se,
               di_M2=di),
      by = keys2
    ) %>%
    mutate(
      diff5    = line5_M1 - line5_M2,
      diff6    = ci_M1    - ci_M2,
      diff9    = line9_M1 - line9_M2,
      diffmse  = m.se_M1  - m.se_M2,
      diffmse2 = (m.se_M1 + 2 * ci_M1) - (m.se_M2 + 2 * ci_M2),
      diffTar.se=tar.mse_m1-tar.mse_m2,
      # EI=cov(bi, di_M1-di_M2)
      Ebi_didiff             = mean(bi * (di_M1-di_M2)),
      covbi_didiff             =  mean((bi - mean(bi)) * ((di_M1-di_M2) - mean(di_M1-di_M2)))
    ) %>%
    select(all_of(keys2), diff5, diff6, diff9, diffmse, diffmse2,diffTar.se,Ebi_didiff,covbi_didiff)
  
  left_join(line_diffs, diff, by = keys2)
}


get_line_diffs_full <- function(cov_by_grp_M1, cov_by_grp_M2, diff,
                           admin_col) {
  keys  <- c(admin_col, "model", "method", "nn")
  keys2 <- c(admin_col, "method", "nn")
  keys3<- c(admin_col, "nn")
  
  line_diffs <- cov_by_grp_M1 %>%
    select(all_of(keys),
           line5_M1 = line5,
           ci_M1    = ci,
           line9_M1 = line9,
           m.se_M1  = m.se,
           tar.mse_m1=tar.se,
           di_M1=di,
           bi=bi
    ) %>%
    inner_join(
      cov_by_grp_M2 %>%
        select(all_of(keys2),
               line5_M2 = line5,
               ci_M2    = ci,
               line9_M2 = line9,
               m.se_M2  = m.se,
               tar.mse_m2=tar.se,
               di_M2=di),
      by = keys2
    ) %>%
    mutate(
      diff5    = line5_M1 - line5_M2,
      diff6    = ci_M1    - ci_M2,
      diff9    = line9_M1 - line9_M2,
      diffmse  = m.se_M1  - m.se_M2,
      diffmse2 = (m.se_M1 + 2 * ci_M1) - (m.se_M2 + 2 * ci_M2),
      diffTar.se=tar.mse_m1-tar.mse_m2,
      # EI=cov(bi, di_M1-di_M2)
      Ebi_didiff             = mean(bi * (di_M1-di_M2)),
      covbi_didiff             =  mean((bi - mean(bi)) * ((di_M1-di_M2) - mean(di_M1-di_M2)))
    ) %>%
    select(all_of(keys2), diff5, diff6, diff9, diffmse, diffmse2,diffTar.se,Ebi_didiff,covbi_didiff)
  
  left_join(line_diffs, diff, by = keys3)
}













#' Per-area bound for pairwise comparison (5-fold CV).
#' Returns one row per (admin_col, method, nn) with half-width \code{final = 2*sqrt(bd_col)}.
#' Use with \code{make_pairwise_plots_from_oracle_2m_by_area(..., bd = get_bd_pair_by_area(...))}.


#old get_bd_1



get_bd_9 <- function(D1,long_var,long_V1, long_V2, admin_col) {
  join_keys <- c(admin_col,  "nn")
  
  diff <- D1[, c(admin_col,  "nn","direct.se")] %>%
    inner_join(
      long_V1 %>% rename(v_M1 = V2) %>% select(all_of(c(join_keys, "v_M1"))),
      by = join_keys
    ) %>%
    inner_join(
      long_V2 %>% rename(v_M2 = V2) %>% select(all_of(c(join_keys, "v_M2"))),
      by = join_keys    )%>% 
    mutate(
      direct.se  = direct.se,
      totalpost=  v_M1+v_M2
    ) 
  diff %>%
    inner_join(long_var, by = join_keys) %>%
    group_by(across(all_of(c(admin_col,  "nn")))) %>%
    summarise(
      term1= direct.se^2,
      term2= colvar,
      bd_totalpost   =   term1*term2,
      term22= totalpost*2,
      bd_vardiff   =   term1*term22,
      .groups = "drop"
    )
}






#' @param lf_M1 from full data
#' @param lf_M2 from full data
#' @param long_var_df from fold data 



#' @param lf_M1 from fold data
#' @param lf_M2 from fold data
#' @param lf_M11 from full data 


#' @param lf_M1 from fold data
#' @param lf_M2 from fold data
#' @param lf_M11 from full data 






#' @param lf_M1 from fold data
#' @param lf_M2 from fold data
#' @param lf_M11 from full data 





#' Per-area bd9 bound (complex): uses long_var, long_V1, long_V2 (e.g. from full data D1/L1).
#' D1, L1 are for API compatibility; long_var, long_V1, long_V2 are passed in.



####### making  area level scatter plot for bd9 


#' Plot CV difference vs half data Oracle difference
#'
#' @param out           Output from get_line_diffs_full()
#' @param oracle_long   Long-format oracle data (e.g. oracle_longhad1)
#' @param models        Character vector of length 2: c(model1, model2), plots model1 - model2
#' @param cv_method     Method to filter in out (default "cluster")
#' @param y_col         Y-axis column from out: "diffmse2" or "diffmse"
#' @param eb_col        Error bar column from out: "bd_totalpost" or "bd_vardiff"
#' @param admin_col     Admin column name (default "admin1.name")
#' @param nrow          Number of rows in facet_wrap




#' Plot CV difference vs half data Oracle difference
#'
#' @param out           Output from get_line_diffs_full()
#' @param oracle_long   Long-format oracle data (e.g. oracle1ad1)
#' @param models        Character vector of length 2: c(model1, model2), plots model1 - model2
#' @param cv_method     Method to filter in out (default "cluster")
#' @param y_col         Y-axis column from out: "diffmse2" or "diffmse"
#' @param eb_col        Error bar column from out: "bd_totalpost" or "bd_vardiff"
#' @param admin_col     Admin column name (default "admin1.name")
#' @param nrow          Number of rows in facet_wrap

get_bd_pair_59 <- function(D1, L1, D2, L2, S0,
                           long_var, long_V1, long_V2,
                           model_a   = models[1], model_b = models[2],
                           admin_col = "admin1.name",
                           bd_col    = c("bd51", "bd52", "bd_totalpost", "bd_vardiff"),
                           pair_label = NULL,
                           aggregate  = FALSE) {
  bd_col <- match.arg(bd_col)
  
  # --- Stage 1: unit-level lf ---
  lf_M11 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_a, ],
                     S0  = S0, admin_col = admin_col)
  lf_M21 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_b, ],
                     S0  = S0, admin_col = admin_col)
  
  # --- Stage 2: area-level lf ---
  lf_a <- get_lf(D22 = D2[D2$model == model_a, ],
                 L22 = L2[L2$model == model_a, ],
                 S0  = S0, admin_col = admin_col)
  lf_b <- get_lf(D22 = D2[D2$model == model_b, ],
                 L22 = L2[L2$model == model_b, ],
                 S0  = S0, admin_col = admin_col)
  
  # --- Stage 3: covariance by group ---
  cov_a <- get_cov_by_grp(lf_a, admin_col = admin_col)
  cov_b <- get_cov_by_grp(lf_b, admin_col = admin_col)
  
  # --- Stage 4: diff + output ---
  if (bd_col %in% c("bd51", "bd52")) {
    
    diff <- get_bd5(lf_a, lf_b, admin_col = admin_col)
    
    base <- get_line_diffs(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff       = pair_label,
          final      = 2 * mean(sqrt(.data[[bd_col]])),
          diff.unadj = mean(diffmse),
          .groups    = "drop"
        )
    } else {
      base %>%
        dplyr::mutate(
          diff       = pair_label,
          final      = 2 * sqrt(.data[[bd_col]]),
          diff.unadj = diffmse
        ) %>%
        # bd5est_term2= var(est_diff^2),  # bd5est_term1= var(direct.est),    # bd5est_term12= mean(direct.se^2), #term1= direct.se^2,  term2= colvar,  term22= totalpost,
        dplyr::select(dplyr::all_of(admin_col), method, nn, diff, final, diff.unadj,bd5est_term1, bd5est_term12,bd5est_term2)
    }
    
  } else {
    
    diff <- get_bd_9(D1, long_var, long_V1, long_V2, admin_col = admin_col)
    base <- get_line_diffs_full(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff     = pair_label,
          final    = 2 * mean(sqrt(.data[[bd_col]])),
          diff.adj = mean(diffmse2),
          # diff.adj.w = XX,
          # final.w = XX,
          
          .groups  = "drop"
        )
    } else {
      base %>%
        dplyr::mutate(
          diff     = pair_label,
          final    = 2 * sqrt(.data[[bd_col]]),
          diff.adj = diffmse2
        ) %>% #term1= direct.se^2,  term2= colvar,  term22= totalpost,
        dplyr::select(dplyr::all_of(admin_col), method, nn, diff, final, diff.adj,term1,term2,term22)
    }
  }
}


get_bd_pair_59 <- function(D1, L1, D2, L2, S0,
                           long_var, long_V1, long_V2,
                           model_a   = models[1], model_b = models[2],
                           admin_col = "admin1.name",
                           bd_col    = c("bd51", "bd52", "bd_totalpost", "bd_vardiff"),
                           pair_label = NULL,
                           aggregate  = FALSE) {
  bd_col <- match.arg(bd_col)
  
  # population weights
  pop_w <- S0 %>%
    dplyr::select(dplyr::all_of(admin_col), population) %>%
    dplyr::distinct()
  
  # --- Stage 1: unit-level lf ---
  lf_M11 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_a, ],
                     S0  = S0, admin_col = admin_col)
  lf_M21 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_b, ],
                     S0  = S0, admin_col = admin_col)
  
  # --- Stage 2: area-level lf ---
  lf_a <- get_lf(D22 = D2[D2$model == model_a, ],
                 L22 = L2[L2$model == model_a, ],
                 S0  = S0, admin_col = admin_col)
  lf_b <- get_lf(D22 = D2[D2$model == model_b, ],
                 L22 = L2[L2$model == model_b, ],
                 S0  = S0, admin_col = admin_col)
  
  # --- Stage 3: covariance by group ---
  cov_a <- get_cov_by_grp(lf_a, admin_col = admin_col)
  cov_b <- get_cov_by_grp(lf_b, admin_col = admin_col)
  
  # --- Stage 4: diff + output ---
  if (bd_col %in% c("bd51", "bd52")) {
    
    diff <- get_bd5(lf_a, lf_b, admin_col = admin_col)
    base <- get_line_diffs(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff         = pair_label,
          final        = 2 * mean(sqrt(.data[[bd_col]]), na.rm = TRUE),
          final.w      = 2 * weighted.mean(sqrt(.data[[bd_col]]), w = population, na.rm = TRUE),
          diff.unadj   = mean(diffmse, na.rm = TRUE),
          diff.unadj.w = weighted.mean(diffmse, w = population, na.rm = TRUE),
          .groups      = "drop"
        )
    } else {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%
        dplyr::mutate(
          diff       = pair_label,
          final      = 2 * sqrt(.data[[bd_col]]),
          diff.unadj = diffmse
        ) %>%
        dplyr::select(
          dplyr::all_of(admin_col), method, nn, population,
          diff, final, diff.unadj,
          bd5est_term1, bd5est_term12, bd5est_term2
        )
    }
    
  } else {
    
    diff <- get_bd_9(D1, long_var, long_V1, long_V2, admin_col = admin_col)
    base <- get_line_diffs_full(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff       = pair_label,
          final      = 2 * mean(sqrt(.data[[bd_col]]), na.rm = TRUE),
          final.w    = 2 * weighted.mean(sqrt(.data[[bd_col]]), w = population, na.rm = TRUE),
          diff.adj   = mean(diffmse2, na.rm = TRUE),
          diff.adj.w = weighted.mean(diffmse2, w = population, na.rm = TRUE),
          .groups    = "drop"
        )
    } else {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%
        dplyr::mutate(
          diff     = pair_label,
          final    = 2 * sqrt(.data[[bd_col]]),
          diff.adj = diffmse2
        ) %>%
        dplyr::select(
          dplyr::all_of(admin_col), method, nn, population,
          diff, final, diff.adj, term1, term2, term22
        )
    }
  }
}





get_bd_pair_59_2f <- function(D1, L1, D3, L3, S0,
                           long_var, long_V1, long_V2,
                           model_a   = models[1], model_b = models[2],
                           admin_col = "admin1.name",
                           bd_col    = c("bd51", "bd52", "bd_totalpost", "bd_vardiff"),
                           pair_label = NULL,
                           aggregate  = FALSE) {
  bd_col <- match.arg(bd_col)
  
  # --- Stage 1: unit-level lf ---
  lf_M11 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_a, ],
                     S0  = S0, admin_col = admin_col)
  lf_M21 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_b, ],
                     S0  = S0, admin_col = admin_col)
  
  # --- Stage 2: area-level lf ---
  lf_a <- get_lf_2f(D33 = D3[D3$model == model_a, ],
                 L33 = L3[L3$model == model_a, ],
                 S0  = S0, admin_col = admin_col)
  lf_b <- get_lf_2f(D33 = D3[D3$model == model_b, ],
                 L33 = L3[L3$model == model_b, ],
                 S0  = S0, admin_col = admin_col)
  
  # --- Stage 3: covariance by group ---
  cov_a <- get_cov_by_grp(lf_a, admin_col = admin_col)
  cov_b <- get_cov_by_grp(lf_b, admin_col = admin_col)
  
  # --- Stage 4: diff + output ---
  if (bd_col %in% c("bd51", "bd52")) {
    
    diff <- get_bd5(lf_a, lf_b, admin_col = admin_col)
    
    base <- get_line_diffs(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff       = pair_label,
          final      = 2 * mean(sqrt(.data[[bd_col]])),
          diff.unadj = mean(diffmse),
          .groups    = "drop"
        )
    } else {
      base %>%
        dplyr::mutate(
          diff       = pair_label,
          final      = 2 * sqrt(.data[[bd_col]]),
          diff.unadj = diffmse
        ) %>%
        # bd5est_term2= var(est_diff^2),  # bd5est_term1= var(direct.est),    # bd5est_term12= mean(direct.se^2), #term1= direct.se^2,  term2= colvar,  term22= totalpost,
        dplyr::select(dplyr::all_of(admin_col), method, nn, diff, final, diff.unadj,bd5est_term1, bd5est_term12,bd5est_term2)
    }
    
  } else {
    
    diff <- get_bd_9(D1, long_var, long_V1, long_V2, admin_col = admin_col)
    base <- get_line_diffs_full(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff     = pair_label,
          final    = 2 * mean(sqrt(.data[[bd_col]])),
          diff.adj = mean(diffmse2),
          .groups  = "drop"
        )
    } else {
      base %>%
        dplyr::mutate(
          diff     = pair_label,
          final    = 2 * sqrt(.data[[bd_col]]),
          diff.adj = diffmse2
        ) %>% #term1= direct.se^2,  term2= colvar,  term22= totalpost,
        dplyr::select(dplyr::all_of(admin_col), method, nn, diff, final, diff.adj,term1,term2,term22)
    }
  }
}


get_bd_pair_59_2f <- function(D1, L1, D3, L3, S0,
                              long_var, long_V1, long_V2,
                              model_a   = models[1], model_b = models[2],
                              admin_col = "admin1.name",
                              bd_col    = c("bd51", "bd52", "bd_totalpost", "bd_vardiff"),
                              pair_label = NULL,
                              aggregate  = FALSE) {
  bd_col <- match.arg(bd_col)
  
  # population weights  ← ADD THIS
  pop_w <- S0 %>%
    dplyr::select(dplyr::all_of(admin_col), population) %>%
    dplyr::distinct()
  
  # --- Stage 1: unit-level lf ---
  lf_M11 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_a, ],
                     S0  = S0, admin_col = admin_col)
  lf_M21 <- get_lf_1(D11 = D1,
                     L11 = L1[L1$model == model_b, ],
                     S0  = S0, admin_col = admin_col)
  
  # --- Stage 2: area-level lf ---
  lf_a <- get_lf_2f(D33 = D3[D3$model == model_a, ],
                    L33 = L3[L3$model == model_a, ],
                    S0  = S0, admin_col = admin_col)
  lf_b <- get_lf_2f(D33 = D3[D3$model == model_b, ],
                    L33 = L3[L3$model == model_b, ],
                    S0  = S0, admin_col = admin_col)
  
  # --- Stage 3: covariance by group ---
  cov_a <- get_cov_by_grp(lf_a, admin_col = admin_col)
  cov_b <- get_cov_by_grp(lf_b, admin_col = admin_col)
  
  # --- Stage 4: diff + output ---
  if (bd_col %in% c("bd51", "bd52")) {
    
    diff <- get_bd5(lf_a, lf_b, admin_col = admin_col)
    base <- get_line_diffs(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%          # ← ADD
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff         = pair_label,
          final        = 2 * mean(sqrt(.data[[bd_col]]), na.rm = TRUE),
          final.w      = 2 * weighted.mean(sqrt(.data[[bd_col]]), w = population, na.rm = TRUE),  # ← ADD
          diff.unadj   = mean(diffmse, na.rm = TRUE),
          diff.unadj.w = weighted.mean(diffmse, w = population, na.rm = TRUE),                    # ← ADD
          .groups      = "drop"
        )
    } else {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%          # ← ADD
        dplyr::mutate(
          diff       = pair_label,
          final      = 2 * sqrt(.data[[bd_col]]),
          diff.unadj = diffmse
        ) %>%
        dplyr::select(
          dplyr::all_of(admin_col), method, nn, population,  # ← ADD population
          diff, final, diff.unadj,
          bd5est_term1, bd5est_term12, bd5est_term2
        )
    }
    
  } else {
    
    diff <- get_bd_9(D1, long_var, long_V1, long_V2, admin_col = admin_col)
    base <- get_line_diffs_full(cov_a, cov_b, diff, admin_col = admin_col)
    
    if (aggregate) {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%          # ← ADD
        dplyr::group_by(method, nn) %>%
        dplyr::summarise(
          diff       = pair_label,
          final      = 2 * mean(sqrt(.data[[bd_col]]), na.rm = TRUE),
          final.w    = 2 * weighted.mean(sqrt(.data[[bd_col]]), w = population, na.rm = TRUE),  # ← ADD
          diff.adj   = mean(diffmse2, na.rm = TRUE),
          diff.adj.w = weighted.mean(diffmse2, w = population, na.rm = TRUE),                   # ← ADD
          .groups    = "drop"
        )
    } else {
      base %>%
        dplyr::left_join(pop_w, by = admin_col) %>%          # ← ADD
        dplyr::mutate(
          diff     = pair_label,
          final    = 2 * sqrt(.data[[bd_col]]),
          diff.adj = diffmse2
        ) %>%
        dplyr::select(
          dplyr::all_of(admin_col), method, nn, population,  # ← ADD population
          diff, final, diff.adj, term1, term2, term22
        )
    }
  }
}

# ── Shared helper: compute theoretical decomposition terms ──────────────────
# Returns a data.frame with one row per area.
# `cv_method` is "cluster" or "household".
compute_results_more <- function(lf_M1, lf_M2, areas, cv_method) {
  
  
  
  purrr::map_dfr(areas, function(area) {
    m1 <- cov_by_grp_M1[cov_by_grp_M1[[admin_col]] == area &
                          cov_by_grp_M1$method == cv_method, ]
    m2 <- cov_by_grp_M2[cov_by_grp_M2[[admin_col]] == area &
                          cov_by_grp_M2$method == cv_method, ]
    
    joined <- inner_join(
      m1 %>% select(nn, bi, di, tar.se, m.se, ci),
      m2 %>% select(nn, di, tar.se, m.se, ci),
      by = "nn", suffix = c("_Ma", "_Mb")
    )
    if (nrow(joined) < 2) return(NULL)
    
    bi      <- joined$bi
    di_diff <- joined$di_Ma - joined$di_Mb
    
    tibble(
      !!admin_col    := area,
      est_ei         = mean((joined$m.se_Ma + 2 * joined$ci_Ma) -
                              (joined$m.se_Mb + 2 * joined$ci_Mb)) -
        mean(joined$tar.se_Ma - joined$tar.se_Mb),
      theo_ei        = -2 * cov(bi, di_diff),
      theo_EI        = -2 * mean(bi * di_diff),
      bd_theo        = 2 * sqrt(var(bi) * var(di_diff)),
      theo_term1     = var(bi),
      theo_term2     = var(di_diff),
      bd5theo_term1  = var(bi),
      bd5theo_term2  = mean(di_diff^2),
      mean_bi        = mean(bi),
      n_rep          = nrow(joined)
    )
  })
}

# ── Shared helper: compute bd5 theoretical terms (for bd3 / bd4) ─────────────

# ── Shared helper: side-by-side Term1 / Term2 decomposition boxplots ─────────

