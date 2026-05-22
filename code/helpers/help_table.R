# ==============================================================================
# build_decomp()
#
# Builds the per-area decomposition data for ONE model, returning one row per
# (area x method x nn).  This is the input expected by summarise_decomp_area()
# and print_decomp_pair() in decomp_tables.R.
#
# Decomposition identity (Theorem 1 / Eq.17):
#   score_un  = E[(hat_theta^M_A - hat_theta^w_B)^2]   naive CV
#   score     = score_un + 2*ci - vi                    adjusted score
#   ci        = cov(model estimate, direct est | folds)
#   vi        = var(direct est | folds)
#   remainder = line9 + bi.sq - bidi                    non-estimable bias terms
#   oracle    = (full-data model estimate - truth)^2
#   half_orac = mean over folds of (fold estimate - truth)^2
#
# Depends on helper_score.R: get_lf(), get_cov_by_grp()
# ==============================================================================


#' Build area-level decomposition for one model
#'
#' @param mod       Model name string, e.g. "M2"
#' @param D2        Direct estimates by fold
#' @param L2        CV model predictions by fold
#' @param L1        Full-data model predictions
#' @param S0        Truth data frame with admin_col and "truth" column
#' @param admin_col Name of area identifier column (default "admin1.name")
#'
#' @return Data frame with one row per (area x method x nn), columns:
#'   admin_col, model, method, nn,
#'   oracle, half_orac, score_un, score, ci, vi, remainder
build_decomp <- function(mod, D2, L2, L1, S0, admin_col = "admin1.name") {
  
  # --- Step 1: fold-level covariance decomposition via helper_score.R ---
  lf  <- get_lf(
    D22       = D2[D2$model == mod, ],
    L22       = L2[L2$model == mod, ],
    S0        = S0,
    admin_col = admin_col
  )
  cov <- get_cov_by_grp(lf, admin_col = admin_col)
  
  # --- Step 2: derived score components ---
  decomp <- cov %>%
    dplyr::mutate(
      score_un = m.se,
      score     = m.se + 2 * ci - vi,   # Eq.17
      ci=   ci ,
      bidi = bidi,
      bi.sq= bi.sq,
      remainder = -bi.sq +2 * bidi,
    ) %>%
    dplyr::select(all_of(c(admin_col, "model", "method", "nn")),
                  score_un, score, ci, vi, bidi,bi.sq, remainder)
  
  # --- Step 3: half-data oracle per (area x method x nn) ---
  half_or <- L2[L2$model == mod, ] %>%
    dplyr::select(all_of(admin_col), fold, nn, method, estimate = mean) %>%
    dplyr::left_join(
      S0 %>% dplyr::select(all_of(admin_col), truth),
      by = admin_col
    ) %>%
    dplyr::filter(!is.na(estimate), !is.na(truth)) %>%
    dplyr::mutate(se = (estimate - truth)^2) %>%
    dplyr::group_by(across(all_of(c(admin_col, "method", "nn")))) %>%
    dplyr::summarise(half_orac = mean(se), .groups = "drop")
  
  # --- Step 4: full-data oracle per (area x nn) ---
  full_or <- L1[L1$model == mod, ] %>%
    dplyr::left_join(
      S0 %>% dplyr::select(all_of(admin_col), truth),
      by = admin_col
    ) %>%
    dplyr::mutate(oracle = (mean - truth)^2) %>%
    dplyr::select(all_of(admin_col), nn, oracle)
  
  # --- Step 5: join ---
  decomp %>%
    dplyr::left_join(half_or, by = c(admin_col, "method", "nn")) %>%
    dplyr::left_join(full_or, by = c(admin_col, "nn"))
}


# ==============================================================================
# build_decomp_2f()
#
# Same idea as build_decomp() but for the 2-fold resplit (L3/D3).
#
# Key differences from the 5F case:
#   - Data has a "resplit" column; matching is on (area, fold, nn, model, method, resplit)
#   - No S0 truth is available inside the fold data, so:
#       * uses get_lf_R() instead of get_lf()
#       * uses get_cov_by_grp_R() (defined below) instead of get_cov_by_grp()
#       * oracle and half_orac require S0 passed separately and are computed
#         from L3 predictions vs S0 truth (averaged over fold x resplit)
#
# Decomposition identity is the same (Eq.17):
#   score_un = score + vi - 2*ci
#
# remainder is NOT computed here because get_lf_R() has no bii/line9 terms
# (those require truth inside the fold, which 2F doesn't have).
# ==============================================================================


#' Covariance decomposition for 2F resplit (no truth column in lf)
#'
#' Parallel to get_cov_by_grp() but works on get_lf_R() output which has
#' se = (estimate - direct.est)^2 and dii = estimate - direct.est,
#' but no bii, sq2, or truth.
#'
#' Groups by (admin_col, model, method, nn) — averaging over fold x resplit.
get_cov_by_grp_R <- function(lf, admin_col) {
  lf %>%
    dplyr::group_by(across(all_of(c(admin_col, "model", "method", "nn")))) %>%
    dplyr::summarise(
      m.se = mean(se),
      vi   = mean((direct.est - mean(direct.est))^2),
      ci   = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate))),
      di   = mean(dii),
      tar.se = mean(dii^2),
      bi.sq  = mean(bii)^2,
      bidi   = mean(bii) * mean(dii),
      tar.se = mean(dii^2),
      bi=mean(bii),
      di=mean(dii),
      .groups = "drop"
    )
}


#' Build area-level decomposition for one model using 2-fold resplit data
#'
#' @param mod       Model name string, e.g. "M2"
#' @param D3        Direct estimates by fold + resplit (has "resplit" column)
#' @param L3        CV model predictions by fold + resplit
#' @param L1        Full-data model predictions (for full-data oracle)
#' @param S0        Truth data frame with admin_col and "truth" (for oracles)
#' @param admin_col Name of area identifier column (default "admin1.name")
#'
#' @return Data frame with one row per (area x method x nn), columns:
#'   admin_col, model, method, nn,
#'   score_un, score, ci, vi,
#'   oracle, half_orac
#'   (remainder omitted — requires truth inside fold, unavailable in 2F)
build_decomp_2f <- function(mod, D3, L3, L1, S0, admin_col = "admin1.name") {
  
  # --- Step 1: fold-level frame via get_lf_R (no truth needed) ---
  lf <- get_lf_R(
    D22       = D3[D3$model == mod, ],
    L22       = L3[L3$model == mod, ],
    S0=S0,
    admin_col = admin_col
  )
  
  # --- Step 2: covariance decomposition (averaged over fold x resplit) ---
  cov <- get_cov_by_grp_R(lf, admin_col = admin_col)
  
  decomp <- cov %>%
    dplyr::mutate(
      score_un = m.se,
      score     = m.se + 2 * ci - vi,   # Eq.17
      ci=  ci ,
      bidi = bidi,
      bi.sq= bi.sq,
      remainder = -bi.sq +2 * bidi,
    ) %>%
    dplyr::select(all_of(c(admin_col, "model", "method", "nn")),
                  score_un, score, ci, vi, bidi,bi.sq, remainder)
  
  # --- Step 3: half-data oracle from L3 vs S0 truth ---
  # Average (estimate - truth)^2 over fold x resplit per (area, method, nn)
  half_or <- L3[L3$model == mod, ] %>%
    dplyr::select(all_of(admin_col), fold, nn, method, resplit, estimate = mean) %>%
    dplyr::left_join(
      S0 %>% dplyr::select(all_of(admin_col), truth),
      by = admin_col
    ) %>%
    dplyr::filter(!is.na(estimate), !is.na(truth)) %>%
    dplyr::mutate(se = (estimate - truth)^2) %>%
    dplyr::group_by(across(all_of(c(admin_col, "method", "nn")))) %>%
    dplyr::summarise(half_orac = mean(se), .groups = "drop")
  
  # --- Step 4: full-data oracle from L1 vs S0 truth ---
  full_or <- L1[L1$model == mod, ] %>%
    dplyr::left_join(
      S0 %>% dplyr::select(all_of(admin_col), truth),
      by = admin_col
    ) %>%
    dplyr::mutate(oracle = (mean - truth)^2) %>%
    dplyr::select(all_of(admin_col), nn, oracle)
  
  # --- Step 5: join ---
  decomp %>%
    dplyr::left_join(half_or, by = c(admin_col, "method", "nn")) %>%
    dplyr::left_join(full_or, by = c(admin_col, "nn"))
}


# ==============================================================================
# Example usage
# ==============================================================================
#
# # 5-fold CV
# decomp_M2 <- build_decomp("M2", D2, L2, L1, S0, admin_col = "admin1.name")
# decomp_M4 <- build_decomp("M4", D2, L2, L1, S0, admin_col = "admin1.name")
#
# # 2-fold resplit CV
# decomp_M2_2f <- build_decomp_2f("M2", D3, L3, L1, S0, admin_col = "admin1.name")
# decomp_M4_2f <- build_decomp_2f("M4", D3, L3, L1, S0, admin_col = "admin1.name")
#
# # Then in a results="asis" chunk (same print function works for both):
# print_decomp_pair(decomp_M2,    method_sel = "cluster", model_label = "M2 (5F)")
# print_decomp_pair(decomp_M2_2f, method_sel = "cluster", model_label = "M2 (2F)")




# ==============================================================================
# Area-level error decomposition: Table A and Table B
#
# Decomposition identity (Theorem 1 / Eq.17):
#   score_un = score_adj + vi - 2*ci
#
# Table A  "Score comparison" — all quantities >= 0, % of HalfOracle
#   Area | Oracle | HalfOracle | Score_un (% HO) | Score_adj (% HO)
#
# Table B  "Signed adjustments to Score_un" — % of Score_un, sign preserved
#   Area | vi (% of Score_un) | 2ci (% of Score_un) | Rem (% of Score_un)
#
# Usage:
#   s <- summarise_decomp_area(decomp_M2, method_sel = "cluster",
#                              admin_col  = "admin1.name")
#   print_decomp_pair(s, model_label = "M2", method_sel = "cluster")
#
# decomp_df is the output of build_decomp() from area_decomp_table.R,
# which has columns: admin_col, model, method, nn,
#                    oracle, half_orac, score_un, score, ci, vi, remainder
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. Summarise per area, averaged over nn simulations
# ------------------------------------------------------------------------------
summarise_decomp_area <- function(decomp_df, method_sel, admin_col) {
  # remainder is absent in 2F decomp (no truth inside fold) — fill with NA
  if (!"remainder" %in% names(decomp_df))
    decomp_df$remainder <- NA_real_
  decomp_df %>%
    dplyr::filter(method == method_sel) %>%
    dplyr::group_by(across(all_of(admin_col))) %>%
    dplyr::summarise(
      oracle    = mean(oracle,    na.rm = TRUE),
      half_orac = mean(half_orac, na.rm = TRUE),
      score_un  = mean(score_un,  na.rm = TRUE),
      score     = mean(score,     na.rm = TRUE),
      ci        = mean(ci,        na.rm = TRUE),
      vi        = mean(vi,        na.rm = TRUE),
      bidi        = mean(bidi,        na.rm = TRUE),
      bi.sq        = mean(bi.sq,        na.rm = TRUE),
      remainder = mean(remainder, na.rm = TRUE),
      # % computed per-nn first then averaged — more stable than ratio of means
      pct_score_un = mean(score_un / half_orac * 100, na.rm = TRUE),
      pct_score    = mean(score    / half_orac * 100, na.rm = TRUE),
      # corrections anchored to score_un (not half_orac) so sign is meaningful
      pct_signal      = mean(half_orac        / score_un * 100, na.rm = TRUE),
      pct_vi       = mean(vi        / score_un * 100, na.rm = TRUE),
      pct_2ci      = mean(2*ci   / score_un * 100, na.rm = TRUE),
      pct_bi.sq      = mean(bi.sq        / score_un * 100, na.rm = TRUE),
      pct_ci_2bidi      = mean(2*bidi   / score_un * 100, na.rm = TRUE),
      pct_rem      = mean(remainder / score_un * 100, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::arrange(across(all_of(admin_col)))
}


# ------------------------------------------------------------------------------
# 2. Format helpers
# ------------------------------------------------------------------------------

# For Table A: all values >= 0, plain % sign
fmt_pos <- function(v, p) sprintf("%.2e (%.0f%%)", v, p)

# For Table B: signed values, explicit +/- on the % so direction is clear
fmt_corr <- function(v, p) {
  sign_str <- ifelse(p >= 0, "+", "-")
  sprintf("%.2e (%s%.0f%%)", v, sign_str, abs(p))
}


# ------------------------------------------------------------------------------
# 3. Build Table A and Table B data frames
# ------------------------------------------------------------------------------

#' Table A: score comparison
#' Columns: Area | Oracle | HalfOracle | Score_un (% HO) | Score_adj (% HO)
#' All values non-negative; % anchored to HalfOracle.
make_table_A <- function(s, admin_col) {
  s %>%
    dplyr::transmute(
      Area              = .data[[admin_col]],
      Oracle            = sprintf("%.2e", oracle),
      HalfOracle        = sprintf("%.2e", half_orac),
      `Score_un (% HO)` = fmt_pos(score_un, pct_score_un),
      `Score_adj (% HO)`= fmt_pos(score,    pct_score)
    )
}

#' Table B: signed adjustments to Score_un
#' Columns: Area | vi (% Score_un) | 2ci (% Score_un) | Rem (% Score_un)
#' % anchored to Score_un so corrections are on the same scale as the naive score.
#' Explicit +/- on % shows direction of each correction.
make_table_B <- function(s, admin_col) {
  s %>%
    dplyr::transmute(
      Area                   = .data[[admin_col]],
      `half_orac (% Score_un)`      = fmt_corr(half_orac,    pct_signal),
      
      `vi (% Score_un)`      = fmt_corr(vi,          pct_vi),
      `2ci (% Score_un)`     = fmt_corr(2 * ci,      pct_2ci),
      `2bidi (% Score_un)`     = fmt_corr(2 * bidi,      pct_ci_2bidi),
      `bi.sq (% Score_un)`      = fmt_corr(bi.sq,          pct_bi.sq),
      `Rem (% Score_un)`     = fmt_corr(remainder,   pct_rem)
    )
}


# ------------------------------------------------------------------------------
# 4. Print both tables side-by-side (landscape, minipage)
# ------------------------------------------------------------------------------

#' Print Table A and Table B side-by-side in a knitr/LaTeX document.
#'
#' @param decomp_df  Output of build_decomp() — one row per (area, model, method, nn)
#' @param method_sel "cluster" or "household"
#' @param model_label Character label for caption, e.g. "M2"
#' @param admin_col  Name of area column, default "admin1.name"
print_decomp_pair <- function(decomp_df, method_sel, model_label,
                              admin_col = "admin1.name") {
  s  <- summarise_decomp_area(decomp_df, method_sel, admin_col)
  tA <- make_table_A(s, admin_col)
  tB <- make_table_B(s, admin_col)
  
  capA <- sprintf(
    "%s (%s CV) -- Score comparison. %%%% relative to HalfOracle (HO).",
    model_label, method_sel
  )
  capB <- sprintf(
    "%s (%s CV) -- Adjustments. Identity: Score\\_un = Score\\_adj + vi - 2ci. %%%% relative to Score\\_un.",
    model_label, method_sel
  )
  
  kA <- knitr::kable(tA, format = "latex", booktabs = TRUE, caption = capA,
                     align = c("l","r","r","r","r"), linesep = "") %>%
    kableExtra::kable_styling(
      latex_options = c("hold_position", "scale_down"), font_size = 7
    )
  
  kB <- knitr::kable(tB, format = "latex", booktabs = TRUE, caption = capB,
                     align = c("l","r","r","r"), linesep = "") %>%
    kableExtra::kable_styling(
      latex_options = c("hold_position", "scale_down"), font_size = 7
    )
  
  # Side-by-side layout via LaTeX minipage inside a landscape environment
  cat("\\begin{landscape}\n")
  cat("\\begin{minipage}[t]{0.55\\linewidth}\n")
  print(kA)
  cat("\\end{minipage}\n")
  cat("\\hfill\n")
  cat("\\begin{minipage}[t]{0.42\\linewidth}\n")
  print(kB)
  cat("\\end{minipage}\n")
  cat("\\end{landscape}\n")
}