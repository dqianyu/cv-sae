# =============================================================================
# sim_interval.R — produces zm_ad1_int_sim.pdf
# Extracted from int_map.R (lines 2083–2223)
# Manuscript reference: fig:sim_int  (Main paper §4.2)
#
# Province-level prevalence point estimates and 90% credible intervals from a
# single simulated survey for M1, M2, M3 and the design-based direct estimator.
# =============================================================================

source(here::here("code", "figures", "_setup.R"))

# PRE-SPECIFICATION
d <- "LIT-3050"

# Local helper used by the simulation block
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

# =============================================================================
# PRE-SPECIFICATION — set these before running
# =============================================================================
admin        <- 1
model_choice <- "iid"
ii           <- 2          # which replicate of data.list to use
pc.alpha     <- pc.u <- 0.01
data_path    <- CONFIG$zm_data_path
res_path     <- CONFIG$zm_res_path
# =============================================================================

load(here(data_path, d, "data.list.RData"))
load(here(data_path, d, "basic.RData"))

M1 <- M2 <- M3 <- M4 <- vector("list", 1)

for (ii in ii) {
  start <- Sys.time()
  message("Full model ii = ", ii)

  sd           <- data.list[[ii]]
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

  M1[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      nested         = FALSE,
      cluster.info   = cluster.info,
      admin.info     = admin.info1,
      model          = model_choice,
      stratification = FALSE,
      admin          = 1,
      aggregation    = TRUE,
      CI             = 0.9
    ),
    error = function(e) { message("M1 failed [ii=", ii, "]: ", e$message); NULL }
  )

  M2[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info1,
      model          = model_choice,
      stratification = FALSE,
      admin          = admin,
      aggregation    = TRUE,
      CI             = 0.9
    ),
    error = function(e) { message("M2 failed [ii=", ii, "]: ", e$message); NULL }
  )

  M4[[ii]] <- tryCatch(
    fhModel(
      data         = sd,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = admin,
      model        = model_choice,
      aggregation  = TRUE,
      CI           = 0.9
    ),
    error = function(e) { message("M3 failed [ii=", ii, "]: ", e$message); NULL }
  )

  M3[[ii]] <- tryCatch(
    clusterModel(
      data           = sd,
      cluster.info   = cluster.info,
      admin.info     = admin.info1,
      model          = model_choice,
      stratification = FALSE,
      admin          = admin,
      aggregation    = TRUE,
      CI             = 0.9,
      pc.u           = pc.u,
      pc.alpha       = pc.alpha
    ),
    error = function(e) { message("M4 failed [ii=", ii, "]: ", e$message); NULL }
  )

  if (!is.null(M1[[ii]])) { M1[[ii]]$IC <- M1[[ii]]$inla$waic$waic; M1[[ii]]$samp <- NULL; M1[[ii]]$inla <- NULL }
  if (!is.null(M2[[ii]])) { M2[[ii]]$IC <- M2[[ii]]$inla$waic$waic; M2[[ii]]$samp <- NULL; M2[[ii]]$inla <- NULL }
  if (!is.null(M3[[ii]])) { M3[[ii]]$IC <- M3[[ii]]$model$fit$dic$dic }
  if (!is.null(M4[[ii]])) { M4[[ii]]$IC <- M4[[ii]]$inla$waic$waic; M4[[ii]]$samp <- NULL; M4[[ii]]$inla <- NULL }

  message("Time used for ii=", ii, ": ", round(Sys.time() - start, 2))
}

p1 <- intervalPlot(
  admin = 1, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "truth",
  model = list(
    "truth"           = truth$truth,
    "M1"              = M1[[ii]],
    "M2"              = M2[[ii]],
    "M3"              = M3[[ii]],
    "Direct estimate" = direct1
  )
) +
  labs(
    y     = "Prevalence",
    x     = NULL,
    color = NULL,
    shape = NULL
  )

ggsave(file.path(CONFIG$plot_dir, "zm_ad1_int_sim.pdf"), plot = p1,
       width = 8, height = 4, units = "in", dpi = 300)
