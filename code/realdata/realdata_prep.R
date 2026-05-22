# =============================================================================
# Setup: dependencies and shared objects for all models
# =============================================================================

library(sf)
library(ggplot2)
library(tidyr)
library(patchwork)
library(robustbase)
library(raster)
library(devtools)
library(forcats)
library(qs)
library(countrycode)
library(purrr)
library(ggrepel)
library(geodata)
library(ggpattern)
library(rdhs)
library(kableExtra)
library(png)
library(grid)
library(viridis)
library(gridExtra)
library(dplyr)
library(surveyPrev)
library(SUMMER)
library(INLA)
library(here)

source(here("code", "helpers", "helper.R"))
source(here("code", "helpers", "help.real.R"))

# Project paths
source_path <- "/Users/qianyudong/Dropbox/binary_code/pcg/GATES"
git_path    <- file.path(source_path, "SAE4LMIC")

# Indicator and survey lists
infolist      <- read.csv(here(git_path, "info", "infolist.csv"))
surveys       <- read.csv(here(git_path, "info", "surveyslist.csv"))
indicatorlist <- infolist$ID

# Shape file and basic objects
results_path <- file.path(source_path, "Gates-results/Results", "Zambia", 2024)
load(file.path(results_path, "basic.Rdata"))

res_path  <- here("Zambia_results")
data_path <- here("Zambia_data")


#using 
res_path  <- here("Zambia_results")
data_path <- here("Zambia_data")
load(here(data_path, "poly.adm.RData"))

cluster.info <- surveyPrev::clusterInfo(geo=geo,
                                        poly.adm1=poly.adm1,
                                        poly.adm2=poly.adm2)
admin.info1 <- surveyPrev::adminInfo(poly.adm = poly.adm1,
                                     admin = 1,
                                     by.adm = "NAME_1",
                                     agg.pop = ZambiaPopWomen$admin1_pop)
admin.info2 <- surveyPrev::adminInfo(poly.adm = poly.adm2,
                                     admin = 2,
                                     by.adm = "NAME_2",
                                     by.adm.upper = "NAME_1",
                                     agg.pop =ZambiaPopWomen$admin2_pop)


# =============================================================================
# LOOP: fit models, compute CV scores, save per indicator
# =============================================================================
# indicatorlist
model="iid"
indicator="ED_LITR_W_LIT"
for (indicator in indicator) {
  message("Processing: ", indicator)
  
  # --- Skip if input file missing ---
  qfile <- file.path(results_path, paste0(indicator, ".qs"))
  # if (!file.exists(qfile)) {
  #   message("  Skipping — input file not found: ", qfile)
  #   next
  # }
  # 
  # --- Load and clean data ---
  data <- qs::qread(qfile)
  data <- data[rowSums(is.na(data)) == 0, ]
  
  data_fd <- get_fold(data = data, nfold = 5, strata = "v022")
  data_fd$LONGNUM <- NULL
  
  DD <- tryCatch(
    surveyPrev::directEST(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        =1
    ),
    error = function(e) { message("  DD failed: ", e$message); NULL }
  )
  M11 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = model,
      aggregation  = FALSE,
      nested       = T
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  M21 <- tryCatch(
    fhModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = model,
      aggregation  = TRUE,
      var.fix = T
    ),
    error = function(e) { message("  M2 failed: ", e$message); NULL }
  )
  
  M31 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = model,
      aggregation  = TRUE,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.05
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  
  intervalPlot(
    admin = 1, group = FALSE, compare = TRUE,
    decreasing = TRUE, sort_by = "M1",
    model = list(
      "M1"  = M11,
      "M2"  = M21,
      "M3"      = M31
    )
  ) 
  M11c <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      nested       = FALSE,
      model        = model
      
    ),
    error = function(e) { message("  M1c failed: ", e$message); NULL }
  )
  
  M2c <- tryCatch(
    cv.fh(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      model        = model
    ),
    error = function(e) { message("  M2c failed: ", e$message); NULL }
  )
  M31c <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.05
      
    ),
    error = function(e) { message("  M3c failed: ", e$message); NULL }
  )
  
  M11h <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      nested       = FALSE,
      model        = model
      
    ),
    error = function(e) { message("  M1c failed: ", e$message); NULL }
  )
  M21h <- tryCatch(
    cv.fh(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      model        = model
    ),
    error = function(e) { message("  M2c failed: ", e$message); NULL }
  )
  
  M31h <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 1,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.05
      
    ),
    error = function(e) { message("  M3c failed: ", e$message); NULL }
  )
  
  
  
  model_file2 <- file.path(res_path, paste0(indicator, "_models_ad1m1m3.qs"))
  qs::qsave(
    list(DD=DD, M11 = M11,  M31 = M31, M21 = M21, M11c = M11c,M21c = M21c,M31c = M31c, M11h = M11h, M21h = M21h,M31h = M31h),
    model_file2
  )
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  # (optional diagnostic: cluster counts per fold x stratum)
  # data_fd %>%
  #   distinct(cluster, v022, cv5f) %>%
  #   count(v022, cv5f) %>%
  #   pivot_wider(names_from = cv5f, values_from = n, values_fill = 0)
  
  # --- Full models ---
  DD <- tryCatch(
    surveyPrev::directEST(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      aggregation  = TRUE,
      var.fix      = TRUE,
      nested       = FALSE
    ),
    error = function(e) { message("  DD failed: ", e$message); NULL }
  )
  
  M1 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
       model        = model,
      aggregation  = FALSE,
      nested       = F
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  M2 <- tryCatch(
     fhModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      model        = model,
      aggregation  = TRUE,
      var.fix = T
    ),
    error = function(e) { message("  M3 failed: ", e$message); NULL }
  )
  

  M3 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      model        = model,
      aggregation  = TRUE,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.15
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  # --- CV models: cluster-level splits ---
  M1c <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = FALSE,
      model        = model
      
    ),
    error = function(e) { message("  M1c failed: ", e$message); NULL }
  )
  
  M2c <- tryCatch(
    cv.fh(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = F,
      var.fix = T,
      model        = model,
      use_old_fh = F
    ),
    error = function(e) { message("  M3c failed: ", e$message); NULL }
  )
  M3c <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "cluster",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.15
      
    ),
    error = function(e) { message("  M3c failed: ", e$message); NULL }
  )
  
  # --- CV models: household-level splits ---
  M1h <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = F,
      model        = model
    ),
    error = function(e) { message("  M1h failed: ", e$message); NULL }
  )
  
  M2h <- tryCatch(
    cv.fh(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = FALSE,
      model        = model,
      use_old_fh = F,
      var.fix = T
      
    ),
    error = function(e) { message("  M3h failed: ", e$message); NULL }
  )
  M3h <- tryCatch(
    cv.unit(
      data         = data_fd,
      type         = "household",
      nfold        = 5,
      admin        = 2,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.15

    ),
    error = function(e) { message("  M3c failed: ", e$message); NULL }
  )
  # --- Save ---
  model_file <- file.path(res_path, paste0(indicator, "_models_ad2_2024_three.qs"))
  qs::qsave(
    list(DD = DD, M1 = M1,M2 = M2,  M3 = M3, M1c = M1c, M2c = M2c,M3c = M3c, M1h = M1h, M2h = M2h,  M3h = M3h, data_fd = data_fd),
    model_file
  )
  message("  Saved: ", indicator)
  gc()
}


# current example
# pc.u      = 0.01,
# pc.alpha  = 0.15

M3 <- tryCatch(
  surveyPrev::clusterModel(
    data         = data,
    CI           = 0.9,
    cluster.info = cluster.info,
    admin.info   = admin.info2,
    admin        = 2,
    model        = model,
    aggregation  = TRUE,
    nested       = FALSE,
    pc.u      = 0.015,
    pc.alpha  = 0.06
    
  ),
  error = function(e) { message("  M1 failed: ", e$message); NULL }
)


intervalPlot(
  admin = 2, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "M1",
  model = list(
    "M1"  = M1,
    "M3"      = M3
  )
) 





# --- Full models ---
DD1 <- tryCatch(
  surveyPrev::directEST(
    data         = data,
    CI           = 0.9,
    cluster.info = cluster.info,
    admin.info   = admin.info1,
    admin        = 1,
    aggregation  = TRUE,
    var.fix      = TRUE,
    nested       = FALSE
  ),
  error = function(e) { message("  DD failed: ", e$message); NULL }
)

M11 <- tryCatch(
  surveyPrev::clusterModel(
    data         = data,
    CI           = 0.9,
    cluster.info = cluster.info,
    admin.info   = admin.info1,
    admin        = 1,
    model        = model,
    aggregation  = TRUE,
    nested       = F
  ),
  error = function(e) { message("  M1 failed: ", e$message); NULL }
)

M21 <- tryCatch(
  fhModel(
    data         = data,
    CI           = 0.9,
    cluster.info = cluster.info,
    admin.info   = admin.info1,
    admin        = 1,
    model        = model,
    aggregation  = TRUE,
    var.fix = T
  ),
  error = function(e) { message("  M3 failed: ", e$message); NULL }
)


intervalPlot(
  admin = 1, group = FALSE, compare = TRUE,
  decreasing = TRUE, sort_by = "M3",
  model = list(
    "M3"  = M3,
    "M1" = M1
  )
) 

M3 <- tryCatch(
  surveyPrev::clusterModel(
    data         = data,
    CI           = 0.9,
    cluster.info = cluster.info,
    admin.info   = admin.info2,
    admin        = 2,
    model        = model,
    aggregation  = TRUE,
    nested       = FALSE,
    pc.u      = 0.01,
    pc.alpha  = 0.15
    
  ),
  error = function(e) { message("  M1 failed: ", e$message); NULL }
)



model_file1 <- file.path(res_path, paste0(indicator, "_models_ad1_withagg.qs"))

qs::qsave(
  list(DD1 = DD1, M11 = M11,M21 = M21),
  model_file1
)



