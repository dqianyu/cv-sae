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
  M1 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = model,
      aggregation  = TRUE,
      nested       = FALSE
      # pc.u      = 0.015,
      # pc.alpha  = 0.06
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  M3 <- tryCatch(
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
      pc.alpha  = 0.05,
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  modelres=M3
  library(doParallel)
  cl <- parallel::makeCluster(parallel::detectCores() - 3)
  doParallel::registerDoParallel(cl)
  
  lM1  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      model="iid"
      
      
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  {
  
  M1_bym2 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = "bym2",
      aggregation  = TRUE,
      nested       = FALSE
      # pc.u      = 0.015,
      # pc.alpha  = 0.06
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  M3_bym2 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info1,
      admin        = 1,
      model        = "bym2",
      aggregation  = TRUE,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.05,
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  lM3_ALL_bym2  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      model="bym2",
      allmodel = T  
      ,
      pc.u      = 0.01,
      pc.alpha  = 0.05,
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  
  lM1_ALL_bym2  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      model="bym2",
      allmodel = T  
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  } 
  
  lM3_ALL  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      model="iid",
      allmodel = T  
      ,
      pc.u      = 0.01,
      pc.alpha  = 0.05,
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  
  lM1_ALL  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      model="iid",
      allmodel = T  
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  
  
  
  
  
  
  regions <- names(lM1_ALL$all_fits)
  
  mean_mat <- do.call(rbind, lapply(regions, function(r) {
    lM1_ALL$all_fits[[r]]$inla$summary.random$sID$mean
  }))
  
  sd_mat <- do.call(rbind, lapply(regions, function(r) {
    lM1_ALL$all_fits[[r]]$inla$summary.random$sID$sd
  }))
  
  rownames(mean_mat) <- regions
  rownames(sd_mat)   <- regions
  # colnames(mean_mat) <- paste0("ID", 1:ncol(mean_mat))
  # colnames(sd_mat)   <- paste0("ID", 1:ncol(sd_mat))
  # 
  # 
  colnames(mean_mat) <- admin.info1$data$admin1.name
  colnames(sd_mat)   <- admin.info1$data$admin1.name
  
  
dd=  datainfo(
    data = data,
    cluster.info = cluster.info,
    admin.info1 = admin.info1,
    admin.info2 = admin.info2
  )
  

  lM3  <- tryCatch({
    loao.unit(
      data=data,
      modelres=M3,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1,
      pc.u      = 0.01,
      pc.alpha  = 0.05,
      model="iid"
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  
  model_file1 <- file.path(res_path, paste0(indicator, "_real_loao_ad1.qs"))
  
  qs::qsave(
    list(DD = DD, lM1 = lM1,lM3 = lM3),
    model_file1
  )
  
  
  
  
  saved <- qs::qread(model_file1)
  
  DD  <- saved$DD
  lM1 <- saved$lM1
  lM3 <- saved$lM3
  
  DD$group="Direct estimates"
  M1$group="Unit-level"
  lM1$group="Unit-level"
  M3$group="Over-smoothed"
  lM3$group="Over-smoothed"
  
  intervalPlot(admin = 1, compare = TRUE,
               sort_by =  "Direct estimates",
               group = TRUE,               
               model = list(
    "Direct estimates"= DD,
    "Unit-level"= M1,
    "LOAO: Unit-level"= lM1_ALL$modelres,
    "Over-smoothed"= M3,
    "LOAO: Over-smoothed"= lM3
    ))
  
  
  
  DD$group="Direct estimates"
  M1$group="Unit-level"
  lM1_ALL$modelres$group="Unit-level"
  M3$group="Over-smoothed"
  lM3_ALL$modelres$group="Over-smoothed"
  
 iid_ad1_loao_int<-  intervalPlot(admin = 1, compare = TRUE,
               sort_by =  "Direct estimates",
               group = TRUE,
               model = list(
                 "Direct estimates"= DD,
                 "Unit-level"= M1,
                 "LOAO: Unit-level"= lM1_ALL$modelres,
                 "Over-smoothed"= M3,
                 "LOAO: Over-smoothed"= lM3_ALL$modelres
               ))
    
weighted.mean(( lM3_ALL$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2,lM3_ALL$modelres$admin.info$population)
weighted.mean(( lM1_ALL$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2,lM3_ALL$modelres$admin.info$population)

plot.path<- "/Users/qianyudong/Dropbox/binary_code/pcg/modelcomparisonnew/plot"


ggsave(file.path(plot.path, "iid_ad1_loao_int.pdf" ), plot = iid_ad1_loao_int,
       width = 8, height = 6, units = "in", dpi = 300)



  
DD$group="Direct estimates"
M1_bym2$group="Unit-level"
lM1_ALL_bym2$modelres$group="Unit-level"
M3_bym2$group="Over-smoothed"
lM3_ALL_bym2$modelres$group="Over-smoothed"

  
bym2_ad1_loao_int<-  intervalPlot(admin = 1, compare = TRUE,
               sort_by =  "Direct estimates",
               group = TRUE,
               model = list(
                 "Direct estimates"= DD,
                 "Unit-level"= M1_bym2,
                 "LOAO: Unit-level"= lM1_ALL_bym2$modelres,
                 "Over-smoothed"= M3_bym2,
                 "LOAO: Over-smoothed"= lM3_ALL_bym2$modelres
               ))
  
  weighted.mean(( lM3_ALL_bym2$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2,lM3_ALL$modelres$admin.info$population)
  weighted.mean(( lM1_ALL_bym2$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2,lM3_ALL$modelres$admin.info$population)
  
  plot.path<- "/Users/qianyudong/Dropbox/binary_code/pcg/modelcomparisonnew/plot"
  
  ggsave(file.path(plot.path, "bym2_ad1_loao_int.pdf" ), plot = bym2_ad1_loao_int,
         width = 8, height = 6, units = "in", dpi = 300)
  
  
  
  
  # mean(( lM3_ALL_bym2$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2)
  # mean(( lM1_ALL_bym2$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2)
  # 
  
  
  
  datainfo(
    data = data,
    cluster.info = cluster.info,
    admin.info1 = admin.info1,
    admin.info2 = admin.info2
  )
  
  
  intervalPlot(admin = 1, compare = TRUE,
               sort_by =  "Direct estimates",
               model = list(
                 "Direct estimates"= DD,
                 "Unit-level"= clm
               ))
  
  
  mean((lM3$res.admin1$mean - DD$res.admin1$direct.est)^2)
  mean((lM1$res.admin1$mean - DD$res.admin1$direct.est)^2)
  
  mean(( lM3_ALL$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2)
  mean(( lM1_ALL$modelres$res.admin1$mean - DD$res.admin1$direct.est)^2)
  
  
  
  
  # >   mean((lM3$res.admin1$mean - DD$res.admin1$direct.est)^2)
  # [1] 0.01727038
  # >   mean((lM1$res.admin1$mean - DD$res.admin1$direct.est)^2)
  # [1] 0.01922926
  # 

  M12 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      model        = "bym2",
      aggregation  = TRUE,
      nested       = FALSE
      # ,
      # pc.u      = 0.01,
      # pc.alpha  = 0.05
      # 
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  
  M32 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      model        = "bym2",
      aggregation  = TRUE,
      nested       = FALSE,
      pc.u      = 0.01,
      pc.alpha  = 0.05
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  
  
  modelres=M32
  lM1_2  <- tryCatch({
    loao.unit2(
      data=data,
      modelres=M32,
      admin=2,
      cluster.info = cluster.info,
      # model        = "bym2",
      admin.info2 = admin.info2  
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  lM3_2  <- tryCatch({
    loao.unit2(
      data=data,
      modelres=M32,
      admin=2,
      cluster.info = cluster.info,
      # model        = "bym2",
      admin.info2 = admin.info2  ,
      pc.u      = 0.01,
      pc.alpha  = 0.05
    )
    
  }, error = function(e) {
    message( e$message)
    NULL
  })
  
  DD2 <- tryCatch(
    surveyPrev::directEST(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        =2
    ),
    error = function(e) { message("  DD failed: ", e$message); NULL }
  )
  
  intervalPlot(admin = 2, compare = TRUE,
               sort_by =  "Direct estimates",
               model = list(
                 "Direct estimates"= DD2,
                 "Unit-level"= lM1_2,
                 "Over-smoothed"= lM3_2
               ))
 
  DD2$group="Direct estimates"
  M12$group="Unit-level"
  lM1_2$group="Unit-level"
  M32$group="Over-smoothed"
  lM3_2$group="Over-smoothed"
  
  
  
  
  intervalPlot(admin = 2, compare = TRUE,
                                    sort_by =  "Direct estimates",
                                    group = TRUE,
                                    model = list(
                                      "Direct estimates"= DD2,
                                      "Unit-level"= M12,
                                      "LOAO: Unit-level"= lM1_2,
                                      "Over-smoothed"= M32,
                                      "LOAO: Over-smoothed"= lM3_2
                                    ))

  plot.path<- "/Users/qianyudong/Dropbox/binary_code/pcg/modelcomparisonnew/plot"
  
  ggsave(file.path(plot.path, "bym2_ad1_loao_int.pdf" ), plot = bym2_ad1_loao_int,
         width = 8, height = 6, units = "in", dpi = 300)
  
  
  idx <- match(DD2$res.admin2$admin2.name.full, lM3_2$admin.info$data$admin2.name.full)
  pop <- lM3_2$admin.info$data$population[idx]
  
  weighted.mean((lM3_2$res.admin2$mean[idx] - DD2$res.admin2$direct.est)^2, pop)
  weighted.mean(( lM1_2$res.admin2$mean[idx] - DD2$res.admin2$direct.est)^2,pop)
  

  mean((lM3_2$res.admin2$mean - DD2$res.admin2$direct.est)^2)
  mean((lM1_2$res.admin2$mean - DD2$res.admin2$direct.est)^2)
  
  qs::qsave(
    list(DD2 = DD2, lM1_2 = lM1_2,lM3_2 = lM3_2),
    model_file1
  )
  
  
  M12 <- tryCatch(
    surveyPrev::clusterModel(
      data         = data,
      CI           = 0.9,
      cluster.info = cluster.info,
      admin.info   = admin.info2,
      admin        = 2,
      model        = model,
      aggregation  = TRUE,
      nested       = FALSE
      # pc.u      = 0.015,
      # pc.alpha  = 0.06
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  M32 <- tryCatch(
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
      pc.alpha  = 0.05
      
    ),
    error = function(e) { message("  M1 failed: ", e$message); NULL }
  )
  
  model_file1 <- file.path(res_path, paste0(indicator, "_real_loao_ad1.qs"))
  
 
  
  intervalPlot(admin = 2, compare = TRUE,
               sort_by =  "Direct estimates",
               model = list(
                 "Direct estimates"= DD2,
                 "Unit-level"=   M12,
                 "Over-smoothed"= M32
               ))
  
  poly.adm2$admin2.name.full=paste0(poly.adm2$NAME_1,"_",poly.adm2$NAME_2)
  
  # Arrange all estimates into a long-format data frame
  out1<- DD2$res.admin2[, c("admin2.name.full", "direct.est", "cv")]
  colnames(out1)[2] <- "mean"
  out1$model <- "Direct Estimates"
  out2 <- M12$res.admin2[, c("admin2.name.full", "mean", "cv")]
  out2$model <- "Unit-level"
  out3 <- M32$res.admin2[, c("admin2.name.full", "mean", "cv")]
  out3$model <- "Over-smoothed"
  
  
  g1 <- mapPlot(data = rbind(out1, out2, out3), geo = poly.adm2,
                by.data = "admin2.name.full",  by.geo = "admin2.name.full", 
                is.long = TRUE, variable = "model", value = "mean", 
                legend.label = "Mean", ncol = 3)
  
  intervalPlot1(
    admin = 2, group = FALSE, compare = TRUE,
    decreasing = TRUE, sort_by = "Direct estimates",
    model = list(
      "Direct estimates" = DD2,
      # "Fay-Herriot"      = M2,
      "Unit-level"       = M12,
      "Over-smoothed"    = M32
    )
  ) +
    labs(y = "Proportion of women who are literate", x = NULL, color = NULL) +
    theme(
      legend.position   = c(0.84, 0.82),
      legend.background = element_rect(fill = "white", color = "grey80"),
      aspect.ratio      = 0.8
    )