
lM4=lM1=lM2=lM3=vector("list", nn)

M2 <- tryCatch({
  clusterModel(data=data.list[[1]],
               # X=XX,
               cluster.info= cluster.info,
               admin.info = admin.info1,
               model = model_choice,
               stratification =F,
               admin = admin,
               aggregation =TRUE,
               CI = 0.95
  )
}, error = function(e) {
  message("M1 failed at ii = ", ii, ": ", e$message)
  NULL
})

M3  <- tryCatch({
  
  
  fhModel(  data=data.list[[1]],
            cluster.info = cluster.info,
            admin.info = admin.info1,
            admin = admin,
            # X=XX,
            model = model_choice,
            aggregation = T)
}, error = function(e) {
  message("M1 failed at ii = ", ii, ": ", e$message)
  NULL
})


for (ii in 1:50) {
  start_time_total <- Sys.time()
  print(ii)
  
  sampled_data <- data.list[[ii]]
  sampled_data$admin2.name.full=NULL
  cluster.info <- list()
  cluster.info$data <- sampled_data %>%
    dplyr::distinct(cluster, .keep_all = TRUE) %>%
    dplyr::select(cluster, v024, NAME_2) %>%
    as.data.frame()
  colnames(cluster.info$data)[colnames(cluster.info$data) == 'v024'] <- 'admin1.name'
  colnames(cluster.info$data)[colnames(cluster.info$data) == 'NAME_2'] <- 'admin2.name'
  cluster.info$data$LONGNUM <- 0
  cluster.info$data$admin2.name.full <- paste0(cluster.info$data$admin1.name,"_",cluster.info$data$admin2.name)
  
  
  
  modelres=M2

  lM1[[ii]]  <- tryCatch({
    loao.unit(
      data=sampled_data,
      modelres=M2,
      X=XX,
      admin=1,
      cluster.info = cluster.info,
      admin.info1 = admin.info1
  

    )



  }, error = function(e) {
    message("M1 failed at ii = ", ii, ": ", e$message)
    NULL
  })



  lM2[[ii]]  <- tryCatch({
    loao.unit(       data=sampled_data,

      modelres=M2,
                    # X=XX,
                    admin=1,
                    cluster.info = cluster.info,
                    admin.info1 = admin.info1,
                    pc.u=1,
                    pc.alpha=0.01

    )
  }, error = function(e) {
    message("M1 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  modelres=M3
  lM3[[ii]]  <- tryCatch({
    loao.fh(  data=sampled_data,
                     modelres=M3,
                     admin=1,
                     cluster.info = cluster.info,
                     admin.info1 = admin.info1
                     
    )
  }, error = function(e) {
    message("M3 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  modelres=M2
  
  lM4[[ii]]  <- tryCatch({
    loao.unit(       data=sampled_data,
                     
                     modelres=M2,
                     # X=XX,
                     admin=1,
                     cluster.info = cluster.info,
                     admin.info1 = admin.info1,
                     pc.u=0.01,
                     pc.alpha=0.01
                     
    )
  }, error = function(e) {
    message("M4 failed at ii = ", ii, ": ", e$message)
    NULL
  })
  
  message("All models attempted at ii = ", ii)
  
  
  
  end_time_total <- Sys.time()
  timeused <- end_time_total - start_time_total
  message("Time used for ii = ", ii, ": ", timeused)
}

#lalo model
{
  O1 <- purrr::map2_dfr(
    list(lM1[1:nn], lM2[1:nn],lM3[1:nn]),
    c("M1","M2","M3"),
    get_long1
  )
  
}

save(O1,file = paste0(res_path,"/O1.RData") )

#with m4
{
  
  
  
  O10 <- purrr::map2_dfr(
    list(lM1[1:nn], lM1[1:nn], lM1[1:nn], lM1[1:nn]),
    c("M1","M2","M3","M4"),
    get_long0
  )
  
  
  
}

save(O10 ,file = here(res_path,d,"O10.RData") )

