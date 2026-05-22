#           sampled_data_train <- data[!data$cv5f == f, ]
cv.unit=function(data,X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info,hyper=NULL,pc.u=1,pc.alpha=0.01, ...){
  
  
  
  start_time <- proc.time()
  
  
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      
      # sampled_data_train <- data[data$cv5f == f, ]
      # sampled_data_TEST <- data[data$cv5f == f, ]
      sampled_data_train <- data[!data$cv5f == f, ]
      sampled_data_TEST=data[!data$cv5f==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
    }
   
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      # sampled_data_train=data[data$cv_within==f,]
      # sampled_data_TEST=data[data$cv_within==f,]
      sampled_data_train <- data[!data$cv_within == f, ]
      sampled_data_TEST=data[!data$cv_within==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
        
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    
    
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit$inla=NULL
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
      }
      
      
      
      
      
      
    }
    
  }
  

  
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              hyper=hyper,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  
  return(res)
}
cv.fh=function(data, X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info , ...){
  start_time <- proc.time()
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      print("here")
      # sampled_data_train <- data[data$cv5f == f, ]
      # sampled_data_TEST <- data[data$cv5f == f, ]
      sampled_data_train <- data[!data$cv5f == f, ]
      sampled_data_TEST=data[!data$cv5f==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      
      
      if(admin==2){
        
        
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = 2,
                                # model = "bym2",
                                aggregation = T)
        
        
      }else{
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                ...
                                )
      }
      
      
    }
    
    
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      # sampled_data_train=data[data$cv_within==f,]
      # sampled_data_TEST=data[data$cv_within==f,]
      # 
      sampled_data_train <- data[!data$cv_within == f, ]
      sampled_data_TEST=data[!data$cv_within==f,]
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                X=XX,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
      
      
      
    }
  }

    end_time <- proc.time()
    execution_time <- end_time - start_time
    
    
    res=list(
      funit=funit,
      fdirect0=fdirect0,
      fdirect1=fdirect1,
      fdirect2=fdirect2,
      para=list(nfold=nfold,
                nCluster=nCluster,
                type=type,
                time=execution_time)
      
    )
  
  return(res)
}


#      sampled_data_TEST <- data[data$cv5f == f, ]

cv.unit=function(data,X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info,hyper=NULL,pc.u=1,pc.alpha=0.01, ...){
  
  
  
  start_time <- proc.time()
  
  
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      
   
      sampled_data_train <- data[data$cv5f == f, ]
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      # fdirect2[[f]] <- directEST(
      #   data = sampled_data_TEST,
      #   cluster.info = cluster.info,
      #   admin = 2,
      #   aggregation = F,
      #   var.fix = T
      # )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
    }
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      sampled_data_train=data[data$cv_within==f,]
      sampled_data_TEST=data[data$cv_within==f,]
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      # 
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      # fdirect2[[f]] <- directEST(
      #   data = sampled_data_TEST,
      #   cluster.info = cluster.info,
      #   admin = 2,
      #   aggregation = F,
      #   var.fix = T
      #   
      # )
      # 
      # 
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    
    
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      # fdirect2[[f]] <- directEST(
      #   data = sampled_data_TEST,
      #   cluster.info = cluster.info,
      #   admin = 2,
      #   aggregation = F,
      #   var.fix = T
      # )
      # 
      # 
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit$inla=NULL
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
      }
      
      
      
      
      
      
    }
    
  }
  
  
  
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              hyper=hyper,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  
  return(res)
}
cv.fh=function(data, X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info , ...){
  start_time <- proc.time()
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      print("here")
      sampled_data_train <- data[data$cv5f == f, ]
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      # 
      # 
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # 
      # # Compute admin 2 direct estimates on test data
      # fdirect2[[f]] <- directEST(
      #   data = sampled_data_TEST,
      #   cluster.info = cluster.info,
      #   admin = 2,
      #   aggregation = F
      # )
      # 
      
      if(admin==2){
        
        
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = 2,
                                # model = "bym2",
                                aggregation = T)
        
        
      }else{
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                ...
        )
      }
      
      
    }
    
    
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      sampled_data_train=data[data$cv_within==f,]
      sampled_data_TEST=data[data$cv_within==f,]
      # 
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      # fdirect2[[f]] <- directEST(
      #   data = sampled_data_TEST,
      #   cluster.info = cluster.info,
      #   admin = 2,
      #   aggregation = F
      # )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                X=XX,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
      
      
      
    }
  }
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  return(res)
}








#  buffer    sampled_data_train <- data[!data$cv5f == f, ]

cv.unit=function(data,X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info,hyper=NULL,pc.u=1,pc.alpha=0.01, ...){
  
  
  
  start_time <- proc.time()
  
  
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      
      holdout <- c(f, ((f - 2) %% nfold) + 1)  # f and (f-1) with wrap
      sampled_data_train <- data[ !(data$cv5f %in% holdout), ]
      
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
    }
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      holdout <- c(f, ((f - 2) %% nfold) + 1)  # f and (f-1) with wrap
      sampled_data_train <- data[ !(data$cv_within %in% holdout), ]
      
      # sampled_data_train=data[!data$cv_within==f,]
      sampled_data_TEST=data[data$cv_within==f,]
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      # 
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
        
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    
    
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit$inla=NULL
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
      }
      
      
      
      
      
      
    }
    
  }
  
  
  
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              hyper=hyper,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  
  return(res)
}
cv.fh=function(data, X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info , ...){
  start_time <- proc.time()
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      print("here")
      
      holdout <- c(f, ((f - 2) %% nfold) + 1)  # f and (f-1) with wrap
      sampled_data_train <- data[ !(data$cv5f %in% holdout), ]
      
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      # 
      # 
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        var.fix = T,
        
        aggregation = F
      )
      
      
      if(admin==2){
        
        
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = 2,
                                # model = "bym2",
                                var.fix = T,
                                aggregation = T)
        
        
      }else{
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                var.fix = T,
                                ...
        )
      }
      
      
    }
    
    
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      
      holdout <- c(f, ((f - 2) %% nfold) + 1)  # f and (f-1) with wrap
      sampled_data_train <- data[ !(data$cv_within %in% holdout), ]
      sampled_data_TEST=data[data$cv_within==f,]
      # 
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        var.fix = T,
        
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                var.fix = T,
                                
                                aggregation = T)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                X=XX,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,

                                var.fix = T,

                                ...)
        
      }
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
      
      
      
    }
  }
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  return(res)
}


#  normal    sampled_data_train <- data[!data$cv5f == f, ]

cv.unit=function(data,X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info,hyper=NULL,pc.u=1,pc.alpha=0.01, ...){
  
  
  
  start_time <- proc.time()
  
  
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      
      sampled_data_train <- data[!data$cv5f == f, ]
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        # admin.info = admin.info,
        aggregation = F,
        var.fix = T
      )
   
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   control.inla = list(cmin = 0),
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         control.inla = list(cmin = 0),
                                         
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
    }
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      sampled_data_train=data[!data$cv_within==f,]
      sampled_data_TEST=data[data$cv_within==f,]
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      # 
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T

      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   # model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   control.inla = list(cmin = 0),
                                   
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit[[f]]$inla=funit$inla$waic$waic
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         # model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         control.inla = list(cmin = 0),
                                         
                                         ...
        )
        funit[[f]]$inla=funit$inla$waic$waic
        
      }
      
      
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    
    
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      
      
      if(is.null(hyper)){
        funit[[f]] <- clusterModel(data=sampled_data_train,
                                   X=XX,
                                   cluster.info= cluster.info,
                                   admin.info = admin.info,
                                   model = "bym2",
                                   stratification =F,
                                   admin = admin,
                                   aggregation =TRUE,
                                   CI = 0.95,
                                   pc.alpha =pc.alpha ,
                                   pc.u =pc.u,
                                   ...
                                   # hyper=hyper,
                                   # inla.include=FALSE,
                                   # samp.include=FALSE
        )
        funit$inla=NULL
        funit$samp=NULL
      }else{
        
        # Fit models on training data
        funit[[f]] <- clusterModel_hyper(data=sampled_data_train,
                                         X=XX,
                                         cluster.info= cluster.info,
                                         admin.info = admin.info,
                                         model = "bym2",
                                         stratification =F,
                                         admin = admin,
                                         aggregation =TRUE,
                                         CI = 0.95,
                                         hyper=hyper,
                                         inla.include=FALSE,
                                         samp.include=FALSE,
                                         ...
        )
      }
      
      
      
      
      
      
    }
    
  }
  
  
  
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              hyper=hyper,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  
  return(res)
}
cv.fh=function(data, X=NULL,nfold=2,type=c("cluster","household","thinning"),rerun=FALSE,nCluster=NULL,admin=2,admin.info,cluster.info , ...){
  start_time <- proc.time()
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  
  funit <- fdirect0<-fdirect1<-fdirect2 <- vector("list", nfold)
  
  if(type=="cluster"){
    
    if(rerun){
      # Create stratified k-fold splits for clusters
      foldsls <- list()
      nh <- nCluster
      for (i in 1:length(unique(full$NAME_1))) {
        folds <- cut(seq(1, nh[i]), breaks = nfold, labels = FALSE)
        shuffled_indices <- sample(1:nh[i])
        foldsls[[i]] <- folds[shuffled_indices]
      }
      
      # Assign folds to clusters and merge with data
      ppssrs$fold$cv5f <- unlist(foldsls)
      data$cv5f <- NULL
      data <- left_join(data, ppssrs$fold, by = "cluster")
    }
    
    for (f in 1:nfold) {
      print("here")
      sampled_data_train <- data[!data$cv5f == f, ]
      sampled_data_TEST <- data[data$cv5f == f, ]
      # sampled_data_train <- data[!data$cv5f == f, ]
      # sampled_data_TEST=data[!data$cv5f==f,]
      # 
      # 
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )


      if(admin==2){
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                var.fix = T,
                                control.inla = list(cmin = 0),
                                
                                ...
        )
        
        
      }else{
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                var.fix = T,
                                
                                control.inla = list(cmin = 0),
                                
                                ...
        )
      }
      
      
    }
    
    
    
    
  }else if(type=="household"){
    
    
    if(rerun){
      
      
      # Initialize cross-validation folds within each cluster
      data$cv_within <- NA
      for (cc in unique(data$cluster)) {
        sub <- which(data$cluster == cc)
        shuffled_sub <- sample(sub)  # Randomly shuffle indices
        data$cv_within[shuffled_sub] <- (1:length(sub) %% nfold) + 1
      }
      
      
      
      
    }
    for (f in 1:nfold) {
      
      sampled_data_train=data[!data$cv_within==f,]
      sampled_data_TEST=data[data$cv_within==f,]
      # 
      # sampled_data_train <- data[!data$cv_within == f, ]
      # sampled_data_TEST=data[!data$cv_within==f,]
      
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F,
        var.fix = T
      )
      if(admin==2){
        # Fit models on training data
        
        funit[[f]] <- fhModel(  subset(sampled_data_train),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                X=XX,
                                var.fix = T,
                                control.inla = list(cmin = 0),
                                
                                ...
        )
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                X=XX,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                control.inla = list(cmin = 0),
                                var.fix = T,
                                
                                ...)
        
      }
      
      
      
      
    }
    
    
    
  }else if(type=="thinning"){
    
    if(rerun){
      sampled_data_thin=thinning(data,cluster.info,eps=1/2)
    }
    for (f in 1:nfold) {# can only do n=2 now,......
      
      if(rerun){
        sampled_data_train=as.data.frame(sampled_data_thin[[f]])
        sampled_data_TEST <- as.data.frame(sampled_data_thin[[ifelse(f == 1, 2, 1)]])
      } else{
        
        sampled_data_train=data[!data$cvthin==f,]
        sampled_data_TEST=data[data$cvthin==f,]
        
        
      }
      # Compute admin 0 direct estimates on test data
      fdirect0[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 0,
        aggregation = F
      )
      # Compute admin 1 direct estimates on test data
      fdirect1[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 1,
        # admin.info = admin.info,
        aggregation = F
      )
      
      # Compute admin 2 direct estimates on test data
      fdirect2[[f]] <- directEST(
        data = sampled_data_TEST,
        cluster.info = cluster.info,
        admin = 2,
        aggregation = F
      )
      if(admin==2){
        # Fit models on training data
        dd<- directEST(
          data = sampled_data_train,
          cluster.info = cluster.info,
          admin = 2,
          aggregation = F
        )
        bad_admin2 <- subset(dd$res.admin2, direct.var < 1e-30)$admin2.name.full
        # identify clusters in these regions
        bad_clusters <- subset(cluster.info$data, admin2.name.full %in% bad_admin2)$cluster
        # Run FH model without these clusters
        
        
        funit[[f]] <- fhModel(  subset(sampled_data_train, !cluster %in% bad_clusters),
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }else{
        funit[[f]] <- fhModel(  sampled_data_train,
                                cluster.info = cluster.info,
                                admin.info = admin.info,
                                admin = admin,
                                # model = "bym2",
                                aggregation = T,
                                ...)
        
      }
      
      
      
      
      
      
      
    }
  }
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  
  
  res=list(
    funit=funit,
    fdirect0=fdirect0,
    fdirect1=fdirect1,
    fdirect2=fdirect2,
    para=list(nfold=nfold,
              nCluster=nCluster,
              type=type,
              time=execution_time)
    
  )
  
  return(res)
}



loao.unit <- function(data, X=NULL, modelres,admin,hyper=NA, cluster.info = cluster.info, admin.info1 = admin.info1,pc.u=1,pc.alpha=0.01) {
  start_time <- proc.time()
  # Initialize the result structure
  # modelres <- badmodel1[[ii]] # just use the frame
  if(is.null(X)){
    XX=NULL
  }else{
    XX=X
  }
  admin.info=admin.info1
  
  modelres$res.admin1[,] <- NA
  modelres$agg.natl[,] <- NA
  modelres$admin1_post[,] <- NA
  modelres$nation_post[,] <- NA
  modelres$samp <- NA
  
  # Get unique regions to loop over
  regions <- sort(unique(data$v024))
  
  # Set up parallel backend
  no_cores <- detectCores() - 3  # Leave one core free for system tasks
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  # Export required functions and variables to each worker
  clusterExport(cl, varlist = c("clusterModel", "modelres", "admin.info1"))#,"XX","XX1"  "clusterModel_forloao","clusterModel_hyper"
  
  
  # Run each region in parallel
  parallel_results <- foreach(i = 1:length(unique(full$NAME_1)), .packages = c("INLA", "dplyr","matrixStats")) %dopar% {
    region <- regions[i]
    print(region)  # This will only print on the worker nodes' logs
    
    data1 <- data[data$v024 != region, ]
    if(!is.null(XX)){
      XX1=XX[XX$admin1.name != region, ]
    }else{
      XX1=NULL
    }
      clm <- clusterModel(
        data = data1,
        X=XX1,
        # XFULL =XX,
        cluster.info = cluster.info,
        admin.info = admin.info1,
        model = "bym2",
        stratification = FALSE,
        admin = 1,
        aggregation = TRUE,
        CI = 0.95,
        pc.alpha =pc.alpha ,
        pc.u =pc.u
      )
      clm$inla=NULL
      clm$samp=NULL

    
    domain_names <- attr(clm, "domain.names")
    locations <- grep(paste0("^",region), domain_names)
    
    # Return the relevant part of the result for this region
    list(
      res.admin1 = clm$res.admin1[i,],
      admin1_post = clm$admin1_post[, i]
    )
    
    
  }
  
  # Stop the parallel backend
  stopCluster(cl)
  
  # Collect results back into modelres
  for (i in 1:length(unique(full$NAME_1))) {
    region <- regions[i]
    domain_names <- attr(modelres, "domain.names")
    locations <- grep(paste0("^",region), domain_names)
    
    modelres$res.admin1[i, ] <- parallel_results[[i]]$res.admin1
    modelres$admin1_post[, i] <- parallel_results[[i]]$admin1_post

    
  }
  
  # Finalize the nation-level aggregation
  admin.info=admin.info1
  draw.all <- modelres$admin1_post
  modelres$nation_post <- draw.all %*% admin.info$data$population/ sum(admin.info$data$population)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  
  print("finishing model")
  end_time <- proc.time()
  execution_time <- end_time - start_time
  

  
  # Fit models on training data
  funit <- modelres

  
  # res=list(
  #   funit=funit,
  #   para=list(nfold=nfold,time=execution_time)
  #   
  # )
  # 
  # 
  return(modelres)
  
  
}


loao.fh<- function(data, modelres,admin, cluster.info = cluster.info, admin.info1 = admin.info1,pc.u=1,pc.alpha=0.01) {
  start_time <- proc.time()
  # Initialize the result structure
  
  modelres$res.admin1[,] <- NA
  modelres$agg.natl[,] <- NA
  modelres$admin1_post[,] <- NA
  modelres$nation_post[,] <- NA
  modelres$samp <- NA
  
  # Get unique regions to loop over
  regions <- sort(unique(data$v024))
  
  # Set up parallel backend
  no_cores <- detectCores() - 3  # Leave one core free for system tasks
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  # Export required functions and variables to each worker
  clusterExport(cl, varlist = c("directEST","fhModel" ,"modelres", "admin.info1"))
  
  
  # Run each region in parallel
  parallel_results <- foreach(i = 1:length(unique(full$NAME_1)), .packages = c("INLA", "dplyr","matrixStats")) %dopar% {
    region <- regions[i]
    print(region)  # This will only print on the worker nodes' logs
    
    data1 <- data[data$v024 != region, ]
    clm<- fhModel( data1,
                    cluster.info = cluster.info,
                    admin.info = admin.info1,
                    admin = 1,
                    model = "bym2",
                    aggregation = T,
                   ,pc.u=pc.u,pc.alpha=pc.alpha)
    
    
    domain_names <- attr(clm, "domain.names")
    locations <- grep(paste0("^",region), domain_names)
    
    # Return the relevant part of the result for this region
    list(res.admin1 = clm$res.admin1[clm$res.admin1$admin1.name==region,],
         admin1_post = clm$admin1_post[,locations ]
       
    )
    
    
  }
  
  # Stop the parallel backend
  stopCluster(cl)
  
  # Collect results back into modelres
  for (i in 1:length(unique(full$NAME_1))) {
    region <- regions[i]
    domain_names <- attr(modelres, "domain.names")
    locations <- grep(paste0("^",region), domain_names)
    modelres$res.admin1[i, ] <- parallel_results[[i]]$res.admin1
    modelres$admin1_post[, i] <- parallel_results[[i]]$admin1_post

  }
  # Finalize the nation-level aggregation
  draw.all <- modelres$admin1_post
  modelres$nation_post <- draw.all %*% admin.info1$data$population/ sum(admin.info1$data$population)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  
  print("finishing model")
  end_time <- proc.time()
  execution_time <- end_time - start_time
  


  
  return(modelres)
  
  
}
