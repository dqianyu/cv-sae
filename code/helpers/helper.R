


select_top_clusters_by_EA_DHS <- function(pop_cluster_set, DHSFACT) {
  library(dplyr)
  
  # 1) desired number of EAs to keep per admin1
  fac <- DHSFACT %>%
    transmute(
      admin1.name,
      EA_DHS
    )
  
  # 2) compute bounded keep-count per admin1
  thr <- pop_cluster_set %>%
    transmute(admin1.name = NAME_1, population) %>%
    left_join(fac, by = "admin1.name") %>%
    group_by(admin1.name) %>%
    summarise(
      EA_DHS  = first(EA_DHS),
      n_total = n(),
      
      # If EA_DHS is missing, choose a default. Common choices:
      # - keep all: n_total
      # - keep none: 0
      # Below uses keep all if missing.
      EA_keep_raw = if_else(is.na(EA_DHS), as.numeric(n_total), as.numeric(EA_DHS)),
      
      EA_keep = pmax(0L, pmin(n_total, as.integer(round(EA_keep_raw)))),
      
      .groups = "drop"
    )
  
  # 3) keep top EA_keep clusters by population within each admin1
  kept <- pop_cluster_set %>%
    mutate(admin1.name = NAME_1) %>%
    left_join(thr %>% select(admin1.name, EA_keep), by = "admin1.name") %>%
    group_by(admin1.name) %>%
    arrange(desc(population), .by_group = TRUE) %>%
    mutate(rn = row_number()) %>%
    filter(rn <= EA_keep) %>%
    ungroup() %>%
    select(-rn)
  
  list(thr = thr, kept = kept)
}



getBYM2_rst=function(Amat=Amat,tau=tau,phi=phi){
  
  sim_icar<- SUMMER::rst(n=1, type = "s", Amat =Amat,scale.model = T)
  sim_iid <- MASS::mvrnorm(1, mu = rep(0, dim(Amat)[1]), Sigma = diag(dim(Amat)[1]))
  # tau=1
  # phi=1/2
  b = 1/sqrt(tau) * ( sqrt(phi)*sim_icar + sqrt(1-phi)*sim_iid )
  return(list(b=b,sim_icar=sim_icar,sim_iid=sim_iid))
}



################################################################################
#simulating data 
################################################################################
getFull<-function(temp=temp,p.eta=p.eta,rho=rho, population=population){
  
  tp=p.eta
  tp$a = tp$p.eta * (1-rho)/rho
  tp$b = (tp$p.eta * rho - tp$p.eta - rho + 1)/rho
  
 
  temp=temp%>%group_by(NAME_1)%>%
    mutate(., Nh = n())%>%ungroup()
  
  temp=left_join(temp,tp, by="NAME_1")
  temp$population=population # round(temp$population) true pop
  
  temp$p = rbeta( dim(temp)[1], temp$a, temp$b)
  temp$y = rbinom( dim(temp)[1] ,temp$population,temp$p)
  
  full=temp[,c("cluster","population","NAME_1","NAME_2","Nh","p.eta","a","b","y","p")]
  
  full=full %>% group_by(NAME_1)%>%mutate(eh=sum(population))%>%mutate(selectprob=population/eh)%>%ungroup()
  full$admin2.name.full=paste0(full$NAME_1,"_",full$NAME_2)
  full=full %>% group_by(admin2.name.full)%>%mutate(eh2=sum(population))%>%ungroup()
  
  # full$cluster=1:dim(full)[1]
  return(full)
}


getFull2<-function(temp=temp,p.eta=p.eta,rho=rho, population=population){
  
  tp=p.eta
  tp$a = tp$p.eta * (1-rho)/rho
  tp$b = (tp$p.eta * rho - tp$p.eta - rho + 1)/rho
  
  
  
  temp=left_join(temp,tp, by=c("NAME_1", "NAME_2"))
  temp$population=population # round(temp$population) true pop
  
  temp$p = rbeta(dim(temp)[1], temp$a, temp$b)
  temp$y = rbinom(dim(temp)[1],temp$population,temp$p)
  temp=temp%>%group_by(NAME_1)%>%
    mutate(., Nh = n())%>%ungroup()
  
  full=temp[,c("cluster","population","NAME_1","NAME_2","Nh","p.eta","a","b","y","p")]
  
  full=full %>% group_by(NAME_1)%>%mutate(eh=sum(population))%>%mutate(selectprob=population/eh)%>%ungroup()
  full$admin2.name.full=paste0(full$NAME_1,"_",full$NAME_2)
  full=full %>% group_by(admin2.name.full)%>%mutate(eh2=sum(population))%>%ungroup()
  
  # full$cluster=1:dim(full)[1]
  return(full)
}

getTruth<-function(full=full){
  agg=full%>%
    group_by(NAME_1)%>%
    # mutate(r=weight/sum(weight))%>%
    mutate(pt= (((y/population)%*%population)/sum(population))[,1] )%>%
    mutate(ptmean= mean(p) )%>%
    mutate(ptse= var(p) )%>%
    mutate(dhat=1/( ptmean*( (ptmean*(1-ptmean))/ptse-1) + (1-ptmean)*((ptmean*(1-ptmean))/ptse-1) +1) )%>%
    
    # mutate(pt= ((p)%*%population)/sum(population) )%>%
    # mutate(pt= mean(p) )%>%
    ungroup()
  
  agg.t= agg%>% distinct(NAME_1, .keep_all = TRUE) %>%
    dplyr::select(admin1.name=NAME_1,mean=pt,population=eh, a=a,b=b,dhat=dhat) %>%
    dplyr::arrange(.,-desc(admin1.name))%>%
    mutate(d= 1/(a+b+1))
  
  
  agg2=full%>%
    group_by(admin2.name.full)%>%
    # mutate(r=weight/sum(weight))%>%
    mutate(pt= (((y/population)%*%population)/sum(population))[,1] )%>%
    mutate(ptmean= mean(p) )%>%
    mutate(ptse= var(p) )%>%
    mutate(dhat=1/( ptmean*( (ptmean*(1-ptmean))/ptse-1) + (1-ptmean)*((ptmean*(1-ptmean))/ptse-1) +1) )%>%
    
    # mutate(pt= ((p)%*%population)/sum(population) )%>%
    # mutate(pt= mean(p) )%>%
    ungroup()
  agg.t2= agg2%>% distinct(admin2.name.full, .keep_all = TRUE) %>%
    dplyr::select(admin1.name=NAME_1,admin2.name.full=admin2.name.full,mean=pt,population=eh, a=a,b=b,dhat=dhat) %>%
    dplyr::arrange(.,-desc(admin2.name.full))%>%
    mutate(d= 1/(a+b+1))
  
  
  
  truth= list(res.admin2=agg.t2,
              res.admin1=agg.t,
              agg.natl= data.frame(mean=weighted.mean(agg.t$mean, agg.t$population),
                                   upper=weighted.mean(agg.t$mean, agg.t$population),
                                   lower=weighted.mean(agg.t$mean, agg.t$population)) )
  
  # truth= list(res.admin1=agg.t,agg.natl=data.frame( mean=mean(full$p),
  #                                                   upper=mean(full$p),
  #                                                   lower=mean(full$p)
  #                                                   ) )
  
  
  truth$res.admin1$lower=truth$res.admin1$mean
  truth$res.admin1$upper=truth$res.admin1$mean
  truth$res.admin2$lower=truth$res.admin2$mean
  truth$res.admin2$upper=truth$res.admin2$mean
  
  truth$res.admin2=as.data.frame( truth$res.admin2)
  
  return(list(truth=truth, agg.t=agg.t))
}

getBernoulli=function(full=full){
  # nction to convert binomial to Bernoulli
  expand_binomial <- function(successes, trials) {
    c(rep(1, successes), rep(0, trials - successes))
  }
  
  
  # Applying the function to each row
  priorpred_bern<- mapply(expand_binomial, full$y, full$population, SIMPLIFY = FALSE)
  
  all_bernoulli_trials <- unlist(priorpred_bern)
  
  full_betabino<-data.frame(cluster=rep(full$cluster,full$population),
                            # weight= rep(sampled_data$weight,sampled_data$Nh),
                            value=all_bernoulli_trials,
                            NAME_1=rep(full$NAME_1,full$population ),
                            NAME_2=rep(full$NAME_2,full$population ),
                            admin2.name.full=rep(full$admin2.name.full,full$population ),
                            population=rep(full$population,full$population ),
                            y=rep(full$y,full$population ),
                            p=rep(full$p,full$population ),
                            eh=rep(full$eh,full$population ),
                            Nh=rep(full$Nh,full$population )#check!!!!!!
                            # householdID=modt$householdID,
                            # admin1.name=rep(priorpred$admin1.name,priorpred$n),
                            # strata= sample(c(rep("urban",948),rep("rural",949)))
                            # strata= rep(priorpred$strata,priorpred$n)
  )
  
  #add id in full data for sampling
  
  full_betabino=full_betabino%>%group_by(cluster)%>%mutate(id=1:n())%>%mutate(cluid= paste(cluster,id))%>%ungroup()
}



################################################################################
#sampling_2.Rmd
################################################################################

# Nh: number of clusters in admin 1
# nh: number of sampled cluster

pps_srs=function(n,n2,full, FOLD=5){
  ####2 stagesampling-- 1pps
  if(length(n) == 1){
    nh=rep(n,length(unique(full$NAME_1)))
  }else{
    nh = n
  }
  temp=data.frame(full%>%distinct(NAME_1,.keep_all = TRUE)%>%  select(NAME_1=NAME_1,Nh=Nh,selectprob=selectprob)) %>% arrange(NAME_1)
  cluster=list()

  for (i in 1:length(unique(full$NAME_1))) {
    tem=temp[i,]
    strata=tem$NAME_1
    Nh=tem$Nh
    nh[i]=min(nh[i],tem$Nh)

    clusterpool=full%>%filter(NAME_1 %in% strata )%>%select(cluster)#all clusters in this strata
    probabilities <- full[full$NAME_1==tem$NAME_1,"selectprob"]$selectprob

    # order= sample(1:Nh, nh[i], replace = FALSE) #srs
    # order <- sample(1:Nh, size = nh[i], replace = TRUE, prob = probabilities)
    # cluster[[i]]=clusterpool$cluster[order]

    #work on cluster id directly
    order <- sample(clusterpool$cluster, size = nh[i], replace =FALSE, prob = probabilities)

    cluster[[i]]=order

  }

  clusterlist=unlist(cluster)
  ####2 stagesampling-- 2srs

  id=list()
  cluid=list()

  for (i in 1:length(clusterlist)) {

    samplesize=full%>%filter(cluster==clusterlist[i])%>%select(population)%>% pull()%>% first()

    # id[[i]]= sample(1:samplesize, 30 , replace = FALSE)
    if (samplesize > n2) {
      id[[i]] <- sample(1:samplesize, min(n2, samplesize), replace = FALSE)
      cluid[[i]]<-paste(rep(clusterlist[i],min(n2, samplesize)),id[[i]])
    } else {
      id[[i]] <- sample(1:samplesize, samplesize, replace = FALSE)
      cluid[[i]]<-paste(rep(clusterlist[i],min(n2, samplesize)),id[[i]])

    }

  }

  idlist=unlist(id)
  cluidlist=unlist(cluid)

  # spliting: srs half cluster in each strata

  sub_cluster=list()
  for (i in 1:length(unique(full$NAME_1))) {
    sub_cluster[[i]]=sample(cluster[[i]], nh[i]/2, replace = FALSE)
  }
  split=unlist(sub_cluster)


  # 5-fold cv: creat 5 folds in each strata
  foldsls=list()

  for (i in 1:length(unique(full$NAME_1))) {
    folds <- cut(seq(1, nh[i]), breaks = FOLD, labels = FALSE)
    shuffled_indices <- sample(1:nh[i])
    foldsls[[i]]= folds[shuffled_indices]
  }

  fold=unlist(foldsls)
  fold=data.frame(cluster=clusterlist,cv5f=fold)

  return(list(cluidlist=cluidlist,nh=nh,split=split,fold=fold ))

  # return(list(cluidlist=cluidlist,nh=nh))

}

pps_srs <- function(n, n2, full, FOLD = 5) {
  # strata (admin1)
  strata <- sort(unique(full$NAME_1))
  
  # nh per stratum
  if (length(n) == 1) {
    nh <- rep(n, length(strata))
    names(nh) <- strata
  } else {
    if (!is.null(names(n))) {
      nh <- n[strata]
      if (any(is.na(nh))) stop("Named n is missing some NAME_1 levels.")
    } else {
      if (length(n) != length(strata)) {
        stop("If n is a vector, it must have length = number of strata (unique NAME_1), or be a named vector.")
      }
      nh <- n
      names(nh) <- strata
    }
  }
  
  # Nh per stratum (clusters available)
  Nh_tbl <- full %>%
    dplyr::count(NAME_1, name = "Nh") %>%
    dplyr::arrange(NAME_1)
  
  Nh_map <- setNames(Nh_tbl$Nh, Nh_tbl$NAME_1)
  
  # ---- Stage 1: PPS (WOR) sample clusters within each stratum ----
  clusters_by_stratum <- vector("list", length(strata))
  names(clusters_by_stratum) <- strata
  
  for (i in seq_along(strata)) {
    s <- strata[i]
    Nh <- Nh_map[[s]]
    
    nh[i] <- min(nh[i], Nh)
    
    pool <- full %>%
      dplyr::filter(NAME_1 == s) %>%
      dplyr::select(cluster, selectprob)
    
    w <- pool$selectprob
    w[is.na(w)] <- 0
    if (all(w <= 0)) w <- rep(1, length(w))
    
    clusters_by_stratum[[i]] <- sample(pool$cluster, size = nh[i], replace = FALSE, prob = w)
  }
  
  clusterlist <- unlist(clusters_by_stratum, use.names = FALSE)
  
  # ---- Stage 2: SRS (WOR) within each sampled cluster ----
  cluid <- vector("list", length(clusterlist))
  for (i in seq_along(clusterlist)) {
    clu <- clusterlist[i]
    m <- full %>% dplyr::filter(cluster == clu) %>% dplyr::pull(population) %>% .[1]
    take <- min(n2, m)  #min(max(n2,m/3), m) # min(max(n2,m/2), m) #min(n2, m) 
    ids <- sample.int(m, size = take, replace = FALSE)
    cluid[[i]] <- paste(clu, ids)
  }
  cluidlist <- unlist(cluid, use.names = FALSE)
  
  # ---- Split: sample ~half of sampled clusters within each stratum ----
  split_by_stratum <- lapply(seq_along(strata), function(i) {
    ss <- clusters_by_stratum[[i]]
    k <- floor(length(ss) / 2)     # safe if odd
    if (k <= 0) return(integer(0))
    sample(ss, size = k, replace = FALSE)
  })
  split <- unlist(split_by_stratum, use.names = FALSE)
  
  # ---- Fold assignment: FOLD folds within each stratum ----
  folds_by_stratum <- lapply(seq_along(strata), function(i) {
    m <- length(clusters_by_stratum[[i]])
    if (m == 0) return(integer(0))
    # balanced random assignment (works even if m < FOLD)
    sample(rep_len(seq_len(FOLD), m))
  })
  fold_vec <- unlist(folds_by_stratum, use.names = FALSE)
  fold <- data.frame(cluster = clusterlist, cv5f = fold_vec)
  
  return(list(
    cluidlist = cluidlist,
    nh        = unname(nh),
    split     = split,
    fold      = fold,
    clusterlist = clusterlist
  ))
}



getSample=function(cluidlist=ppssrs$cluidlist,full_betabino=full_betabino,split=ppssrs$split,fold=ppssrs$fold, n, n2){

  # cluidlist=ppssrs$cluidlist
  sampled_data=full_betabino %>% filter(.,cluid %in% cluidlist )

  # sampled_data$gjh=min(30,sampled_data$population)
  # sampled_data$gjh = n2
  # sampled_data$gjh[sampled_data$population < 30] <- sampled_data$population[sampled_data$population < 30]

  sampled_data$gjh <- pmin(n2, sampled_data$population)

  # sampled_data$nh=min(max(ppssrs$nh),sampled_data$Nh)
  ns <- aggregate(cluster~NAME_1, sampled_data, FUN = function(x){length(unique(x))})
  sampled_data$nh = ns$cluster[match(sampled_data$NAME_1, ns$NAME_1)]

  # sampled_data$nh[sampled_data$Nh < sampled_data$nh] = sampled_data$nh[sampled_data$Nh < sampled_data$nh]

  sampled_data$nh[sampled_data$Nh < sampled_data$nh] <- sampled_data$Nh[sampled_data$Nh < sampled_data$nh]


  sampled_data=sampled_data%>%mutate(weight=eh/(gjh*nh) )

  colnames(sampled_data)[colnames(sampled_data) == 'id'] <- 'householdID'
  sampled_data$strata= "Urban"

  #adding split
  sampled_data$split=ifelse(sampled_data$cluster %in%split,1,0 )
  #adding cv5f
  sampled_data=left_join(sampled_data,fold,by="cluster")


  return(sampled_data)
}



getSample <- function(
    cluidlist,
    full_betabino,
    split = NULL,   # optional: vector of cluster ids
    fold  = NULL    # optional: data.frame(cluster, cv5f)
) {
  stopifnot(!missing(cluidlist), !missing(full_betabino))

  # 1) Keep sampled units
  sampled_data <- full_betabino %>%
    dplyr::filter(cluid %in% cluidlist)

  # required columns
  needed <- c("cluid", "cluster", "NAME_1", "population", "eh")
  miss <- setdiff(needed, names(sampled_data))
  if (length(miss)) stop("full_betabino is missing columns: ", paste(miss, collapse = ", "))

  # 2) Realized stage-2 sample size per cluster (gjh)
  gjh_tbl <- sampled_data %>%
    dplyr::count(cluster, name = "gjh")

  # 3) Realized stage-1 sample size per stratum (nh = #sampled clusters in each admin1)
  nh_tbl <- sampled_data %>%
    dplyr::distinct(NAME_1, cluster) %>%
    dplyr::count(NAME_1, name = "nh")

  # 4) Join + compute weight
  sampled_data <- sampled_data %>%
    dplyr::left_join(gjh_tbl, by = "cluster") %>%
    dplyr::left_join(nh_tbl,  by = "NAME_1") %>%
    dplyr::mutate(
      weight = eh / (nh * gjh),
      strata = NAME_1          # <-- keep strata as admin1
    )

  # 5) Rename id -> householdID (if present)
  if ("id" %in% names(sampled_data)) {
    sampled_data <- sampled_data %>% dplyr::rename(householdID = id)
  }

  # 6) Add split indicator (optional)
  if (!is.null(split)) {
    sampled_data <- sampled_data %>%
      dplyr::mutate(split = as.integer(cluster %in% split))
  }

  # 7) Add cv fold (optional)
  if (!is.null(fold)) {
    if (!all(c("cluster", "cv5f") %in% names(fold))) {
      stop("fold must have columns: cluster, cv5f")
    }
    sampled_data <- sampled_data %>%
      dplyr::left_join(fold %>% dplyr::select(cluster, cv5f), by = "cluster")
  }

  sampled_data
}





# 
# data$v024
# data$strata


get_fold <- function(
    data,
    nfold = 5,
    strata = "v024"
) {
  
  # ---- helper: stratified cluster folds ----
  # assign_cluster_folds <- function(data, nfold, strata_var) {
  #   stopifnot(strata_var %in% names(data))
  #   data %>%
  #     distinct(cluster, .data[[strata_var]]) %>%
  #     group_by(.data[[strata_var]]) %>%
  #     mutate(cv5f = sample((seq_len(n()) - 1) %% nfold + 1)) %>%
  #     ungroup()
  # }
  
  assign_cluster_folds <- function(data, nfold, strata_var) {
    stopifnot(strata_var %in% names(data))
    
    strata_levels <- data %>% distinct(.data[[strata_var]]) %>% pull()
    
    folds_list <- lapply(seq_along(strata_levels), function(i) {
      shift <- (i - 1) %% nfold  # 0,1,2,3,4,0,1,2,3,4...
      data %>%
        filter(.data[[strata_var]] == strata_levels[i]) %>%
        distinct(cluster, .data[[strata_var]]) %>%
        mutate(cv5f = {
          n <- n()
          fold_seq <- ((seq_len(n) - 1 + shift) %% nfold) + 1
          sample(fold_seq)
        })
    })
    
    bind_rows(folds_list)
  }
  
  
  # ---- helper: within-cluster folds ----
  assign_within_cluster_folds <- function(data, nfold) {
    data %>%
      group_by(cluster) %>%
      mutate(cv_within = sample((seq_len(n()) - 1) %% nfold + 1)) %>%
      ungroup()
  }
  
  # ---- cluster-level folds ----
  folds_df <- assign_cluster_folds(data, nfold = nfold, strata_var = strata)
  data$cv5f <- NULL
  data <- left_join(data, folds_df, by = c("cluster", strata))
  
  # ---- household-level within-cluster folds ----
  data <- assign_within_cluster_folds(data, nfold = nfold)
  
  # ---- drop rows with NAs ----
  data <- data[rowSums(is.na(data)) == 0, ]
  
  return(data)
}

################################################################################
#converting results
################################################################################






get_long_CV1<-function(M, name, method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$funit
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin1)) return(NULL)
      rs <- funits[[f]]$res.admin1[, c("admin1.name","mean","sd"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- NA;
      rs
    }))
  }))
}


get_long_CV0<-function(M, name, method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$funit
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$agg.natl)) return(NULL)
      rs <- funits[[f]]$agg.natl[, c("mean","sd"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- NA;
      rs
    }))
  }))
}



get_long_CV_dir1<-function(M, name,method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$fdirect1
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin1)) return(NULL)
      rs <- funits[[f]]$res.admin1[, c("admin1.name", "direct.est", "direct.se"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- NA
      rs
    }))
  }))
}


get_long_CV_dir0<-function(M, name,method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$fdirect0
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.natl)) return(NULL)
      rs <- funits[[f]]$res.natl[, c("direct.est", "direct.se"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- NA
      rs
    }))
  }))
}


get_long_CV1_resplit<-function(M, name, method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$funit
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin1)) return(NULL)
      rs <- funits[[f]]$res.admin1[, c("admin1.name","mean","sd"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- i;
      rs
    }))
  }))
}



get_long_CV_dir1_resplit<-function(M, name,method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$fdirect1
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin1)) return(NULL)
      rs <- funits[[f]]$res.admin1[, c("admin1.name", "direct.est", "direct.se"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- i
      rs
    }))
  }))
}




################################################################################
#scoring functions
################################################################################

#national

oraclee0 <- function(S00, L10) {
  # S00 is a single numeric value (national truth)
  # L10 is a dataframe with columns: mean, sd, nn, model, fold, resplit
  
  # Calculate squared error for each row
  L10$se <- (L10$mean - S00)^2
  
  # Group by model and nn, calculate mean SE
  by_model_nn <- L10 %>%
    group_by(model, nn) %>%
    summarise(
      mean_se = mean(se, na.rm = TRUE),
      .groups = "drop"
    )
  
  return(by_model_nn)
}

externall0 <- function(S10, L10) {
  # S10 is a dataframe with columns: direct.est, direct.se, nn
  # L10 is a dataframe with columns: mean, sd, nn, model, fold, resplit
  
  # Join L10 with S10 by nn
  tem <- left_join(L10, S10, by = "nn")
  
  # Calculate squared error
  tem$se <- (tem$mean - tem$direct.est)^2
  
  # Group by model and nn
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score  = mean(se, na.rm = TRUE),
      method = "External",
      .groups = "drop"
    ) %>%
    dplyr::relocate(model, nn, score, method)
  
  return(by_model_nn)
}

doubledip0 <- function(D10, L10, method = "S") {
  # D10 is a dataframe with columns: direct.est, direct.se, nn
  # L10 is a dataframe with columns: mean, sd, nn, model, fold, resplit
  
  # Join and calculate squared error
  tem <- L10 %>%
    select(nn, model, mean) %>%  
    left_join(
      D10 %>% select(nn, direct.est),  
      by = "nn",
      keep = FALSE
    ) %>%
    mutate(se = (mean - direct.est)^2)
  
  # Summaries by model & nn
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

# dd_national <- doubledip0(D10, L10, method = "Double dip")
# loao_national <- doubledip0(O10, L10, method = "LOAO") 




#subntional 
oraclee1<-function(S0,L1){
  
  
  tem=left_join(L1,S0,by="admin1.name")
  
  tem$se=(tem$mean-tem$truth)^2
  
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se  = mean(se, na.rm = TRUE),
      wmean_se = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(se, population, na.rm = TRUE)
      else NA_real_,
      .groups = "drop"
    )
  by_model_nn
  
}

oraclee1_admin<-function(S0,L1){
  
  
  tem=left_join(L1,S0,by="admin1.name")
  
  tem$se=(tem$mean-tem$truth)^2
  

  tem
  
}


oraclelonghalf1<-function(S0,L2) {
  # prepare truth
  tr <- S0
  tr$population=1
  # join, compute squared error and weight
  lf <- L2 %>%
    select(admin1.name, model, fold, nn, method, estimate = mean) %>%
    left_join(tr, by = "admin1.name") %>%
    filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
    mutate(se = (estimate - truth)^2,
           wse = se * population)
  
  # population-weighted SE within each fold
  per_fold <- lf %>%
    group_by(model, method, nn, fold) %>%
    summarise(weighted_se = sum(wse) / sum(population), .groups = "drop")
  
  # average over folds
  by_model_iter <- per_fold %>%
    group_by(method,  nn, model) %>%
    summarise( wmean_se= mean(weighted_se),
               # score = "MSE2",
               #n_folds = n(),
               .groups = "drop") %>%
    arrange(model, method, nn,  wmean_se)
  
  # per_fold = per_fold,
  return(by_model_iter)
}

oraclelonghalf1_admin<-function(S0,L2) {
  # prepare truth
  tr <- S0
  tr$population=1
  # join, compute squared error and weight
  lf <- L2 %>%
    select(admin1.name, model, fold, nn, method, estimate = mean) %>%
    left_join(tr, by = "admin1.name") %>%
    filter(!is.na(estimate), !is.na(truth), !is.na(population)) %>%
    mutate(se = (estimate - truth)^2,
           wse = se * population)
  
  # population-weighted SE within each fold
  res <- lf %>%
    group_by(admin1.name,model, method, nn) %>%
    summarise(mse = mean(se), .groups = "drop")


  return(res)
}


externall1<-function(S1,L1,pop){
  
  tem=left_join(L1,S1,by=c("admin1.name","nn"))
  tem=left_join(tem,pop,by=c("admin1.name"))
  
  tem$se=(tem$mean-tem$direct.est)^2 #-tem$direct.se^2
  
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score   = mean(se, na.rm = TRUE),
      score_w = if_else(
        sum(population, na.rm = TRUE) > 0,
        weighted.mean(se, w = population, na.rm = TRUE),
        NA_real_
      ),
      method = "External",
      .groups = "drop"
    ) %>%dplyr::relocate(model, nn, score, score_w, method)
  by_model_nn
  
}
externall1_agg<-function(S1,L1,S0){
  S1$population=NULL
  tem=left_join(S1,L1,by=c("nn","admin1.name"))%>%
    left_join(S0,by=c("admin1.name"))
  
  # tem=left_join(L1,S1,by="admin1.name")
  # tem2=left_join(S0,S1,by="admin1.name")
  
  
  
  
  
  tem$tse=(tem$mean-tem$truth)^2
  tem$var=  tem$direct.se^2
  
  
  tem$se=(tem$mean-tem$direct.est)^2
  tem$bias1=(tem$truth-tem$direct.est)
  tem$bias2=(tem$truth-tem$mean)
  
  tem$est=tem$se- tem$bias1^2+  2*tem$bias2* tem$bias1 #
  
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se  = mean(est, na.rm = TRUE),
      wmean_se = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(est, population, na.rm = TRUE)
      else NA_real_,
      .groups = "drop"
    )
  
  
  by_model_nn
  
}

doubledip1<-function(D1,L1,pop,method="S"){
  
  
  tem <- L1 %>%
    select(admin1.name, nn,  model, mean) %>%  
    left_join(
      D1 %>% select(admin1.name, nn,  direct.est),  
      by = c("admin1.name", "nn"),
      keep = FALSE
    ) %>%
    mutate(se = (mean - direct.est)^2)
  tem=left_join(tem,pop,by=c("admin1.name"))
  
  # Summaries by model & nn
  by_model_nn <- tem %>%
    dplyr::group_by(model, nn) %>%
    dplyr::summarise(
      score  = mean(se, na.rm = TRUE),
      score_w = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(se, population, na.rm = TRUE)
      else NA_real_,
      method = method,
      .groups = "drop"
    )%>%
    dplyr::relocate(model, nn, score, score_w, method)
  
  
  by_model_nn
  
}

doubledip1_agg<-function(D1,L1,S0){
  
  D1$model=NULL
  tem=left_join(D1,L1,by=c("nn","admin1.name","fold"))%>%
    left_join(S0,by=c("admin1.name"))
  
  
  
  tem$tse=(tem$mean-tem$truth)^2
  tem$var=  tem$direct.se^2
  
  
  tem$se=(tem$mean-tem$direct.est)^2
  tem$bias1=(tem$truth-tem$direct.est)
  tem$bias2=(tem$truth-tem$mean)
  
  tem$est=tem$se- tem$bias1^2+  2*tem$bias2* tem$bias1 #
  
  
  
  # Summaries by model & nn
  by_model_nn <- tem %>%
    group_by(model, nn) %>%
    summarise(
      mean_se  = mean(est, na.rm = TRUE),
      wmean_se = if (sum(population, na.rm = TRUE) > 0)
        weighted.mean(est, population, na.rm = TRUE)
      else NA_real_,
      .groups = "drop"
    )
  
  by_model_nn
  
}



cvlong15f<-function(D2,L2 ,pop) {
  
  
  lf <- L2 %>%
    select(admin1.name, fold, nn, method, model, estimate = mean ,sd) %>%
    left_join(D2[,c("admin1.name","fold","nn","method","direct.est","model")], by = c("admin1.name","fold","nn","method","model"))%>%
    mutate(se = (estimate - direct.est)^2  )
  
  cov_by_grp <- lf %>%
    group_by(admin1.name, model, method, nn ) %>%
    summarise(
      # n   = n(),
      cov = mean((direct.est-mean(direct.est))*(estimate-mean(estimate))),
      #if (n() >= 2) stats::cov(direct.est, estimate, use = "complete.obs")* (n() - 1) /n()  else NA_real_,
      m.se= mean(se),   
      # var = var(direct.est),
      var=mean((direct.est - mean(direct.est))^2),
      .groups = "drop"
      
    )
  # cov_by_grp$n=NULL
  
  cov_by_grp$error=cov_by_grp$m.se + 2*cov_by_grp$cov  - cov_by_grp$var
  
  cov_by_grp=left_join(cov_by_grp,pop,by=c("admin1.name"))
  
  res <- cov_by_grp %>%
    group_by(model , method, nn) %>%
    summarise(
      score=mean(error),
      score_un=mean(m.se),
      
      score_w =weighted.mean(error, population, na.rm = TRUE),
      .groups = "drop")%>%
    dplyr::relocate(model, nn, score, score_w, score_un,method)
  
  
  
  return(res)
  
  
}




cvlong15f_cov<-function(D2,L2,SO ) {

  
  tr <- left_join(D2,S0, by=c("admin1.name"))
  tr$population=NULL
  tr$resplit=NULL
  lf <- L2%>%
    select(admin1.name, model,  fold, nn, method ,estimate = mean ) %>%
    left_join(tr, by = c("admin1.name","fold","nn","method","model"))%>%
    mutate(se = (estimate - direct.est)^2  ,
           bias1=truth-direct.est,
           bias2=truth-estimate,
           sq2=(truth-direct.est)^2,
           cov3=(estimate-truth)*(direct.est-truth)
    )
  
  
  cov_by_grp <- lf %>%
    group_by(admin1.name,model, method, nn ) %>%
    summarise(
      n   = n(),
      cov = if (n() >= 2) stats::cov(direct.est, estimate, use = "complete.obs")* (n() - 1) /n()  else NA_real_,
      # population = unique(population),
      cov = mean((direct.est-mean(direct.est))*(estimate-mean(estimate))),
      
      m.se=mean(se),
      # m.bias1=mean(bias1^2),
      # m.bias2=mean(bias1*bias2),
      m.bias1=mean(bias1)^2,
      m.bias2=mean(bias1)*mean(bias2),
      m.bias2_hat=mean(direct.est-estimate),
      
      m.sq2=mean(sq2),
      m.cov3=mean(cov3),
      var =mean((direct.est - mean(direct.est))^2), #mean(direct.est-mean(direct.est))^2,
      .groups = "drop"
      
    )
  cov_by_grp$n=NULL
  cov_by_grp$score=cov_by_grp$m.se  + 2*cov_by_grp$m.bias2 + 2*cov_by_grp$cov  - cov_by_grp$var-cov_by_grp$m.bias1
  
  # cov_by_grp$R=cov_by_grp$m.se/ (2*cov_by_grp$cov)
  cov_by_grp$population=1
  
  
  res <- cov_by_grp %>%
    group_by(model , method, nn) %>%
    summarise(score = sum(score) / sum(population), .groups = "drop")
  return(res)
  
  
}



cvlong15f_cov<-function(D2,L2,SO, rotate=FALSE ) {
  
  if(rotate==T){
    L2t=L2
    L2t$fold <- dplyr::recode(L2$fold, `1`=2L, `2`=3L, `3`=4L, `4`=5L, `5`=1L)
    L2=L2t
  }
  
  
  tr <- left_join(D2,S0, by=c("admin1.name"))
  tr$population=NULL
  tr$resplit=NULL
  lf <- L2%>%
    select(admin1.name, model,  fold, nn, method ,estimate = mean ) %>%
    left_join(tr, by = c("admin1.name","fold","nn","method","model"))%>%
    mutate(se = (estimate - direct.est)^2  ,
           bias1=truth-direct.est,
           bias2=truth-estimate,
           sq2=(truth-direct.est)^2,
           cov3=(estimate-truth)*(direct.est-truth)
    )
  
  
  cov_by_grp <- lf %>%
    group_by(admin1.name,model, method, nn ) %>%
    summarise(
      n   = n(),
      cov = if (n() >= 2) stats::cov(direct.est, estimate, use = "complete.obs")* (n() - 1) /n()  else NA_real_,
      line6 = mean((direct.est-mean(direct.est))*(estimate-mean(estimate))),
      m.se=mean(se),
      m.bias1=mean(bias1)^2,
      # line9=mean((mean(direct.est)-truth) *(mean(estimate)-truth)) ,
      line92=mean(bias1)*mean(bias2),
      # m.bias2_hat=mean(direct.est-estimate),
      # m.sq2=mean(sq2),
      line5=mean(cov3),
      var =mean((direct.est - mean(direct.est))^2), #mean(direct.est-mean(direct.est))^2,
      .groups = "drop"
      
    )
  cov_by_grp$n=NULL
  cov_by_grp$score=cov_by_grp$m.se  + 2*cov_by_grp$line92 + 2*cov_by_grp$line6  - cov_by_grp$var-cov_by_grp$m.bias1
  
  cov_by_grp$population=1
  
  
  res <- cov_by_grp %>%
    group_by(model , method, nn) %>%
    summarise(score = sum(score) / sum(population), .groups = "drop")
  return(res)
  
  
}


















get_oracle_diff<-function(oracle_long,models){
  
  add_diffs <- function(df, pairs, prefix = "") {
    d <- df
    if (is.character(pairs)) pairs <- list(pairs)  # allow c("M1","M4")
    
    for (p in pairs) {
      b <- p[1]; a <- p[2]
      if (all(c(a, b) %in% names(d))) {
        d[[paste0(prefix, "diff_", b, "_", a)]] <- d[[b]] - d[[a]]
      }
    }
    d
  }
  
  oracle_wide <- oracle_long %>%
    dplyr::filter(.data$model %in% models) %>%
    dplyr::mutate(model = factor(.data$model, levels = models)) %>%
    dplyr::select(nn, model, !!rlang::sym(truth_col)) %>%
    tidyr::pivot_wider(
      names_from = model,
      values_from = !!rlang::sym(truth_col),
      names_prefix = "T_"
    )
  keep_T    <- paste0("T_", models)
  present_T <- keep_T[keep_T %in% names(oracle_wide)]
  new_names <- sub("^T_", "", present_T)
  
  oracle_diffs <- oracle_wide %>%
    dplyr::rename(!!!rlang::set_names(present_T, new_names)) %>%  # FIX
    add_diffs(models, prefix = "truth_") %>%
    dplyr::select(nn, dplyr::starts_with("truth_diff_"))
  return(oracle_diffs)
}

# oracle_long_admin=oraclee1_admin(S0,L1)


oraclee1_admin<-function(S0,L1){
  
  
  tem=left_join(L1,S0,by="admin1.name")
  
  tem$se=(tem$mean-tem$truth)^2
  
  
  tem
  
}
oracle_diff_admin<- function(oracle_long_admin, models, prefix = "truth_") {
  
  w <- oracle_long_admin %>%
    dplyr::filter(.data$model %in% models) %>%
    dplyr::mutate(
      model = factor(.data$model, levels = models),
      se    = as.numeric(.data$se)
    ) %>%
    # make each (nn, admin1.name, model) unique (avoid list-cols in pivot_wider)
    dplyr::group_by(nn, admin1.name, model) %>%
    dplyr::summarise(se = mean(se, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from   = model,
      values_from  = se,
      names_prefix = "T_"
    )
  
  for (i in 2:length(models)) {
    b <- paste0("T_", models[i - 1])
    a <- paste0("T_", models[i])
    if (all(c(a, b) %in% names(w))) {
      w[[paste0(prefix, "diff_", models[i - 1], "_", models[i])]] <- w[[b]] - w[[a]]
    }
  }
  
  w %>% dplyr::select(nn, admin1.name, dplyr::starts_with(prefix))
}


# o_diff14_admin<-oracle_diff_admin(oracle_long_admin,models)



# o_diff14<-get_oracle_diff(oracle_long,models)

################################################################################
#PLOT functions
################################################################################





#' Pairwise oracle vs CV plot **per area**, one method only (cluster or household).
#' Like \code{make_pairwise_plots_from_oracle_2m} but each point is one area (and one nn),
#' with optional per-area bounds \code{bd}.
#'
#' @param D2 Direct estimates by fold (from 5-fold CV).
#' @param L2 Model estimates by fold (from 5-fold CV).
#' @param S0 Truth (admin, truth, population).
#' @param model_a,model_b Model pair (e.g. "M2", "M4").
#' @param method_keep One of "cluster" or "household".
#' @param bd Optional data frame with \code{admin_col}, \code{nn}, and \code{final} (half-width).
#'   E.g. from \code{get_bd_pair_by_area(..., method_keep)} then \code{filter(method == method_keep)} and use \code{final} as bd.
#' @param admin_col Admin area column name (e.g. \code{"admin1.name"}).
#' @return Single ggplot: x = oracle diff (b - a), y = CV diff (b - a), one point per (area, nn), with error bars if \code{bd} provided.
make_pairwise_plots_from_oracle_2m_by_area <- function(D2, L2, S0,
                                                      model_a = "M2", model_b = "M4",
                                                      method_keep = c("cluster", "household"),
                                                      bd = NULL,
                                                      admin_col = "admin1.name") {
  method_keep <- match.arg(method_keep)
  ac <- admin_col

  # lf: one row per (area, fold, nn, method, model) with se and truth for oracle
  tr <- dplyr::left_join(
    D2[, unique(c(ac, "fold", "nn", "method", "model", "direct.est"))],
    S0[, unique(c(ac, "truth"))],
    by = ac
  )
  lf <- L2 %>%
    dplyr::select(dplyr::all_of(ac), fold, nn, method, model, estimate = mean) %>%
    dplyr::left_join(
      tr,
      by = c(ac, "fold", "nn", "method", "model")
    ) %>%
    dplyr::mutate(
      se   = (estimate - direct.est)^2,
      se_o = (estimate - truth)^2
    )

  # Area-level CV "error" (same as in cvlong15f): m.se + 2*cov - var
  cov_by_grp <- lf %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(ac, "model", "method", "nn")))) %>%
    dplyr::summarise(
      m.se = mean(se, na.rm = TRUE),
      cov  = mean((direct.est - mean(direct.est)) * (estimate - mean(estimate)), na.rm = TRUE),
      var  = mean((direct.est - mean(direct.est))^2, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(error = m.se+2*cov )

  # CV diff per (area, nn) for the chosen method and model pair
  cv_diff <- cov_by_grp %>%
    dplyr::filter(.data$model %in% c(model_a, model_b), .data$method == method_keep) %>%
    tidyr::pivot_wider(
      id_cols = c(ac, "nn"),
      names_from  = model,
      values_from = error
    )
  if (!all(c(model_a, model_b) %in% names(cv_diff))) return(NULL)
  cv_diff <- cv_diff %>%
    dplyr::mutate(diff = .data[[model_b]] - .data[[model_a]]) %>%
    dplyr::select(dplyr::all_of(ac), nn, diff)

  # Oracle diff per (area, nn): mean (over folds) of (estimate - truth)^2, then b - a
  oracle_diff <- lf %>%
    dplyr::filter(.data$model %in% c(model_a, model_b), .data$method == method_keep) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(ac, "model", "nn")))) %>%
    dplyr::summarise(mean_se = mean(se_o, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(
      id_cols = c(ac, "nn"),
      names_from  = model,
      values_from = mean_se
    )
  if (!all(c(model_a, model_b) %in% names(oracle_diff))) return(NULL)
  oracle_diff <- oracle_diff %>%
    dplyr::mutate(truth_diff = .data[[model_b]] - .data[[model_a]]) %>%
    dplyr::select(dplyr::all_of(ac), nn, truth_diff)

  pd <- cv_diff %>%
    dplyr::inner_join(oracle_diff, by = c(ac, "nn")) %>%
    dplyr::filter(!is.na(diff), !is.na(truth_diff))

  if (nrow(pd) == 0) return(NULL)

  if (!is.null(bd) && nrow(bd) > 0 && "final" %in% names(bd)) {
    join_cols <- c(ac, "nn")
    bd_use <- bd
    if ("method" %in% names(bd)) bd_use <- bd_use %>% dplyr::filter(.data$method == method_keep)
    bd_use <- bd_use %>% dplyr::select(dplyr::all_of(join_cols), bd = final)
    pd <- pd %>% dplyr::left_join(bd_use, by = join_cols)
  } else {
    pd$bd <- NA_real_
  }

  lim_min <- min(pd$truth_diff, pd$diff - pd$bd, pd$diff + pd$bd, na.rm = TRUE)
  lim_max <- max(pd$truth_diff, pd$diff - pd$bd, pd$diff + pd$bd, na.rm = TRUE)
  rng <- lim_max - lim_min
  pad <- if (is.finite(rng) && rng > 0) 0.05 * rng else (abs(lim_max) * 0.05 + 1e-6)

  p <- ggplot2::ggplot(pd, ggplot2::aes(x = truth_diff, y = diff)) +
    ggplot2::geom_rect(xmin = 0, xmax = Inf, ymin = 0, ymax = Inf,
                       fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
    ggplot2::geom_rect(xmin = -Inf, xmax = 0, ymin = -Inf, ymax = 0,
                       fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "red")
  if (!all(is.na(pd$bd))) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = diff - bd, ymax = diff + bd),
      width = 0, alpha = 0.3, na.rm = TRUE
    )
  }
  p <- p +
    ggplot2::geom_point(alpha = 0.7) +
    ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(ac)), ncol = 5) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      x = paste0("oracle(", model_b, ") - oracle(", model_a, ")"),
      y = paste0("CV(", model_b, ") - CV(", model_a, ")")
    ) +
    ggplot2::coord_equal(
      xlim = c(lim_min - pad, lim_max + pad),
      ylim = c(lim_min - pad, lim_max + pad)
    ) +
    ggplot2::theme(legend.position = "none")
  p
}


make_pairwise_plots_from_oracle2 <- function(cv_long0,
                                             oracle_long,
                                             bd = NULL,
                                             truth_col   = c("se"),
                                             score_col   = c("error_civi", "m.se"),
                                             methods_keep = NULL,
                                             models_use  = c("M1", "M2", "M3", "M4"),
                                             admin_col   = NULL,
                                             highlight   = NULL,
                                             shapes      = c(1, 2, 17, 18, 15, 16, 3, 4),
                                             colors      = NULL) {
  
  truth_col <- match.arg(truth_col)
  score_col <- match.arg(score_col)
  if (is.null(methods_keep)) methods_keep <- unique(cv_long0$method)
  
  use_admin <- !is.null(admin_col)
  
  # ---- id columns for pivots ----
  cv_id_cols     <- if (use_admin) c("nn", "method", admin_col) else c("nn", "method")
  oracle_id_cols <- if (use_admin && admin_col %in% names(oracle_long)) c("nn", admin_col) else "nn"
  
  # ---- wide CV scores ----
  cv_wide <- cv_long0 %>%
    dplyr::filter(.data$model %in% models_use, .data$method %in% methods_keep) %>%
    dplyr::mutate(
      model  = factor(.data$model, levels = models_use),
      method = factor(.data$method, levels = methods_keep)
    ) %>%
    tidyr::pivot_wider(
      id_cols    = dplyr::all_of(cv_id_cols),
      names_from = model,
      values_from = score_col
    )
  
  # ---- wide oracle scores ----
  oracle_wide <- oracle_long %>%
    dplyr::filter(.data$model %in% models_use) %>%
    dplyr::mutate(model = factor(.data$model, levels = models_use)) %>%
    dplyr::select(dplyr::all_of(oracle_id_cols), model, !!rlang::sym(truth_col)) %>%
    tidyr::pivot_wider(
      id_cols     = dplyr::all_of(oracle_id_cols),
      names_from  = model,
      values_from = !!rlang::sym(truth_col),
      names_prefix = "T_"
    )
  
  # ---- difference helper ----
  add_diffs <- function(df, prefix = "") {
    has <- names(df); d <- df
    add_one <- function(a, b, name) if (all(c(a, b) %in% has)) d[[name]] <<- d[[b]] - d[[a]]
    add_one("M1", "M2", paste0(prefix, "diff_12"))
    add_one("M1", "M3", paste0(prefix, "diff_13"))
    add_one("M1", "M4", paste0(prefix, "diff_14"))
    d
  }
  
  cv_diffs <- add_diffs(cv_wide)
  
  keep_T    <- paste0("T_", models_use)
  present_T <- keep_T[keep_T %in% names(oracle_wide)]
  new_names <- sub("^T_", "", present_T)
  
  oracle_diffs <- oracle_wide %>%
    dplyr::rename(!!!rlang::set_names(present_T, new_names)) %>%
    add_diffs(prefix = "truth_") %>%
    dplyr::select(dplyr::all_of(oracle_id_cols), dplyr::starts_with("truth_diff_"))
  
  # ---- join CV and oracle ----
  join_key <- if (use_admin && admin_col %in% names(oracle_diffs)) c("nn", admin_col) else "nn"
  
  use <- cv_diffs %>%
    dplyr::left_join(oracle_diffs, by = join_key)
  
  # ---- admin grouping ----
  if (use_admin) {
    stopifnot(admin_col %in% names(use))
    if (!is.null(highlight)) {
      use <- use %>%
        dplyr::mutate(.admin_grp = ifelse(.data[[admin_col]] %in% highlight,
                                          .data[[admin_col]], "Other"))
    } else {
      use <- use %>%
        dplyr::mutate(.admin_grp = .data[[admin_col]])
    }
    use$.admin_grp <- factor(use$.admin_grp)
  }
  
  # ---- plotting helpers ----
  add_admin_layers <- function(p, pd) {
    if (!use_admin) return(p + ggplot2::geom_point(alpha = 0.6))
    
    grp_levels <- levels(pd$.admin_grp)
    n_grp      <- length(grp_levels)
    shp_vals   <- stats::setNames(shapes[seq_len(n_grp)], grp_levels)
    
    if (!is.null(highlight)) {
      p <- p +
        ggplot2::geom_point(
          data = dplyr::filter(pd, .admin_grp == "Other"),
          color = "grey75", size = 1.2, alpha = 0.5
        ) +
        ggplot2::geom_point(
          data = dplyr::filter(pd, .admin_grp != "Other"),
          ggplot2::aes(shape = .admin_grp, color = .admin_grp),
          size = 2, alpha = 0.8
        )
    } else {
      p <- p +
        ggplot2::geom_point(
          ggplot2::aes(shape = .admin_grp, color = .admin_grp),
          size = 2, alpha = 0.7
        )
    }
    
    p <- p + ggplot2::scale_shape_manual(values = shp_vals, name = admin_col)
    if (!is.null(colors)) {
      col_vals <- stats::setNames(colors[seq_len(n_grp)], grp_levels)
      p <- p + ggplot2::scale_color_manual(values = col_vals, name = admin_col)
    } else {
      p <- p + ggplot2::labs(color = admin_col)
    }
    p
  }
  
  make_plot_bd <- function(df, pcode, xlab_txt, ylab_txt, bd_df = NULL, bd_col = "final") {
    ycol <- paste0("diff_", pcode)
    xcol <- paste0("truth_diff_", pcode)
    if (!(ycol %in% names(df)) || !(xcol %in% names(df))) return(NULL)
    
    pd <- df %>%
      dplyr::transmute(
        method     = as.character(method),
        nn,
        diff       = .data[[ycol]],
        truth_diff = .data[[xcol]]
      )
    if (use_admin) pd$.admin_grp <- df$.admin_grp
    pd <- pd %>% dplyr::filter(!is.na(diff), !is.na(truth_diff))
    if (nrow(pd) == 0) return(NULL)
    
    if (!is.null(bd_df)) {
      pd <- pd %>%
        dplyr::left_join(
          bd_df %>% dplyr::transmute(method = as.character(method), nn, bd = .data[[bd_col]]),
          by = c("method", "nn")
        )
    } else {
      pd$bd <- NA_real_
    }
    
    y_lo <- ifelse(is.na(pd$bd), pd$diff, pd$diff - pd$bd)
    y_hi <- ifelse(is.na(pd$bd), pd$diff, pd$diff + pd$bd)
    lim_min <- min(pd$truth_diff, y_lo, na.rm = TRUE)
    lim_max <- max(pd$truth_diff, y_hi, na.rm = TRUE)
    rng <- lim_max - lim_min
    pad <- if (is.finite(rng) && rng > 0) 0.05 * rng else (abs(lim_max) * 0.05 + 1e-6)
    
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = truth_diff, y = diff)) +
      ggplot2::geom_rect(xmin = 0, xmax = Inf, ymin = 0, ymax = Inf,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_rect(xmin = -Inf, xmax = 0, ymin = -Inf, ymax = 0,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = diff - bd, ymax = diff + bd),
        width = 0, alpha = 0.2, na.rm = TRUE
      )
    
    p <- add_admin_layers(p, pd)
    
    p + ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::facet_grid(. ~ method) +
      ggplot2::theme_bw() +
      ggplot2::xlab(xlab_txt) + ggplot2::ylab(ylab_txt) +
      ggplot2::coord_equal(
        xlim = c(lim_min - pad, lim_max + pad),
        ylim = c(lim_min - pad, lim_max + pad)
      )
  }
  
  make_plot <- function(df, pcode, xlab_txt, ylab_txt) {
    ycol <- paste0("diff_", pcode)
    xcol <- paste0("truth_diff_", pcode)
    if (!(ycol %in% names(df)) || !(xcol %in% names(df))) return(NULL)
    
    sel_cols <- c("method", "nn", ycol, xcol)
    if (use_admin) sel_cols <- c(sel_cols, ".admin_grp")
    
    pd <- df %>%
      dplyr::select(dplyr::all_of(sel_cols)) %>%
      dplyr::rename(diff = !!ycol, truth_diff = !!xcol) %>%
      dplyr::filter(!is.na(diff), !is.na(truth_diff))
    if (nrow(pd) == 0) return(NULL)
    
    abs_max <- max(abs(pd$truth_diff), abs(pd$diff), na.rm = TRUE)
    pad     <- abs_max * 0.05
    
    p <- ggplot2::ggplot(pd, ggplot2::aes(x = truth_diff, y = diff)) +
      ggplot2::geom_rect(xmin = 0, xmax = Inf, ymin = 0, ymax = Inf,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_rect(xmin = -Inf, xmax = 0, ymin = -Inf, ymax = 0,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE)
    
    p <- add_admin_layers(p, pd)
    
    p + ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::facet_grid(. ~ method) +
      ggplot2::theme_bw() +
      ggplot2::xlab(xlab_txt) + ggplot2::ylab(ylab_txt) +
      ggplot2::coord_equal(
        xlim = c(-abs_max - pad, abs_max + pad),
        ylim = c(-abs_max - pad, abs_max + pad)
      )
  }
  
  # ---- build plot list ----
  if (!is.null(bd)) {
    plots <- list(
      make_plot_bd(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)", bd_df = bd[bd$diff == "12", ]),
      make_plot_bd(use, "13", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)", bd_df = bd[bd$diff == "13", ]),
      make_plot_bd(use, "14", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)", bd_df = bd[bd$diff == "14", ])
    )
  } else {
    plots <- list(
      make_plot(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)"),
      make_plot(use, "13", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)"),
      make_plot(use, "14", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)")
    )
  }
  
  if (length(unique(use$method)) == 1 & length(models_use) == 2) {
    use$method <- paste(models_use[2], "-", models_use[1])
    if (!is.null(bd)) {
      plots <- list(
        make_plot_bd(use, "12", "Oracle MSE Difference", "CV MSE Difference", bd_df = bd[bd$diff == "12", ]),
        make_plot_bd(use, "13", "Oracle MSE Difference", "CV MSE Difference", bd_df = bd[bd$diff == "13", ]),
        make_plot_bd(use, "14", "Oracle MSE Difference", "CV MSE Difference", bd_df = bd[bd$diff == "14", ])
      )
    } else {
      plots <- list(
        make_plot(use, "12", "Oracle MSE Difference", "CV MSE Difference"),
        make_plot(use, "13", "Oracle MSE Difference", "CV MSE Difference"),
        make_plot(use, "14", "Oracle MSE Difference", "CV MSE Difference")
      )
    }
  }
  
  plots <- Filter(Negate(is.null), plots)
  if (length(plots) == 0) stop("No valid model pairs found.")
  Reduce(`/`, plots)
}





make_pairwise_plots_from_oracle <- function(cv_long0,
                                            oracle_long,
                                            bd=NULL,
                                            truth_col = c("mean_se","wmean_se"),
                                            score_col = c("score","score_w","score_un","score_un_w"),
                                            methods_keep = NULL,
                                            models_use = c("M1","M2","M3","M4")) {
  truth_col <- match.arg(truth_col)
  score_col <- match.arg(score_col)

  if (is.null(methods_keep)) methods_keep <- unique(cv_long0$method)

  
  
  cv_wide <- cv_long0 %>%
    dplyr::filter(.data$model %in% models_use, .data$method %in% methods_keep) %>%
    dplyr::mutate(
      model  = factor(.data$model, levels = models_use),
      method = factor(.data$method, levels = methods_keep)
    ) %>%
    tidyr::pivot_wider(id_cols = c(nn, method), names_from = model, values_from = score_col)

  oracle_wide <- oracle_long %>%
    dplyr::filter(.data$model %in% models_use) %>%
    dplyr::mutate(model = factor(.data$model, levels = models_use)) %>%
    dplyr::select(nn, model, !!rlang::sym(truth_col)) %>%
    tidyr::pivot_wider(
      names_from = model,
      values_from = !!rlang::sym(truth_col),
      names_prefix = "T_"
    )

  add_diffs <- function(df, prefix = "") {
    has <- names(df); d <- df
    add_one <- function(a, b, name) if (all(c(a, b) %in% has)) d[[name]] <<- d[[b]] - d[[a]]

    # M1 vs others
    add_one("M1", "M2", paste0(prefix, "diff_12"))
    add_one("M1", "M3", paste0(prefix, "diff_13"))
    add_one("M1", "M4", paste0(prefix, "diff_14"))

    d
  }

  cv_diffs <- add_diffs(cv_wide)

  keep_T    <- paste0("T_", models_use)
  present_T <- keep_T[keep_T %in% names(oracle_wide)]
  new_names <- sub("^T_", "", present_T)

  oracle_diffs <- oracle_wide %>%
    dplyr::rename(!!!rlang::set_names(present_T, new_names)) %>%
    add_diffs(prefix = "truth_") %>%
    dplyr::select(nn, dplyr::starts_with("truth_diff_"))

  use <- cv_diffs %>%
    dplyr::left_join(oracle_diffs, by = "nn")

  
  make_plot_bd <- function(df, pcode, xlab_txt, ylab_txt, bd_df = NULL, bd_col = "final") {
    ycol <- paste0("diff_", pcode)
    xcol <- paste0("truth_diff_", pcode)
    if (!(ycol %in% names(df)) || !(xcol %in% names(df))) return(NULL)

    pd <- df %>%
      dplyr::transmute(
        method = as.character(method),
        nn,
        diff = .data[[ycol]],
        truth_diff = .data[[xcol]]
      ) %>%
      dplyr::filter(!is.na(diff), !is.na(truth_diff))

    if (nrow(pd) == 0) return(NULL)

    # join +/- band (bd) if provided
    if (!is.null(bd_df)) {
      pd <- pd %>%
        dplyr::left_join(
          bd_df %>%
            dplyr::transmute(method = as.character(method), nn, bd = .data[[bd_col]]),
          by = c("method", "nn")
        )
    } else {
      pd$bd <- NA_real_
    }

    # include errorbar extents in plot limits
    y_lo <- ifelse(is.na(pd$bd), pd$diff, pd$diff - pd$bd)
    y_hi <- ifelse(is.na(pd$bd), pd$diff, pd$diff + pd$bd)

    lim_min <- min(pd$truth_diff, y_lo, na.rm = TRUE)
    lim_max <- max(pd$truth_diff, y_hi, na.rm = TRUE)
    rng <- lim_max - lim_min
    pad <- if (is.finite(rng) && rng > 0) 0.05 * rng else (abs(lim_max) * 0.05 +1e-6)

    ggplot2::ggplot(pd, ggplot2::aes(x = truth_diff, y = diff)) +
      ggplot2::geom_rect(xmin = 0, xmax = Inf, ymin = 0, ymax = Inf,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_rect(xmin = -Inf, xmax = 0, ymin = -Inf, ymax = 0,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = diff - bd, ymax = diff + bd),
        width = 0, alpha = 0.2, na.rm = TRUE
      ) +
      ggplot2::geom_point(alpha = 0.6) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::facet_grid(. ~ method) +
      ggplot2::theme_bw() +
      ggplot2::xlab(xlab_txt) +
      ggplot2::ylab(ylab_txt) +
      ggplot2::coord_equal(
        xlim = c(lim_min - pad, lim_max + pad),
        ylim = c(lim_min - pad, lim_max + pad)
      )
  }

  make_plot <- function(df, pcode, xlab_txt, ylab_txt) {
    ycol <- paste0("diff_", pcode)
    xcol <- paste0("truth_diff_", pcode)
    if (!(ycol %in% names(df)) || !(xcol %in% names(df))) return(NULL)

    pd <- df %>%
      dplyr::select(method, nn, dplyr::all_of(ycol), dplyr::all_of(xcol)) %>%
      dplyr::rename(diff = !!ycol, truth_diff = !!xcol) %>%
      dplyr::filter(!is.na(diff) & !is.na(truth_diff))
    if (nrow(pd) == 0) return(NULL)

    lim_min <- min(pd$truth_diff, pd$diff, na.rm = TRUE)
    lim_max <- max(pd$truth_diff, pd$diff, na.rm = TRUE)
    rng <- lim_max - lim_min
    # pad <- if (is.finite(rng) && rng > 0) 0.05 * rng else (abs(lim_max) * 0.05 )
    abs_max <- max(abs(pd$truth_diff), abs(pd$diff), na.rm = TRUE)
    pad     <- abs_max * 0.05
    
    ggplot2::ggplot(pd, ggplot2::aes(x = truth_diff, y = diff)) +
      ggplot2::geom_rect(xmin = 0, xmax = Inf, ymin = 0, ymax = Inf,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_rect(xmin = -Inf, xmax = 0, ymin = -Inf, ymax = 0,
                         fill = "grey90", alpha = 0.1, inherit.aes = FALSE) +
      ggplot2::geom_point(alpha = 0.6) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::facet_grid(. ~ method) +
      ggplot2::theme_bw() +
      ggplot2::xlab(xlab_txt) +
      ggplot2::ylab(ylab_txt) +
      ggplot2::coord_equal(
        # xlim = c(lim_min - pad, lim_max + pad),
        # ylim = c(lim_min - pad, lim_max + pad)
        xlim = c(-abs_max - pad, abs_max + pad),
        ylim = c(-abs_max - pad, abs_max + pad)
      )
  }

  if(!is.null(bd)){
    plots <- list(
      make_plot_bd(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)", bd_df = bd[bd$diff=="12",]),
      make_plot_bd(use, "13", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)", bd_df = bd[bd$diff=="13",]),
      make_plot_bd(use, "14", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)", bd_df = bd[bd$diff=="14",])
    )
  } else {
    
    if(methods_keep=="LOAO"){
      plots <- list(
        make_plot(use, "12", "Oracle MSE Difference", "LOAO Score Difference"),
        make_plot(use, "13", "Oracle MSE Difference", "LOAO Score Difference"),
        make_plot(use, "14", "Oracle MSE Difference", "LOAO Score Difference")
      )
    }else{
    
    plots <- list(
      make_plot(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)"),
      make_plot(use, "13", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)"),
      make_plot(use, "14", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)")
    )
    }
  }
  
  
  
  if (length(unique(use$method))==1& length(models_use)==2){
    use$method=paste(models_use[2],"-", models_use[1])
    
    if(!is.null(bd)){
      
      
      plots <- list(
        make_plot_bd(use, "12", "Oracle MSE Difference", "CV Score Difference", bd_df = bd[bd$diff=="12",]),
        make_plot_bd(use, "13", "Oracle MSE Difference", "CV Score Difference", bd_df = bd[bd$diff=="13",]),
        make_plot_bd(use, "14", "Oracle MSE Difference", "CV Score Difference", bd_df = bd[bd$diff=="14",])
      )
    } else {
      if(methods_keep=="LOAO"){
        plots <- list(
          make_plot(use, "12", "Oracle MSE Difference", "LOAO Score Difference"),
          make_plot(use, "13", "Oracle MSE Difference", "LOAO Score Difference"),
          make_plot(use, "14", "Oracle MSE Difference", "LOAO Score Difference")
        )
      }else{
      
      plots <- list(
        make_plot(use, "12", "Oracle MSE Difference", "CV Score Difference"),
        make_plot(use, "13", "Oracle MSE Difference", "CV Score Difference"),
        make_plot(use, "14", "Oracle MSE Difference", "CV Score Difference")
      )
      }
    }
    
    
  }
  
  # if(!is.null(bd)){
  #   plots <- list(
  #     make_plot_bd(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)",bd_df = bd[bd$diff=="12",] ),
  #     make_plot_bd(use, "23", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)",bd_df = bd[bd$diff=="23",]),
  #     make_plot_bd(use, "34", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)",bd_df = bd[bd$diff=="34",],)
  #     
  #   )
  #   
  # }else{
  #   plots <- list(
  #     make_plot(use, "12", "oracle(M2)- oracle(M1)", "CV(M2)- CV(M1)"),
  #     make_plot(use, "23", "oracle(M3)- oracle(M1)", "CV(M3)- CV(M1)"),
  #     make_plot(use, "34", "oracle(M4)- oracle(M1)", "CV(M4)- CV(M1)")
  #     
  #   )
  # }
  
  plots <- Filter(Negate(is.null), plots)

  if (length(plots) == 0) stop("No valid model pairs found.")
  Reduce(`/`, plots)
}





















intervalPlot_one <- function(area, ...) {
  out <- intervalPlot(...)
  if (inherits(out, "ggplot")) {
    if ("admin1.name" %in% names(out$data)) {
      out$data <- subset(out$data, admin1.name %in% area)
    }
    return(out)
  }
  if (is.list(out)) {
    return(if (length(area) == 1) out[[area]] else out[area])
  }
  out
}

# intfull <- lapply(1:5, function(ii) {
#   
#   p <- intervalPlot_one(
#     "Rumphi",
#     admin = 1, compare = TRUE,
#     model = list(
#       "M4 cv-c1" = M4cluster[[ii]]$funit[[1]],
#       # "M4 cv-c2" = M4cluster[[ii]]$funit[[2]],
#       # "M4 cv-c3" = M4cluster[[ii]]$funit[[3]],
#       # "M4 cv-c4" = M4cluster[[ii]]$funit[[4]],
#       # "M4 cv-c5" = M4cluster[[ii]]$funit[[5]],
#       "truth"    = truth$truth,
#       "dir cv-c1"= M4cluster[[ii]]$fdirect1[[1]]
#       # "dir cv-c2"= M4cluster[[ii]]$fdirect1[[2]],
#       # "dir cv-c3"= M4cluster[[ii]]$fdirect1[[3]],
#       # "dir cv-c4"= M4cluster[[ii]]$fdirect1[[4]],
#       # "dir cv-c5"= M4cluster[[ii]]$fdirect1[[5]]
#     )
#   )
#   
#   p + scale_color_viridis_d()
#   
#   
# })

# intervalPlot_one("Chitipa", admin = 1, compare = TRUE,  model = list(M1 = M1, M2 = M2))






##plotting function from Gatesweb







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


