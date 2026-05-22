loao.unit <- function(data, X = NULL, modelres, admin,
                      hyper = NA, cluster.info, admin.info1,
                      pc.u = 1, pc.alpha = 0.01,model="bym2") {
  start_time <- proc.time()
  
  XX <- X
  
  # Initialize the result structure
  modelres$res.admin1[, ] <- NA
  modelres$agg.natl[, ] <- NA
  modelres$admin1_post[, ] <- NA
  modelres$nation_post[, ] <- NA
  modelres$samp <- NA
  
  # Use admin.info1 names as the canonical region list
  regions <- sort(unique(admin.info1$data$admin1.name))
  n_regions <- length(regions)
  
  # Build a lowercase lookup for matching against data$v024
  data_v024_lower <- tolower(as.character(data$v024))
  
  no_cores <- max(1, detectCores() - 3)
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  parallel_results <- foreach(
    i = 1:n_regions,
    .packages = c("INLA", "dplyr", "matrixStats"),
    .export = c("clusterModel")
  ) %dopar% {
    region <- regions[i]
    region_lower <- tolower(region)
    
    # Drop clusters in the held-out region (case-insensitive match)
    data1 <- data[tolower(as.character(data$v024)) != region_lower, ]
    
    if (!is.null(XX)) {
      XX1 <- XX[tolower(XX$admin1.name) != region_lower, ]
    } else {
      XX1 <- NULL
    }
    
    clm <- clusterModel(
      data = data1,
      X = XX1,
      cluster.info = cluster.info,
      admin.info = admin.info1,
      model = model,
      stratification = FALSE,
      admin = 1,
      aggregation = TRUE,
      CI = 0.95,
      pc.alpha = pc.alpha,
      pc.u = pc.u
    )
    
    # Match region in model output domain names
    domain_names <- attr(clm, "domain.names")
    loc <- which(tolower(domain_names) == region_lower)
    
    list(
      res.admin1 = clm$res.admin1[loc, ],
      admin1_post = clm$admin1_post[, loc]
    )
  }
  
  stopCluster(cl)
  
  # Collect results back into modelres
  domain_names <- attr(modelres, "domain.names")
  for (i in 1:n_regions) {
    region <- regions[i]
    loc <- which(tolower(domain_names) == tolower(region))
    
    modelres$res.admin1[loc, ] <- parallel_results[[i]]$res.admin1
    modelres$admin1_post[, loc] <- parallel_results[[i]]$admin1_post
  }
  
  # Nation-level aggregation
  draw.all <- modelres$admin1_post
  pop <- admin.info1$data$population
  modelres$nation_post <- draw.all %*% pop / sum(pop)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  print(paste("Finishing model. Time:", round(execution_time["elapsed"], 1), "sec"))
  
  return(modelres)
}

loao.fh <- function(data, modelres, admin,
                    cluster.info, admin.info1,
                    pc.u = 1, pc.alpha = 0.01) {
  start_time <- proc.time()
  
  # Initialize the result structure
  modelres$res.admin1[, ] <- NA
  modelres$agg.natl[, ] <- NA
  modelres$admin1_post[, ] <- NA
  modelres$nation_post[, ] <- NA
  modelres$samp <- NA
  
  # Get unique regions to loop over
  regions <- sort(unique(data$v024))
  n_regions <- length(regions)
  
  # Set up parallel backend (ensure at least 1 core)
  no_cores <- max(1, detectCores() - 3)
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  # Run each region in parallel — let foreach handle variable capture
  parallel_results <- foreach(
    i = 1:n_regions,
    .packages = c("INLA", "dplyr", "matrixStats"),
    .export = c("directEST", "fhModel")
  ) %dopar% {
    region <- regions[i]
    
    # Leave-one-area-out: drop held-out region
    data1 <- data[data$v024 != region, ]
    
    clm <- fhModel(
      data1,
      cluster.info = cluster.info,
      admin.info = admin.info1,
      admin = 1,
      model = "bym2",
      aggregation = TRUE,
      pc.u = pc.u,
      pc.alpha = pc.alpha
    )
    
    # Find the held-out region's position in the model output
    domain_names <- attr(clm, "domain.names")
    loc <- grep(paste0("^", region), domain_names)
    
    # Return only the held-out region's predictions
    list(
      res.admin1 = clm$res.admin1[clm$res.admin1$admin1.name == region, ],
      admin1_post = clm$admin1_post[, loc]
    )
  }
  
  # Stop the parallel backend
  stopCluster(cl)
  
  # Collect results back into modelres
  domain_names <- attr(modelres, "domain.names")
  for (i in 1:n_regions) {
    region <- regions[i]
    loc <- grep(paste0("^", region), domain_names)
    
    modelres$res.admin1[loc, ] <- parallel_results[[i]]$res.admin1
    modelres$admin1_post[, loc] <- parallel_results[[i]]$admin1_post
  }
  
  # Finalize the nation-level aggregation
  draw.all <- modelres$admin1_post
  pop <- admin.info1$data$population
  modelres$nation_post <- draw.all %*% pop / sum(pop)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  print(paste("Finishing model. Time:", round(execution_time["elapsed"], 1), "sec"))
  
  return(modelres)
}




loao.unit2 <- function(data, X = NULL, modelres, admin,
                       hyper = NA, cluster.info, admin.info2,
                       pc.u = 1, pc.alpha = 0.01) {
  start_time <- proc.time()
  XX <- X
  
  # Build a cluster-to-admin2 lookup (don't modify data)
  cl_lookup <- cluster.info$data[, c("cluster", "admin2.name.full")]
  # Map each row of data to its admin2 area via cluster ID
  data_admin2 <- cl_lookup$admin2.name.full[match(data$cluster, cl_lookup$cluster)]
  
  # Initialize
  modelres$res.admin2[, ] <- NA
  modelres$agg.natl[, ] <- NA
  modelres$admin2_post[, ] <- NA
  modelres$nation_post[, ] <- NA
  modelres$samp <- NA
  
  regions <- sort(unique(admin.info2$data$admin2.name.full))
  n_regions <- length(regions)
  
  no_cores <- max(1, detectCores() - 3)
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  parallel_results <- foreach(
    i = 1:n_regions,
    .packages = c("INLA", "dplyr", "matrixStats"),
    .export = c("clusterModel")
  ) %dopar% {
    region <- regions[i]
    region_lower <- tolower(region)
    
    # Drop clusters in the held-out admin2 area
    keep <- tolower(data_admin2) != region_lower
    data1 <- data[keep, ]
    
    if (!is.null(XX)) {
      XX1 <- XX[tolower(XX$admin2.name.full) != region_lower, ]
    } else {
      XX1 <- NULL
    }
    
    clm <- tryCatch(
      clusterModel(
        data = data1,
        X = XX1,
        cluster.info = cluster.info,
        admin.info = admin.info2,
        model = "bym2",
        stratification = FALSE,
        admin = 2,
        aggregation = TRUE,
        CI = 0.95,
        pc.alpha = pc.alpha,
        pc.u = pc.u
      ),
      error = function(e) { message("  Fold ", i, " (", region, ") failed: ", e$message); NULL }
    )
    
    if (is.null(clm)) return(NULL)
    
    domain_names <- attr(clm, "domain.names")
    loc <- which(tolower(domain_names) == region_lower)
    
    list(
      res.admin2 = clm$res.admin2[loc, ],
      admin2_post = clm$admin2_post[, loc]
    )
  }
  
  stopCluster(cl)
  
  # Collect results
  domain_names <- attr(modelres, "domain.names")
  for (i in 1:n_regions) {
    if (is.null(parallel_results[[i]])) next
    region <- regions[i]
    loc <- which(tolower(domain_names) == tolower(region))
    
    modelres$res.admin2[loc, ] <- parallel_results[[i]]$res.admin2
    modelres$admin2_post[, loc] <- parallel_results[[i]]$admin2_post
  }
  
  # Nation-level aggregation
  draw.all <- modelres$admin2_post
  pop <- admin.info2$data$population
  modelres$nation_post <- draw.all %*% pop / sum(pop)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  print(paste("Finishing model. Time:", round(execution_time["elapsed"], 1), "sec"))
  
  return(modelres)
}



loao.unit <- function(data, X = NULL, modelres, admin,
                      hyper = NA, cluster.info, admin.info1,
                      pc.u = 1, pc.alpha = 0.01, model = "bym2",
                      allmodel = FALSE) {
  start_time <- proc.time()
  
  XX <- X
  
  # Initialize the result structure
  modelres$res.admin1[, ] <- NA
  modelres$agg.natl[, ] <- NA
  modelres$admin1_post[, ] <- NA
  modelres$nation_post[, ] <- NA
  modelres$samp <- NA
  
  # Use admin.info1 names as the canonical region list
  regions <- sort(unique(admin.info1$data$admin1.name))
  n_regions <- length(regions)
  
  # Build a lowercase lookup for matching against data$v024
  data_v024_lower <- tolower(as.character(data$v024))
  
  no_cores <- max(1, detectCores() - 3)
  cl <- makeCluster(no_cores)
  registerDoParallel(cl)
  
  parallel_results <- foreach(
    i = 1:n_regions,
    .packages = c("INLA", "dplyr", "matrixStats"),
    .export = c("clusterModel")
  ) %dopar% {
    region <- regions[i]
    region_lower <- tolower(region)
    
    # data1 <- data[tolower(as.character(data$v024)) != region_lower, ]

    cluster_admin <- cluster.info$data %>% 
      select(cluster, admin1.name) %>% distinct()
    clusters_in_region <- cluster_admin$cluster[tolower(cluster_admin$admin1.name) == region_lower]
    data1 <- data[!data$cluster %in% clusters_in_region, ]
    
    
    if (!is.null(XX)) {
      XX1 <- XX[tolower(XX$admin1.name) != region_lower, ]
    } else {
      XX1 <- NULL
    }
    
    clm <- clusterModel(
      data = data1,
      X = XX1,
      cluster.info = cluster.info,
      admin.info = admin.info1,
      model = model,
      stratification = FALSE,
      admin = 1,
      aggregation = TRUE,
      CI = 0.95,
      pc.alpha = pc.alpha,
      pc.u = pc.u
    )
    
    domain_names <- attr(clm, "domain.names")
    loc <- which(tolower(domain_names) == region_lower)
    
    out <- list(
      res.admin1 = clm$res.admin1[loc, ],
      admin1_post = clm$admin1_post[, loc]
    )
    
    if (allmodel) out$fit <- clm
    
    out
  }
  
  stopCluster(cl)
  
  # Collect results back into modelres
  domain_names <- attr(modelres, "domain.names")
  for (i in 1:n_regions) {
    region <- regions[i]
    loc <- which(tolower(domain_names) == tolower(region))
    
    modelres$res.admin1[loc, ] <- parallel_results[[i]]$res.admin1
    modelres$admin1_post[, loc] <- parallel_results[[i]]$admin1_post
  }
  
  # Nation-level aggregation
  draw.all <- modelres$admin1_post
  pop <- admin.info1$data$population
  modelres$nation_post <- draw.all %*% pop / sum(pop)
  modelres$agg.natl <- data.frame(mean = mean(modelres$nation_post))
  
  end_time <- proc.time()
  execution_time <- end_time - start_time
  print(paste("Finishing model. Time:", round(execution_time["elapsed"], 1), "sec"))
  
  if (allmodel) {
    all_fits <- setNames(lapply(parallel_results, `[[`, "fit"), regions)
    return(list(modelres = modelres, all_fits = all_fits))
  }
  
  return(modelres)
}