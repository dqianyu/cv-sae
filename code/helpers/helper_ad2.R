






get_long_CV1<-function(M, name, method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$funit
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin2)) return(NULL)
      rs <- funits[[f]]$res.admin2[, c("admin2.name.full","mean","sd"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- NA;
      rs
    }))
  }))
}

get_long_CV_dir1<-function(M, name,method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$fdirect2
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin2)) return(NULL)
      rs <- funits[[f]]$res.admin2[, c("admin2.name.full", "direct.est", "direct.se"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- NA
      rs
    }))
  }))
}


get_long_CV1_resplit<-function(M, name, method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$funit
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin2)) return(NULL)
      rs <- funits[[f]]$res.admin2[, c("admin2.name.full","mean","sd"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f;  rs$method <- method; rs$resplit <- i;
      rs
    }))
  }))
}



get_long_CV_dir1_resplit<-function(M, name,method) {
  do.call(rbind, lapply(seq_along(M), function(i) {
    funits <- M[[i]]$fdirect2
    do.call(rbind, lapply(seq_along(funits), function(f) {
      if (is.null(funits[[f]]$res.admin2)) return(NULL)
      rs <- funits[[f]]$res.admin2[, c("admin2.name.full", "direct.est", "direct.se"), drop = FALSE]
      rs$nn <- i; rs$model <- name; rs$fold <- f; rs$method <- method; rs$resplit <- i
      rs
    }))
  }))
}
