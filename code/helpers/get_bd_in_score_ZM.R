
#input: two models's score 
#plan: a new function: 1) score diff. 2) check boundry 3) adjust score 4) report
#output: admin1 score, admin 1 score adj ...


get_any_diff <- function(dt1, dt2, key, diffby, diffname = "diff") {
  stopifnot(is.data.frame(dt1), is.data.frame(dt2))
  if (!is.character(key) || length(key) == 0) stop("`key` must be a non-empty character vector.")
  if (!is.character(diffby) || length(diffby) != 1) stop("`diffby` must be a single column name (character).")
  if (!is.character(diffname) || length(diffname) != 1) stop("`diffname` must be a single string.")
  
  miss1 <- setdiff(c(key, diffby), names(dt1))
  miss2 <- setdiff(c(key, diffby), names(dt2))
  if (length(miss1)) stop("dt1 is missing: ", paste(miss1, collapse = ", "))
  if (length(miss2)) stop("dt2 is missing: ", paste(miss2, collapse = ", "))
  
  joint <- dplyr::left_join(
    dplyr::select(dt1, dplyr::all_of(key), dt1_target = dplyr::all_of(diffby)),
    dplyr::select(dt2, dplyr::all_of(key), dt2_target = dplyr::all_of(diffby)),
    by = key
  )
  
  joint[[diffname]] <- joint$dt1_target - joint$dt2_target
  joint
}

get_lf<-function(D22,L22){
  
  tr <- left_join(D22,S0, by=c("admin2.name.full"))
  tr$population=NULL
  tr$resplit=NULL
  lf <- L22%>%
    select(admin2.name.full, fold, nn, model,method ,estimate = mean ) %>%
    left_join(tr, by = c("admin2.name.full","fold","nn","method","model"))%>%
    mutate(se = (estimate - direct.est)^2  ,
           bi=truth-direct.est,
           di=truth-estimate,
           # cov3=(estimate-truth)*(direct.est-truth),
           sq2=(truth-direct.est)^2       
    )
  
  
  return(lf)
  
}

get_diff_theo2<-function(lf_M1,lf_M2){
  diff=lf_M1
  diff$di_diff= lf_M1$di-lf_M2$di
  diff$se_diff= lf_M1$se-lf_M2$se
  diff$bi= lf_M1$bi
  diff$est_diff= lf_M1$estimate-lf_M2$estimate
  
  diff_agg <- diff %>%
    group_by(admin2.name.full, method, nn ) %>%
    summarise(
      n   = n(),
      ei = mean((bi-mean(bi))*(di_diff-mean(di_diff))),
      bhat=mean(bi),
      di_diff_hat=mean(di_diff),
      # ei1 = mean(((bi-mean(bi))*di_diff)),
      # ei2 = mean(bi*(di_diff-mean(di_diff))),
      Ei = mean((bi*di_diff)),
      m.se.diff=mean(se_diff),
      line6_diff_hat=mean((direct.est-mean(direct.est))*(est_diff-mean(est_diff))),
      m.se.ci.diff=mean(se_diff)+2*line6_diff_hat,
      
       line5_diff_hat=mean((direct.est-mean(direct.est))*(est_diff-mean(est_diff)))- mean(bi)*mean(est_diff),
      line9_diff_hat=mean(bi)*mean(est_diff),
      # line5_diff_hat=mean((direct.est-mean(direct.est))*(est_diff-mean(est_diff))),
      # bd=mean((direct.est-mean(direct.est))^2*mean((est_diff-mean(est_diff)^2),
      # bd0=var(bi)*var(est_diff),
      #   bd02=mean(direct.se)*var(est_diff),
      bd1=mean(bi^2)*mean(est_diff^2),
      bd3=mean((direct.est-mean(direct.est))^2)*mean(est_diff^2),
      bd4=var(direct.est)*mean(est_diff^2),
      
      bd=var(direct.est)*var(est_diff),
      bd2=mean(direct.se^2)*mean(est_diff^2),
      estdiff=mean(est_diff),
      
      .groups = "drop" )
  
}

scorewithbd<-function(D2,L2,pop,models=c("M1","M2")) {
    
  
  keys=c("admin2.name.full", "method"  ,  "nn"   )
  
  
    ###--est diff for bd and select keeps
    D2_M1=D2[D2$model%in%models[1], ]
    D2_M2=D2[D2$model%in%models[2], ]
    L2_M1=L2[L2$model%in%models[1], ]
    L2_M2=L2[L2$model%in%models[2], ]
    
    lf_M1<-get_lf(D22=D2_M1,L22=L2_M1)
    lf_M2<-get_lf(D22=D2_M2,L22=L2_M2)
    diff<-get_diff_theo2(lf_M1,lf_M2)
    # diff$inc<-diff$m.se.diff>diff$bd
    # diff$inc<-diff$m.se.ci.diff>diff$bd2
    diff$inc<- abs(diff$m.se.ci.diff) >=sqrt(diff$bd2)
    # diff$inc<- abs(diff$m.se.diff) > sqrt(diff$bd)
    
    diff1=diff %>%select(all_of(keys),inc = inc)
    
    
    ###--socore
    {
    lf <- L2 %>%
      select(admin2.name.full, fold, nn, method, model, estimate = mean ,sd) %>%
      left_join(D2[,c("admin2.name.full","fold","nn","method","direct.est","model")], by = c("admin2.name.full","fold","nn","method","model"))%>%
      mutate(se = (estimate - direct.est)^2  )
    lf=na.omit(lf)
    
    cov_by_grp <- lf %>%
      group_by(admin2.name.full, model, method, nn ) %>%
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
    
    cov_by_grp$error=cov_by_grp$m.se + 2*cov_by_grp$cov 
    
    cov_by_grp=left_join(cov_by_grp,pop,by=c("admin2.name.full")) 

    cov_by_grp<-left_join(cov_by_grp,diff1,by=keys) 
    
    
    res <- cov_by_grp %>%
      dplyr::filter(inc) %>%   # same as inc == TRUE
      dplyr::group_by(model, method, nn) %>%
      dplyr::summarise(
        score    = mean(error, na.rm = TRUE),
        score_un = mean(m.se,  na.rm = TRUE),
        score_w  = weighted.mean(error, w = population, na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      dplyr::relocate(model, nn, score, score_w, score_un, method)
    } 
    return(res)
    

    
  }



oracle1=oraclee1(S0,L2)
pop=S0[,c("admin2.name.full","population")]
cv5f_long=scorewithbd(D2,L2,pop,models=c("M1","M2"))  #
# cv5f_long=cvlong15f(D2,L2,pop)
df <- cv5f_long %>%
  left_join(oracle1 %>%
              select(model, nn, true_mse = mean_se),   # x
            by = c("model", "nn"))
df=df[! df$model=="M4",]
# 2) Set common x/y limits so the y = x line is meaningful in each facet


# 2) Set common x/y limits so the y = x line is meaningful in each facet
rng  <- range(c(df$true_mse, df$score), na.rm = TRUE)
pad  <- diff(rng) * 0.1
lims <- c(rng[1] - pad, rng[2] + pad)

# 3) Plot
p2=ggplot(df, aes(x = true_mse, y = score, color = model, shape = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_point(size = 2) +
  facet_wrap(~ method, nrow = 1) +
  scale_x_continuous(limits = lims) +
  scale_y_continuous(limits = lims) +
  coord_equal() +
  labs(x =paste(or_name), y = "E((M-dir)^2)+2ci", color = "model", shape = "model") +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank())
p2