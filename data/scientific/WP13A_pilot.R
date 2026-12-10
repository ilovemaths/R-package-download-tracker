# WP13A: fixed-dimension engineering pilot. No installs, network or Git writes.
wp13_versions <- c(risdr='0.4.0', spfcICOMP='0.1.0', ssurvdr='0.1.0')
wp13_methods <- function() {
  data.frame(task=rep(c('regression','binary','survival'),c(11,7,8)),
    method=c('null','oracle','pca','risdr_sir_sample','risdr_sir_oas','risdr_sir_mec',
      'risdr_save_mec','risdr_dr_mec','risdr_phd_mec','spfc_oas','spfc_mec',
      'null','oracle','pca','risdr_sparse_sir_oas','risdr_sparse_sir_mec','spfc_oas','spfc_mec',
      'null','oracle','pca','risdr_sparse_sir_oas','risdr_sparse_sir_mec','ssurv_sample','ssurv_mec','ssurv_sparse_mec'), stringsAsFactors=FALSE)
}
wp13_inventory <- function() {
  pkgs <- c(names(wp13_versions),'survival')
  fns <- list(risdr=c('fit_risdr','fit_risdr_sparse','fit_risdr_dual','estimate_cov'),
    spfcICOMP=c('spfc_fit','spfc_select_dimension','spfc_select_variables'),
    ssurvdr=c('fit_ssurvdr','fit_ssurvdr_sparse_path','fit_ssurvdr_grid'),survival=c('coxph','concordance'))
  versions <- do.call(rbind,lapply(pkgs,function(p){
    ok <- requireNamespace(p,quietly=TRUE)
    v <- if(ok) as.character(utils::packageVersion(p)) else NA_character_
    loc <- if(ok) find.package(p) else NA_character_
    desc <- if(ok) utils::packageDescription(p) else list()
    data.frame(package=p,installed=v,expected=if(p %in% names(wp13_versions)) wp13_versions[[p]] else NA_character_,
      present=ok,api_ok=ok && all(fns[[p]] %in% getNamespaceExports(p)),library_path=loc,
      built=if(is.null(desc$Built)) NA_character_ else desc$Built,
      remote_sha=if(is.null(desc$RemoteSha)) NA_character_ else desc$RemoteSha,stringsAsFactors=FALSE)
  }))
  versions$version_ok <- versions$present & (is.na(versions$expected) | versions$installed==versions$expected)
  versions
}
wp13_x <- function(n,p,rho) {
  X <- matrix(rnorm(n*p),n,p)
  if(p>1L) for(j in 2:p) X[,j] <- rho*X[,j-1L]+sqrt(1-rho^2)*X[,j]
  colnames(X) <- paste0('X',seq_len(p)); X
}
wp13_generate <- function(n,p,n_test,rho,seed) {
  set.seed(seed)
  beta <- c(1,-1,0.5,rep(0,p-3L))
  beta <- beta/sqrt(drop(crossprod(beta,(rho^abs(outer(seq_len(p),seq_len(p),'-'))) %*% beta)))
  generate <- function(N) {
    X <- wp13_x(N,p,rho); eta <- drop(X %*% beta)
    reg <- eta+rnorm(N)
    bin <- rbinom(N,1,plogis(eta))
    event <- rexp(N,rate=exp(0.7*eta)); censor <- rexp(N,rate=0.5)
    list(X=X,regression=reg,binary=bin,time=pmin(event,censor),status=as.integer(event<=censor))
  }
  list(train=generate(n),test=generate(n_test),beta=beta)
}
wp13_standardise <- function(train,test) {
  mu <- colMeans(train); s <- apply(train,2,sd)
  stopifnot(all(is.finite(s)),all(s>0))
  list(train=sweep(sweep(train,2,mu,'-'),2,s,'/'),test=sweep(sweep(test,2,mu,'-'),2,s,'/'),scale=s,centre=mu)
}
wp13_distance <- function(B,truth) {
  B <- as.matrix(B); truth <- as.matrix(truth)
  stopifnot(nrow(B)==nrow(truth),all(is.finite(B)),all(is.finite(truth)))
  ortho <- function(A) {if(!ncol(A)) return(matrix(0,nrow(A),0)); q <- qr(A,tol=1e-10); qr.Q(q)[,seq_len(q$rank),drop=FALSE]}
  Q <- ortho(B); T <- ortho(truth)
  sqrt(max(0,ncol(Q)+ncol(T)-2*sum(crossprod(Q,T)^2))/2)
}
wp13_auc <- function(y,p) {
  stopifnot(all(y %in% 0:1),all(is.finite(p)),length(y)==length(p))
  n1 <- sum(y==1); n0 <- sum(y==0)
  if(!n1 || !n0) return(NA_real_)
  (sum(rank(p,ties.method='average')[y==1])-n1*(n1+1)/2)/(n1*n0)
}
wp13_basis <- function(method,task,X,y,status,oracle) {
  p <- ncol(X); n <- nrow(X)
  backend <- 'not_applicable'; support <- NA_integer_; fit_bytes <- NA_real_; internal_failures <- 0L
  if(method=='null') B <- matrix(0,p,0L)
  else if(method=='oracle') B <- matrix(oracle,p,1L)
  else if(method=='pca') {B <- svd(X,nu=0,nv=1)$v; backend <- 'svd'}
  else if(startsWith(method,'risdr_sparse_')) {
    cov <- sub('risdr_sparse_sir_','',method,fixed=TRUE)
    fit <- risdr::fit_risdr_sparse(X,y,delta=if(task=='survival') status else NULL,
      response_type=if(task=='survival') 'survival' else 'categorical',sdr_method='sir',cov_method=cov,
      nslices=4L,d=1L,d_max=1L,standardize=FALSE,lambda_grid=0)
    B <- as.matrix(fit$directions)[,1L,drop=FALSE]; backend <- 'sparse_engine_lambda_zero'; fit_bytes <- as.numeric(object.size(fit))
  } else if(startsWith(method,'risdr_')) {
    bits <- strsplit(method,'_',fixed=TRUE)[[1L]]
    fit <- risdr::fit_risdr(X,y,sdr_method=bits[2],cov_method=bits[3],stabilize=TRUE,
      stabilization='eigenfloor',nslices=4L,d=1L,d_max=1L,standardize=FALSE)
    B <- as.matrix(fit$directions)[,1L,drop=FALSE]; backend <- 'dense'; fit_bytes <- as.numeric(object.size(fit))
  } else if(startsWith(method,'spfc_')) {
    fit <- spfcICOMP::spfc_fit(X,y,d=1L,ytype=if(task=='binary') 'categorical' else 'continuous',
      cov_method=sub('spfc_','',method,fixed=TRUE),nslices=4L,poly_degree=1L,centre_x=FALSE,scale_x=FALSE)
    B <- as.matrix(fit$V); backend <- if(is.null(fit$solver)) 'not_reported' else as.character(fit$solver)
    fit_bytes <- as.numeric(object.size(fit))
  } else if(startsWith(method,'ssurv_')) {
    fit <- ssurvdr::fit_ssurvdr(X,y,status,d=1L,n_slices=3L,covariance=if(method=='ssurv_sample') 'sample' else 'mec',centre=FALSE,scale=FALSE,backend='auto')
    backend <- as.character(fit$selected$backend)
    B <- as.matrix(fit$basis_fit$basis)
    if(method=='ssurv_sparse_mec') {
      path <- ssurvdr::fit_ssurvdr_sparse_path(X,y,status,dense_fit=fit,support_grid=unique(c(3L,10L,p)),selector='ICOMP_IFIM')
      B <- as.matrix(path$selected_fit$basis_fit$basis)
      support <- as.integer(path$selected_row$support_size)
      internal_failures <- sum(path$path$status!='ok')
      fit_bytes <- as.numeric(object.size(list(dense=fit,path=path)))
    } else fit_bytes <- as.numeric(object.size(fit))
  } else stop('Unknown method: ',method)
  stopifnot(nrow(B)==p,ncol(B)==(if(method=='null') 0L else 1L),all(is.finite(B)))
  if(ncol(B)) stopifnot(qr(B,tol=1e-10)$rank==ncol(B))
  list(B=B,backend=backend,support=support,fit_bytes=fit_bytes,internal_failures=internal_failures)
}
wp13_downstream <- function(B,task,X,y,status,Xtest) {
  if(ncol(B)==0L) return(rep(if(task=='survival') 0 else mean(y),nrow(Xtest)))
  Z <- drop(X %*% B); Ztest <- drop(Xtest %*% B)
  train <- data.frame(y=as.numeric(y),z=Z)
  test <- data.frame(z=Ztest)
  if(task=='regression') out <- predict(lm(y~z,data=train),newdata=test)
  else if(task=='binary') out <- predict(glm(y~z,data=train,family=binomial()),newdata=test,type='response')
  else {train$status <- status; model <- survival::coxph(survival::Surv(y,status)~z,data=train,ties='efron'); out <- predict(model,newdata=test,type='lp')}
  stopifnot(length(out)==nrow(Xtest),all(is.finite(out)))
  as.numeric(out)
}
wp13_one <- function(task,method,D,pre) {
  A <- D$train; T <- D$test; y <- if(task=='survival') A$time else A[[task]]
  yt <- if(task=='survival') T$time else T[[task]]
  yf <- if(task=='binary' && !method %in% c('null','oracle','pca')) factor(y,levels=0:1) else y
  w <- character(); started <- proc.time()[['elapsed']]
  row <- data.frame(status='failed',message='',warnings='',backend=NA_character_,selected_support=NA_integer_,internal_candidate_failures=NA_integer_,fit_object_bytes=NA_real_,fit_elapsed_seconds=NA_real_,total_elapsed_seconds=NA_real_,subspace_distance=NA_real_,rmse=NA_real_,mae=NA_real_,auc=NA_real_,brier=NA_real_,log_loss=NA_real_,c_index=NA_real_,stringsAsFactors=FALSE)
  res <- tryCatch(withCallingHandlers({
    # Fit functions receive only training responses and training covariates.
    f <- wp13_basis(method,task,pre$train,yf,A$status,D$beta*pre$scale)
    row$fit_elapsed_seconds <- proc.time()[['elapsed']]-started
    row$backend <- f$backend; row$selected_support <- f$support; row$fit_object_bytes <- f$fit_bytes; row$internal_candidate_failures <- f$internal_failures
    pred <- wp13_downstream(f$B,task,pre$train,y,A$status,pre$test)
    stopifnot(length(pred)==length(yt),all(is.finite(pred)))
    if(method!='null') row$subspace_distance <- wp13_distance(sweep(f$B,1,pre$scale,'/'),matrix(D$beta,ncol=1))
    if(task=='regression') {row$rmse <- sqrt(mean((yt-pred)^2)); row$mae <- mean(abs(yt-pred))}
    else if(task=='binary') {stopifnot(all(pred>=0 & pred<=1)); q <- pmin(pmax(pred,1e-15),1-1e-15); row$auc <- wp13_auc(yt,pred); row$brier <- mean((yt-pred)^2); row$log_loss <- -mean(yt*log(q)+(1-yt)*log1p(-q)); stopifnot(is.finite(row$auc))}
    else {dd <- data.frame(time=T$time,status=T$status,lp=pred); row$c_index <- as.numeric(survival::concordance(survival::Surv(time,status)~lp,data=dd,reverse=TRUE)$concordance); stopifnot(is.finite(row$c_index))}
    row$status <- 'ok'; row
  },warning=function(e){w <<- c(w,conditionMessage(e)); invokeRestart('muffleWarning')}),error=function(e){row$message <- conditionMessage(e);row})
  res$warnings <- paste(unique(w),collapse=' | ')
  if(res$status=='ok' && length(w)) res$status <- 'ok_warning'
  res$total_elapsed_seconds <- proc.time()[['elapsed']]-started
  res
}
wp13_tests <- function() {
  stopifnot(abs(wp13_distance(matrix(c(1,0),2),matrix(c(-1,0),2)))<1e-8,
    abs(wp13_distance(matrix(c(1,0),2),matrix(c(0,1),2))-1)<1e-8,
    abs(wp13_auc(c(0,1),c(0,1))-1)<1e-12,abs(wp13_auc(c(0,1),c(0.5,0.5))-0.5)<1e-12)
  D <- wp13_generate(20,5,40,.5,1); E <- wp13_generate(20,5,40,.5,1)
  stopifnot(identical(D,E)); S <- wp13_standardise(D$train$X,D$test$X)
  S2 <- wp13_standardise(D$train$X,D$test$X+100)
  stopifnot(identical(S$train,S2$train),identical(S$scale,S2$scale),max(abs(colMeans(S$train)))<1e-12)
  cat('WP13A METRIC AND TRAINING-PREPROCESSING TESTS: PASS\n')
}
wp13_run <- function(output_root,replicates=3L,strict_versions=TRUE) {
  stopifnot(length(replicates)==1L,is.finite(replicates),replicates==as.integer(replicates),replicates>=1L,replicates<=20L)
  dir.create(output_root,recursive=TRUE,showWarnings=FALSE)
  out <- tempfile('WP13A_pilot_',tmpdir=output_root); stopifnot(dir.create(out))
  cat('WP13A output:',out,'\n')
  inv <- wp13_inventory(); write.csv(inv,file.path(out,'package_inventory.csv'),row.names=FALSE,na=''); print(inv[c('package','installed','expected','api_ok','version_ok')],row.names=FALSE)
  writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
  if(!all(inv$present & inv$api_ok) || (strict_versions && !all(inv$version_ok))) stop('Preflight failed; inspect package_inventory.csv. No packages installed or changed.')
  wp13_tests()
  regimes <- data.frame(scenario=c('L01','H01'),n=c(120L,120L),p=c(20L,180L),n_test=400L,rho=.5)
  methods <- wp13_methods(); write.csv(methods,file.path(out,'method_registry.csv'),row.names=FALSE)
  write.csv(regimes,file.path(out,'scenario_registry.csv'),row.names=FALSE)
  rows <- list(); cohorts <- list()
  for(i in seq_len(nrow(regimes))) for(r in seq_len(replicates)) {
    a <- regimes[i,]; seed <- 20261300L+i*100L+r
    D <- wp13_generate(a$n,a$p,a$n_test,a$rho,seed); pre <- wp13_standardise(D$train$X,D$test$X)
    cohorts[[length(cohorts)+1L]] <- data.frame(scenario=a$scenario,replicate=r,seed=seed,train_prevalence=mean(D$train$binary),test_prevalence=mean(D$test$binary),train_censoring=1-mean(D$train$status),test_censoring=1-mean(D$test$status))
    for(j in seq_len(nrow(methods))) {
      row <- wp13_one(methods$task[j],methods$method[j],D,pre)
      rows[[length(rows)+1L]] <- cbind(data.frame(scenario=a$scenario,replicate=r,seed=seed,task=methods$task[j],method=methods$method[j]),row)
    }
    write.csv(do.call(rbind,rows),file.path(out,'pilot_results.csv'),row.names=FALSE,na='')
    write.csv(do.call(rbind,cohorts),file.path(out,'cohort_audit.csv'),row.names=FALSE)
    cat('WP13A completed:',a$scenario,'replicate',r,'of',replicates,'\n')
  }
  z <- do.call(rbind,rows); stopifnot(nrow(z)==nrow(regimes)*replicates*nrow(methods),!anyDuplicated(z[c('scenario','replicate','task','method')]))
  summary <- as.data.frame(xtabs(~scenario+task+method+status,data=z)); summary <- summary[summary$Freq>0,]; write.csv(summary,file.path(out,'status_summary.csv'),row.names=FALSE)
  writeLines(c('Engineering pilot only; not confirmatory evidence.',paste('Strict version gate:',strict_versions),'Common training-standardised inputs; common downstream models; fixed d=1 except null; package-native end-to-end fits not independently assessed.','Runtime includes package fitting and any built-in downstream modelling; object.size is not peak memory.','No package installations, live API retrieval or repository changes.'),file.path(out,'provenance.txt'))
  print(table(z$task,z$status)); print(subset(z,status!='ok',select=c(scenario,replicate,task,method,status,message,warnings)),row.names=FALSE)
  cat('WP13A PILOT EXECUTION COMPLETE |',nrow(z),'attempts |',sum(z$status=='failed'),'failed |',sum(z$status=='ok_warning'),'with warnings\n')
  invisible(list(output_directory=out,results=z,inventory=inv))
}
