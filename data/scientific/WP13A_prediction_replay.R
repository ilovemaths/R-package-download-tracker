# WP13A diagnostic replay: synthetic outcomes, scores, predictions and directions.
# No network, installation, or production repository changes.
wp13a_replay <- function(pilot_script, review_zip, output_root) {
  stopifnot(file.exists(pilot_script), file.exists(review_zip), dir.exists(output_root))
  env <- new.env(parent = globalenv())
  sys.source(pilot_script, envir = env)
  inventory <- env$wp13_inventory()
  stopifnot(all(inventory$present & inventory$api_ok & inventory$version_ok))
  env$wp13_tests()
  read_member <- function(name) {
    con <- unz(review_zip, name, open = 'rt')
    on.exit(close(con))
    read.csv(con, stringsAsFactors = FALSE, na.strings = '')
  }
  old <- read_member('pilot_results.csv')
  scenarios <- read_member('scenario_registry.csv')
  cohorts <- read_member('cohort_audit.csv')
  methods <- read_member('method_registry.csv')
  keys <- c('scenario','replicate','task','method')
  stopifnot(nrow(old)==156L, !anyDuplicated(old[keys]), all(old$status=='ok'),
            nrow(cohorts)==6L, nrow(methods)==26L, !anyDuplicated(methods),
            !anyDuplicated(scenarios$scenario))
  out <- tempfile('WP13A_prediction_replay_', tmpdir = output_root)
  stopifnot(dir.create(out))
  cat('WP13A replay output:', out, '\n')
  write.csv(inventory,file.path(out,'package_inventory.csv'),row.names=FALSE,na='')
  writeLines(c(capture.output(sessionInfo()),paste('RNGkind:',paste(RNGkind(),collapse=' / ')),
               paste('Pilot source MD5:',unname(tools::md5sum(pilot_script))),
               paste('Original archive MD5:',unname(tools::md5sum(review_zip)))),file.path(out,'provenance.txt'))
  pr <- list(); bs <- list(); au <- list(); ca <- list()
  for(i in seq_len(nrow(cohorts))) {
    c0 <- cohorts[i,]; sc <- scenarios[match(c0$scenario,scenarios$scenario),]
    stopifnot(nrow(sc)==1L,!is.na(sc$n))
    D <- env$wp13_generate(sc$n,sc$p,sc$n_test,sc$rho,c0$seed)
    pre <- env$wp13_standardise(D$train$X,D$test$X)
    ca[[i]] <- data.frame(scenario=c0$scenario,replicate=c0$replicate,seed=c0$seed,
      train_prevalence=mean(D$train$binary),test_prevalence=mean(D$test$binary),
      train_censoring=1-mean(D$train$status),test_censoring=1-mean(D$test$status))
    for(j in seq_len(nrow(methods))) {
      task <- methods$task[j]; method <- methods$method[j]
      key <- data.frame(scenario=c0$scenario,replicate=c0$replicate,seed=c0$seed,task=task,method=method)
      k <- which(old$scenario==c0$scenario & old$replicate==c0$replicate & old$task==task & old$method==method)
      stopifnot(length(k)==1L,old$seed[k]==c0$seed)
      y <- if(task=='survival') D$train$time else D$train[[task]]
      yt <- if(task=='survival') D$test$time else D$test[[task]]
      yf <- if(task=='binary' && !method %in% c('null','oracle','pca')) factor(y,levels=0:1) else y
      w <- character()
      ans <- tryCatch(withCallingHandlers({
        f <- env$wp13_basis(method,task,pre$train,yf,D$train$status,D$beta*pre$scale)
        # Same training-only downstream model, evaluated on both partitions.
        xnew <- rbind(pre$train,pre$test)
        pred <- env$wp13_downstream(f$B,task,pre$train,y,D$train$status,xnew)
        score <- if(ncol(f$B)) drop(xnew %*% f$B) else rep(0,nrow(xnew))
        stopifnot(length(pred)==nrow(xnew),all(is.finite(pred)),all(is.finite(score)))
        a <- cbind(key[rep(1,nrow(xnew)),,drop=FALSE],data.frame(
          partition=rep(c('train','test'),c(sc$n,sc$n_test)),
          row_id=c(seq_len(sc$n),seq_len(sc$n_test)),observed=c(y,yt),
          event=if(task=='survival') c(D$train$status,D$test$status) else NA_integer_,
          true_index=drop(rbind(D$train$X,D$test$X) %*% D$beta),score=score,prediction=pred))
        b <- cbind(key[rep(1,sc$p),,drop=FALSE],data.frame(variable=seq_len(sc$p),
          dimension=ncol(f$B),direction_standardised=if(ncol(f$B)) drop(f$B) else 0,
          training_scale=pre$scale,true_direction=as.numeric(D$beta)))
        list(predictions=a,bases=b,backend=f$backend,support=f$support,internal_failures=f$internal_failures)
      },warning=function(e){w <<- c(w,conditionMessage(e)); invokeRestart('muffleWarning')}),error=function(e)e)
      if(inherits(ans,'error')) {
        au[[length(au)+1L]] <- cbind(key,data.frame(status='failed',message=conditionMessage(ans),warnings=paste(unique(w),collapse=' | '),backend=NA_character_,selected_support=NA_integer_,internal_candidate_failures=NA_integer_))
      } else {
        pr[[length(pr)+1L]] <- ans$predictions; bs[[length(bs)+1L]] <- ans$bases
        au[[length(au)+1L]] <- cbind(key,data.frame(status=if(length(w)) 'ok_warning' else 'ok',message='',warnings=paste(unique(w),collapse=' | '),backend=ans$backend,selected_support=ans$support,internal_candidate_failures=ans$internal_failures))
      }
    }
    cat('WP13A replay:',c0$scenario,'replicate',c0$replicate,'\n')
  }
  audit <- do.call(rbind,au)
  write.csv(audit,file.path(out,'replay_status.csv'),row.names=FALSE,na='')
  write.csv(do.call(rbind,ca),file.path(out,'replay_cohorts.csv'),row.names=FALSE,na='')
  if(length(pr)) write.csv(do.call(rbind,pr),file.path(out,'predictions.csv'),row.names=FALSE,na='')
  if(length(bs)) write.csv(do.call(rbind,bs),file.path(out,'directions.csv'),row.names=FALSE,na='')
  stopifnot(nrow(audit)==156L,!anyDuplicated(audit[keys]))
  print(table(audit$task,audit$status))
  cat('WP13A REPLAY EXPORT COMPLETE |',nrow(audit),'attempts |',sum(audit$status=='failed'),'failed\n')
  # Archive only the new diagnostic outputs; preserve original files untouched.
  zip_path <- paste0(out,'.zip')
  previous <- getwd(); on.exit(setwd(previous),add=TRUE); setwd(out)
  members <- list.files(out)
  utils::zip(zip_path,members)
  stopifnot(file.exists(zip_path),setequal(unzip(zip_path,list=TRUE)$Name,members))
  cat('Review archive:',zip_path,'\n')
  invisible(list(output_directory=out,archive=zip_path,status=audit))
}
