# Weekly, all-or-nothing bounded refresh. Existing adjudications are never overwritten.
wp12g_refresh <- function(root=getwd(),force=FALSE,fetch_override=NULL,cran_override=NULL) {
  source(file.path(root,'scripts/scholarly/common.R'),local=TRUE)
  source(file.path(root,'scripts/scholarly/cran_graph.R'),local=TRUE)
  dat <- file.path(root,'data/scholarly'); current <- file.path(dat,'current.json'); state_file <- file.path(dat,'refresh_state.json')
  state <- wp12g_read(state_file); if(!force && !wp12g_due(state)){cat('WP12G WEEKLY REFRESH: NOT DUE\n');return(invisible(FALSE))}
  previous <- wp12g_read(current); d <- previous; at <- wp12g_stamp(); ops <- list(); cache <- new.env(parent=emptyenv()); work <- tempfile('wp12g_raw_');dir.create(work);on.exit(unlink(work,recursive=TRUE),add=TRUE)
  fetch <- function(tag,url,query=list(),github=FALSE) {
    key <- paste(url,paste(names(query),unlist(query),collapse='&'),sep='?'); if(exists(key,cache,inherits=FALSE))return(get(key,cache))
    if(!is.null(fetch_override)) {v <- fetch_override(tag,url,query,github);tm<-wp12g_stamp();ops[[length(ops)+1L]] <<- data.frame(query_id=tag,endpoint=url,status='fixture',attempts=0L,response_utc=tm,processed_utc=tm,response_file='',stringsAsFactors=FALSE);assign(key,v,cache);return(v)}
    token <- Sys.getenv('GITHUB_TOKEN'); mail <- Sys.getenv('CROSSREF_MAILTO'); if(startsWith(url,'https://api.crossref.org/')&&nzchar(mail))query$mailto <- mail
    for(i in 1:3) {
      Sys.sleep(1.5);resp <- tryCatch({r <- httr2::req_user_agent(httr2::request(url),'Research-software-observatory/WP12G');r <- httr2::req_timeout(r,30);if(length(query))r <- do.call(httr2::req_url_query,c(list(r),query));if(github&&nzchar(token))r <- httr2::req_auth_bearer_token(r,token);r <- httr2::req_error(r,is_error=function(x)FALSE);httr2::req_perform(r)},error=function(e)NULL)
      code <- if(is.null(resp)) 0L else httr2::resp_status(resp)
      if(code==200L)break
      if(!code%in%c(0L,429L,500L,502L,503L,504L)||i==3L)stop(paste(tag,'HTTP',code))
      retry <- if(is.null(resp))NULL else httr2::resp_header(resp,'retry-after'); delay <- if(is.null(retry))2^i else suppressWarnings(as.numeric(retry));if(!is.finite(delay)||delay>30)stop(paste(tag,'retry deferred'));Sys.sleep(max(delay,2^i))
    }
    v <- httr2::resp_body_json(resp,simplifyVector=FALSE); f <- file.path(work,sprintf('%04d.json',length(ops)+1L));writeBin(httr2::resp_body_raw(resp),f);tm <- wp12g_stamp();ops[[length(ops)+1L]] <<- data.frame(query_id=tag,endpoint=url,status='ok',attempts=i,response_utc=tm,processed_utc=tm,response_file=paste0('md5:',unname(tools::md5sum(f))),stringsAsFactors=FALSE);assign(key,v,cache);v
  }
  result <- tryCatch({
    snap <- if(is.null(cran_override))wp12_cran_snapshot(evidence_dir=file.path(work,'cran'),max_conflicts=20L) else cran_override();db <- snap$db; e <- wp12_edges(db);stopifnot(!anyDuplicated(e),!anyNA(e),nrow(e)>0,all(e$dependent%in%db$Package),!any(e$dependency=='R'))
    d$meta$canonical_packages <- nrow(db); d$meta$raw_rows <- snap$raw_rows;d$meta$duplicate_names <- snap$duplicate_names;d$meta$cran_md5 <- snap$source_md5;d$meta$cran_utc <- snap$retrieved_utc
    d$graph$edges <- as.integer(table(factor(e$field,levels=d$graph$field)))
    contributors <- list();coverage <- list();newq <- list();newe <- list()
    for(p in wp12g_packages) {
      row <- match(p,d$summary$package);s <- d$summary; rev <- wp12_reverse(e,p);s$cran_version[row] <- db$Version[match(p,db$Package)];s$direct_required[row] <- sum(rev$distance==1L);s$recursive_required_unique[row] <- nrow(rev);s$direct_optional[row] <- length(unique(e$dependent[e$dependency==p & e$dependent!=p & e$field%in%c('Suggests','Enhances')]))
      g <- fetch(paste(p,'GitHub repository'),paste0('https://api.github.com/repos/ilovemaths/',p),github=TRUE);stopifnot(tolower(g$full_name)==tolower(paste0('ilovemaths/',p)))
      s$stars[row] <- g$stargazers_count;s$forks[row] <- g$forks_count;s$subscribers[row] <- g$subscribers_count
      accounts <- list();complete <- FALSE
      for(pg in 1:5){a <- fetch(paste(p,'contributors',pg),paste0('https://api.github.com/repos/ilovemaths/',p,'/contributors'),list(per_page=100,page=pg),TRUE);stopifnot(is.list(a),is.null(a$message));accounts <- c(accounts,a);if(length(a)<100L){complete<-TRUE;break}}
      stopifnot(complete,length(accounts)>0L); c <- do.call(rbind,lapply(accounts,function(x){stopifnot(nzchar(wp12_s(x$login)),wp12_s(x$type)%in%c('User','Bot'),is.finite(wp12_n(x$contributions)));owner <- tolower(x$login)=='ilovemaths';data.frame(package=p,login=x$login,account_type=x$type,contributions=x$contributions,is_repo_owner=if(owner)'TRUE' else 'FALSE',review_status=if(x$type=='Bot')'automated_account' else if(owner)'owner_account' else 'independent_attribution_pending')}));stopifnot(!anyDuplicated(c$login)); contributors[[p]]<-c;s$human_accounts[row]<-sum(c$account_type=='User');s$bot_accounts[row]<-sum(c$account_type=='Bot');s$non_owner_human_accounts[row]<-sum(c$account_type=='User' & c$is_repo_owner=='FALSE')
      doi <- paste0('10.32614/cran.package.',tolower(p));w <- fetch(paste(p,'exact DOI'),paste0('https://api.crossref.org/works/',doi))$message;stopifnot(wp12_doi(w$DOI)==doi,wp12_token(wp12_s(w$title),p),is.finite(wp12_n(w[['is-referenced-by-count']])),is.finite(wp12_n(w[['reference-count']])))
      s$crossref_incoming[row]<-w[['is-referenced-by-count']];s$crossref_outgoing[row]<-w[['reference-count']];d$identities$provider_citation_count[d$identities$package==p & d$identities$doi==doi]<-w[['is-referenced-by-count']]
      # Query metadata by package name, inspect exact deposited references. No automatic citation approval.
      software<-d$identities$doi[d$identities$package==p & d$identities$role!='method'];methods<-d$identities$doi[d$identities$package==p & d$identities$role=='method']; pages<-0L; status<-'page_cap_reached'
      for(pg in 1:3){m<-fetch(paste(p,'search',pg),'https://api.crossref.org/works',list(query.bibliographic=p,rows=50,offset=(pg-1L)*50L,select='DOI,title,author,published,reference,type'))$message;stopifnot(!is.null(m$items));pages<-pages+1L
        for(x in m$items){id<-wp12_doi(wp12_s(x$DOI));if(!nzchar(id))next;refs<-wp12_doi(vapply(x$reference,function(y)wp12_s(y$DOI),character(1)));title<-wp12_s(x$title); au<-paste(vapply(x$author,function(y)trimws(paste(wp12_s(y$given),wp12_s(y$family))),character(1)),collapse='; ');yr<-if(length(x$published[['date-parts']]))wp12_s(x$published[['date-parts']][[1L]])else ''; own<-id%in%d$identities$doi;kind<-c(rep('deposited_software_reference',length(intersect(refs,software))),rep('deposited_method_reference',length(intersect(refs,methods))),if(wp12_token(title,p))'title_mention_candidate');matches<-c(intersect(refs,software),intersect(refs,methods),if(wp12_token(title,p))'');if(!length(kind))next
          key<-paste0('doi:',id);decision<-if(own)'identity_record_not_external' else 'pending';newq[[length(newq)+1L]]<-data.frame(package=p,work_key=key,work_doi=id,title=title,year=yr,authors=au,decision=decision,self_citation_status=if(own)'not_applicable' else 'unknown',application_evidence='',review_source=if(own)'WP12 identity registry' else '',review_reason=if(own)'Registered identity, not external citing work' else 'Requires review',stringsAsFactors=FALSE)
          for(j in seq_along(kind))newe[[length(newe)+1L]]<-data.frame(package=p,work_doi=id,title=title,year=yr,provider='crossref',matched_identifier=matches[j],evidence_type=kind[j],provider_record_id='',authors=au,review_status=decision,work_key=key,stringsAsFactors=FALSE)
        };if(length(m$items)<50L){status<-'bounded_query_exhausted';break}}
      coverage[[p]]<-data.frame(package=p,pages_processed=pages,status=status,openalex='not_run',full_text='not_searched');d$summary<-s
    }
    d$contributors<-do.call(rbind,contributors);d$coverage<-do.call(rbind,coverage)
    if(length(newq)){q<-do.call(rbind,newq);q<-q[!duplicated(wp12g_key(q)) & !wp12g_key(q)%in%wp12g_key(d$publications),,drop=FALSE];if(nrow(q))d$publications<-rbind(d$publications[,names(q)],q)}
    if(length(newe)){z<-rbind(d$evidence,do.call(rbind,newe));d$evidence<-z[!duplicated(z[c('package','work_key','matched_identifier','evidence_type')]),,drop=FALSE]}
    d$operations<-do.call(rbind,ops);d$meta$snapshot_utc<-wp12g_stamp();d$meta$github_utc<-max(d$operations$response_utc[grepl('GitHub|contributors',d$operations$query_id)]);d$meta$snapshot_kind<-'automatically validated weekly snapshot';d$meta$coverage_note<-'Bounded Crossref metadata queries and retained adjudications; OpenAlex not run; full text not searched. New works require review. Archive DOI identities and historical audit are frozen baseline evidence.'
    d<-wp12g_decisions(d,file.path(dat,'review_decisions.csv'));wp12g_validate(d);wp12g_write(d,current);TRUE
  },error=function(e){message('WP12G REFRESH DEFERRED: ',conditionMessage(e));FALSE})
  wp12g_write(list(attempt_utc=at,status=if(result)'success' else 'deferred',detail=if(result)'Validated weekly snapshot committed locally for publication.' else 'Provider or validation failure; last validated snapshot retained. See workflow logs.'),state_file)
  cat('WP12G WEEKLY REFRESH:',if(result)'PASS' else 'DEFERRED','\n');invisible(result)
}
if(sys.nframe()==0L) wp12g_refresh(force='--force'%in%commandArgs(TRUE)||identical(tolower(Sys.getenv('WP12_FORCE')),'true'))
