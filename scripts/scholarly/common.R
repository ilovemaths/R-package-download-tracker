# WP12G: validated snapshot, persistent human decisions, deterministic renderer.
wp12g_packages <- c('risdr','spfcICOMP','ssurvdr')
wp12g_stamp <- function() format(Sys.time(),'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
wp12g_read <- function(p) jsonlite::fromJSON(p,simplifyVector=TRUE)
wp12g_write <- function(x,p) {
  tmp <- tempfile(tmpdir=dirname(p)); on.exit(unlink(tmp),add=TRUE)
  jsonlite::write_json(x,tmp,dataframe='rows',auto_unbox=TRUE,na='null',null='null',digits=NA)
  invisible(wp12g_read(tmp))
  # On Windows rename cannot replace an existing file reliably; retain a backup.
  bak <- tempfile(tmpdir=dirname(p)); had <- file.exists(p)
  if(had) stopifnot(file.copy(p,bak)); on.exit(unlink(bak),add=TRUE)
  if(!file.rename(tmp,p)) {
    if(!file.copy(tmp,p,overwrite=TRUE)) {if(had) file.copy(bak,p,overwrite=TRUE);stop('Snapshot write failed')}
  }
  invisible(p)
}
wp12g_key <- function(x) paste(x$package,x$work_key,sep='|')
wp12g_decisions <- function(d,path) {
  a <- read.csv(path,colClasses='character',na.strings=NULL,check.names=FALSE)
  fields <- c('decision','self_citation_status','application_evidence','review_source','review_reason','software_citation_verified','independent_application_verified')
  stopifnot(all(c('package','work_key',fields)%in%names(a)),!anyDuplicated(wp12g_key(a)),all(a$package%in%wp12g_packages),all(wp12g_key(a)%in%wp12g_key(d$publications)))
  for(f in fields[6:7]) stopifnot(all(a[[f]]%in%c('TRUE','FALSE')))
  verified <- a$software_citation_verified=='TRUE' | a$independent_application_verified=='TRUE'
  stopifnot(all(!a$decision[verified]%in%c('pending','identity_record_not_external','unrelated','mention_only')),all(nzchar(a$review_source[verified])),all(nzchar(a$review_reason[verified])),all(nzchar(a$application_evidence[a$independent_application_verified=='TRUE'])),all(a$self_citation_status[a$independent_application_verified=='TRUE']=='independent'))
  q <- d$publications; match_a <- match(wp12g_key(q),wp12g_key(a)); found <- !is.na(match_a)
  q$software_citation_verified <- rep('FALSE',nrow(q));q$independent_application_verified <- rep('FALSE',nrow(q))
  for(f in fields) q[[f]][found] <- a[[f]][match_a[found]]
  own <- tolower(q$work_doi)%in%tolower(c(d$identities$doi,d$pending$related_identifier))
  stopifnot(all(q$software_citation_verified[own]=='FALSE'),all(q$independent_application_verified[own]=='FALSE'))
  q$decision[own] <- 'identity_record_not_external';q$self_citation_status[own] <- 'not_applicable'
  d$publications <- q
  for(p in wp12g_packages) {
    i <- d$summary$package==p; z <- q[q$package==p,,drop=FALSE]
    d$summary$external_citations_identified[i] <- length(unique(z$work_key[z$software_citation_verified=='TRUE']))
    d$summary$independent_applications_identified[i] <- length(unique(z$work_key[z$independent_application_verified=='TRUE']))
  };d
}
wp12g_validate <- function(d) {
  stopifnot(setequal(d$summary$package,wp12g_packages),nrow(d$summary)==3L,!anyDuplicated(d$summary$package),!anyDuplicated(d$identities[c('package','doi')]),!anyDuplicated(wp12g_key(d$publications)),!anyDuplicated(d$contributors[c('package','login')]),all(d$identities$identity_status%in%c('software_identity_matched','method_identity_matched')),all(d$pending$related_identifier %in% d$relationships$related_identifier),!any(tolower(d$pending$related_identifier)%in%tolower(d$identities$doi)),all(d$summary$direct_required<=d$summary$recursive_required_unique),sum(d$graph$edges)>0,d$meta$canonical_packages>0)
  for(p in wp12g_packages) {
    s <- d$summary[d$summary$package==p,,drop=FALSE]; i <- d$identities[d$identities$package==p,,drop=FALSE]; c <- d$contributors[d$contributors$package==p,,drop=FALSE]
    stopifnot(s$software_dois==sum(i$role!='method'),s$method_associations==sum(i$role=='method'),s$pending_identifiers==sum(d$pending$package==p),s$human_accounts==sum(c$account_type=='User'),s$bot_accounts==sum(c$account_type=='Bot'),s$non_owner_human_accounts==sum(c$account_type=='User' & c$is_repo_owner=='FALSE'))
  }; invisible(TRUE)
}
wp12g_due <- function(state,now=Sys.time()) {
  t <- as.POSIXct(state$attempt_utc,format='%Y-%m-%dT%H:%M:%SZ',tz='UTC');stopifnot(!is.na(t));as.numeric(difftime(now,t,units='days'))>=7
}
