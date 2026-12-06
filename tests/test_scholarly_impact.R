source('scripts/scholarly/common.R');source('scripts/scholarly/cran_graph.R')
wp12_tests();wp12_cran_snapshot_tests()
stopifnot(identical(unname(tools::md5sum('data/scholarly/baseline.json')),'4833b601e0ec2df67245b13ae426585d'))
d<-wp12g_read('data/scholarly/baseline.json');wp12g_validate(d);stopifnot(nrow(d$identities)==10L,sum(d$identities$role!='method')==8L,length(unique(d$identities$doi))==9L,sum(d$graph$edges)==254206L,d$meta$canonical_packages==25931L)
s<-wp12g_read('data/scholarly/refresh_state.json'); t<-as.POSIXct(s$attempt_utc,format='%Y-%m-%dT%H:%M:%SZ',tz='UTC');stopifnot(!wp12g_due(s,t+6*86400),wp12g_due(s,t+7*86400))
# Decisions must not convert package records into external citations.
a<-read.csv('data/scholarly/review_decisions.csv',colClasses='character',na.strings=NULL);a<-a[wp12g_key(a)%in%wp12g_key(d$publications),,drop=FALSE];f<-tempfile();write.csv(a,f,row.names=FALSE);q<-wp12g_decisions(d,f);stopifnot(all(q$summary$external_citations_identified==0L));a$software_citation_verified[1]<-'TRUE';write.csv(a,f,row.names=FALSE);stopifnot(inherits(try(wp12g_decisions(d,f),silent=TRUE),'try-error'));a$software_citation_verified[1]<-'FALSE'
# A new candidate remains pending; only an explicit evidence-backed decision counts.
x<-d$publications[1,,drop=FALSE];x$work_key<-'doi:10.1234/example';x$work_doi<-'10.1234/example';x$decision<-'pending';x$self_citation_status<-'unknown';x$review_source<-'';x$review_reason<-'';d$publications<-rbind(d$publications,x);write.csv(a,f,row.names=FALSE);q<-wp12g_decisions(d,f);stopifnot(sum(q$summary$external_citations_identified)==0L);y<-a[1,,drop=FALSE];y$work_key<-x$work_key;y$decision<-'verified_software_citation';y$software_citation_verified<-'TRUE';y$review_source<-'synthetic fixture';y$review_reason<-'exact reference confirmed';a<-rbind(a,y);write.csv(a,f,row.names=FALSE);q<-wp12g_decisions(d,f);stopifnot(sum(q$summary$external_citations_identified)==1L);unlink(f)
cat('WP12G SYNTHETIC TESTS: PASS | baseline, weekly gate, identity exclusion, pending and reviewed evidence\n')
# Full refresh with injected fixtures: no internet, no project changes.
local({
 root<-getwd();t<-tempfile('wp12g_test_');dir.create(t);on.exit(unlink(t,recursive=TRUE),add=TRUE)
 for(p in c('scripts/scholarly/common.R','scripts/scholarly/cran_graph.R','data/scholarly/current.json','data/scholarly/baseline.json','data/scholarly/refresh_state.json','data/scholarly/review_decisions.csv')) {
   dir.create(dirname(file.path(t,p)),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(file.path(root,p),file.path(t,p)))
 }
 # Use baseline decisions, never later production decisions, in the fixture.
 b<-wp12g_read(file.path(t,'data/scholarly/baseline.json'));write_json_path<-file.path(t,'data/scholarly/current.json');wp12g_write(b,write_json_path)
 a<-b$publications[,c('package','work_key','decision','self_citation_status','application_evidence','review_source','review_reason')];a$software_citation_verified<-'FALSE';a$independent_application_verified<-'FALSE';write.csv(a,file.path(t,'data/scholarly/review_decisions.csv'),row.names=FALSE)
 env<-new.env();sys.source(file.path(root,'scripts/refresh_scholarly_impact.R'),env)
 cran<-function(){db<-data.frame(Package=c(wp12g_packages,'fixtureA','fixtureB'),Version='1.0',Depends='',Imports=c('','','','risdr','fixtureA'),LinkingTo='',Suggests='',Enhances='');list(db=db,raw_rows=5L,duplicate_names=0L,source_md5='fixture',retrieved_utc='2026-12-12T00:00:00Z')}
 fetch<-function(tag,url,query,github){p<-strsplit(tag,' ',fixed=TRUE)[[1L]][1L];doi<-paste0('10.32614/cran.package.',tolower(p));if(grepl('GitHub repository',tag,fixed=TRUE))return(list(full_name=paste0('ilovemaths/',p),stargazers_count=1L,forks_count=0L,subscribers_count=0L));if(grepl('contributors',tag,fixed=TRUE))return(list(list(login='ilovemaths',type='User',contributions=1L)));if(grepl('exact DOI',tag,fixed=TRUE))return(list(message=list(DOI=doi,title=list(p),`is-referenced-by-count`=1L,`reference-count`=2L)));list(message=list(items=list(list(DOI=paste0('10.1234/',p),title=list(paste('Application of',p)),author=list(),reference=list(list(DOI=doi)),published=list(`date-parts`=list(list(2026L)))))))}
 stopifnot(isTRUE(env$wp12g_refresh(t,force=TRUE,fetch_override=fetch,cran_override=cran)))
 d<-wp12g_read(write_json_path);stopifnot(d$summary$recursive_required_unique[d$summary$package=='risdr']==2L,sum(d$summary$external_citations_identified)==0L,sum(d$publications$decision=='pending')==3L,all(d$summary$crossref_incoming==1L))
 before<-unname(tools::md5sum(write_json_path));stopifnot(identical(env$wp12g_refresh(t,force=FALSE,fetch_override=function(...)stop('must not request'),cran_override=function()stop('must not retrieve')),FALSE))
 stopifnot(identical(env$wp12g_refresh(t,force=TRUE,fetch_override=function(...)stop('synthetic outage'),cran_override=cran),FALSE),identical(unname(tools::md5sum(write_json_path)),before),wp12g_read(file.path(t,'data/scholarly/refresh_state.json'))$status=='deferred')
 cat('WP12G REFRESH FIXTURES: PASS | successful update, pending candidates, no-op gate, outage retention\n')
})
