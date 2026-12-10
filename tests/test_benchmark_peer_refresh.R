# Synthetic retrieval acceptance tests: no network, no repository mutations.
wp11g_refresh_tests <- function(bundle_root) {
    bundle_root <- normalizePath(bundle_root,winslash='/',mustWork=TRUE)
    src <- file.path(bundle_root,'scripts/benchmarking')
    original <- file.path(bundle_root,'data/benchmarking')
    env <- new.env(parent=globalenv());sys.source(file.path(bundle_root,'scripts/refresh_benchmark_peers.R'),envir=env)
    work <- tempfile('wp11_refresh_test_');stopifnot(dir.create(work));on.exit(unlink(work,recursive=TRUE),add=TRUE)
    data <- file.path(work,'benchmarking');stopifnot(dir.create(data))
    files <- list.files(original,recursive=TRUE,full.names=FALSE)
    for(f in files) {dir.create(dirname(file.path(data,f)),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(file.path(original,f),file.path(data,f)))}
    a_path <- file.path(data,'peer_retrieval_audit.csv');m_path <- file.path(data,'peer_data/peer_checksums.csv')
    a <- read.csv(a_path,stringsAsFactors=FALSE);m <- read.csv(m_path,stringsAsFactors=FALSE)
    baseline <- jsonlite::fromJSON(file.path(data,'daily_reconciliation.json'))$peer_coverage
    stopifnot(nrow(baseline)==13L)
    for(i in seq_len(nrow(a))) {
        p <- a$peer[i];end <- baseline$to_date[match(p,baseline$peer)];f <- file.path(data,'peer_data',a$cache_file[i]);d <- read.csv(f,stringsAsFactors=FALSE)
        d <- d[as.Date(d$date)<=as.Date(end),,drop=FALSE];write.csv(d,f,row.names=FALSE)
        a$to[i] <- end;m$md5[match(a$cache_file[i],m$file)] <- unname(tools::md5sum(f))
    }
    write.csv(a,a_path,row.names=FALSE);write.csv(m,m_path,row.names=FALSE)
    dir.create(file.path(work,'data/cran'),recursive=TRUE)
    releases <- c(risdr='2026-07-28',spfcICOMP='2026-09-03',ssurvdr='2026-10-21')
    make_target <- function(cutoff) {
        d <- do.call(rbind,lapply(names(releases),function(p) data.frame(package=p,date=seq.Date(as.Date(releases[[p]]),as.Date(cutoff),by='day'),downloads=1L)))
        write.csv(d,file.path(work,'data/cran/daily_downloads_full.csv'),row.names=FALSE)
    }
    make_target('2026-12-02')
    stopifnot(isTRUE(env$wp11g_extend(work,data,src,fetch=function(...)stop('Unexpected network request'))))
    make_target('2026-12-12')
    paths <- file.path(data,files);before <- unname(tools::md5sum(paths));calls <- 0L
    fetch <- function(p,from,to) {calls <<- calls+1L;data.frame(package=p,date=seq.Date(from,to,by='day'),count=1L)}
    failure <- function(p,from,to) {q <- fetch(p,from,to);if(calls==2L) q <- q[-1L,,drop=FALSE];q}
    stopifnot(identical(env$wp11g_extend(work,data,src,fetch=failure),FALSE),calls==2L,identical(before,unname(tools::md5sum(paths))))
    calls <- 0L
    stopifnot(isTRUE(env$wp11g_extend(work,data,src,fetch=fetch)),calls==3L)
    updated <- read.csv(a_path,stringsAsFactors=FALSE)
    n <- as.integer(as.Date(updated$to)-as.Date(updated$from))+1L
    stopifnot(sum(n)==4693L+28L,all(n<=395L),all(updated$to[match(c('OSIRCR','ppmSDR'),updated$peer)]=='2026-12-12'),n[match('bigPLScox',updated$peer)]==395L)
    stopifnot(isTRUE(env$wp11g_extend(work,data,src,fetch=function(...)stop('Unexpected repeated request'))))
    f <- file.path(data,'peer_data',updated$cache_file[1]);cat('corruption\n',file=f,append=TRUE)
    stopifnot(inherits(try(env$wp11g_extend(work,data,src,fetch=function(...)stop('Unexpected request')),silent=TRUE),'try-error'))
    cat('WP11G PEER EXTENSION TESTS: PASS | no-op, missing-day rejection, rollback, bounded append, cache integrity\n')
    invisible(TRUE)
}
if(sys.nframe()==0L) wp11g_refresh_tests(getwd())
