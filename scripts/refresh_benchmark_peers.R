# WP11G: append only missing elapsed days, at most 395 age-days per peer.
# Integrity failure stops publication; provider failure retains previous complete snapshot.
wp11g_extend <- function(root, data_dir=file.path(root,'data/benchmarking'),
                         source_dir=file.path(root,'scripts/benchmarking'),
                         fetch=function(p,from,to) cranlogs::cran_downloads(packages=p,from=as.character(from),to=as.character(to))) {
    e <- new.env(parent=globalenv()); sys.source(file.path(source_dir,'WP11_benchmark_offline.R'),envir=e)
    regfile <- file.path(data_dir,'frozen_peer_registry.csv'); checksum <- '126c0db33ae1bcef49c5654259766b95'
    stopifnot(identical(unname(tools::md5sum(regfile)),checksum),identical(trimws(readLines(file.path(data_dir,'peer_registry_md5.txt'),warn=FALSE)),checksum))
    reg <- read.csv(regfile,stringsAsFactors=FALSE,colClasses='character',na.strings='')
    approved <- reg[reg$review_status=='include',,drop=FALSE]
    stopifnot(nrow(reg)==78L,nrow(approved)==24L,length(unique(approved$peer))==13L,all(approved$release_status=='verified'))
    cutoff <- e$wp11_internal(root)$cutoff
    folder <- file.path(data_dir,'peer_data'); ap <- file.path(data_dir,'peer_retrieval_audit.csv'); mp <- file.path(folder,'peer_checksums.csv')
    a <- read.csv(ap,stringsAsFactors=FALSE); m <- read.csv(mp,stringsAsFactors=FALSE)
    stopifnot(nrow(a)==13L,nrow(m)==13L,!anyDuplicated(a$peer),!anyDuplicated(m$file),
        setequal(a$peer,approved$peer),all(a$cache_file==paste0(a$peer,'.csv')),setequal(a$cache_file,m$file),
        identical(unname(tools::md5sum(file.path(folder,m$file))),as.character(m$md5)))
    old <- vector('list',nrow(a)); targets <- as.Date(rep(NA_character_,nrow(a)))
    for(i in seq_len(nrow(a))) {
        p <- a$peer[i]; start <- unique(as.Date(approved$release_date[approved$peer==p])); end <- as.Date(a$to[i]);
        stopifnot(length(start)==1L,start==as.Date(a$from[i]),end>=start,end<=start+394L)
        d <- e$wp11_validate(read.csv(file.path(folder,a$cache_file[i]),stringsAsFactors=FALSE))
        stopifnot(all(d$package==p),identical(as.character(d$date),as.character(seq.Date(start,end,by='day'))))
        old[[i]] <- d; targets[i] <- min(cutoff,start+394L)
    }
    needs <- which(as.Date(a$to)<targets)
    if(!length(needs)) {cat('WP11G PEER REFRESH: PASS | no missing elapsed days\n');return(invisible(TRUE))}
    # All candidate updates are staged in memory before any file is changed.
    new <- old
    for(i in needs) {
        p <- a$peer[i]; from <- as.Date(a$to[i])+1L; to <- targets[i]
        result <- tryCatch({
            q <- fetch(p,from,to)
            stopifnot(all(c('package','date','count') %in% names(q)))
            d <- e$wp11_validate(data.frame(package=q$package,date=q$date,downloads=q$count))
            stopifnot(all(d$package==p),identical(as.character(d$date),as.character(seq.Date(from,to,by='day'))))
            d
        },error=function(err) {message('WP11G PEER REFRESH DEFERRED | ',p,' | ',conditionMessage(err));NULL})
        if(is.null(result)) {cat('WP11G PEER REFRESH: DEFERRED | previous verified snapshot retained\n');return(invisible(FALSE))}
        new[[i]] <- rbind(old[[i]],result)
        stopifnot(identical(head(new[[i]],nrow(old[[i]]))$downloads,old[[i]]$downloads),
            identical(as.character(new[[i]]$date),as.character(seq.Date(as.Date(a$from[i]),to,by='day'))))
        a$to[i] <- as.character(to); a$status[i] <- 'extended'
        cat('WP11G candidate extension |',p,'|',from,'to',to,'|',nrow(result),'days\n')
    }
    stage <- tempfile('wp11_peer_stage_');stopifnot(dir.create(stage));on.exit(unlink(stage,recursive=TRUE),add=TRUE)
    files <- a$cache_file[needs]; dest <- c(file.path(folder,files),ap,mp)
    pending <- file.path(stage,c(files,basename(ap),basename(mp)))
    for(j in seq_along(needs)) write.csv(new[[needs[j]]],pending[j],row.names=FALSE)
    for(j in seq_along(files)) m$md5[match(files[j],m$file)] <- unname(tools::md5sum(pending[j]))
    write.csv(a,pending[length(files)+1L],row.names=FALSE);write.csv(m,tail(pending,1),row.names=FALSE)
    backup <- file.path(stage,paste0('backup_',seq_along(dest)))
    stopifnot(all(file.copy(dest,backup,overwrite=FALSE)))
    ok <- FALSE
    on.exit(if(!ok) { if(!all(file.copy(backup,dest,overwrite=TRUE))) warning('WP11 rollback failed; do not publish') },add=TRUE,after=FALSE)
    stopifnot(all(file.copy(pending,dest,overwrite=TRUE)),identical(unname(tools::md5sum(file.path(folder,m$file))),as.character(m$md5)))
    ok <- TRUE
    cat('WP11G PEER REFRESH: PASS |',length(needs),'peers;',sum(vapply(needs,function(i)nrow(new[[i]])-nrow(old[[i]]),integer(1))),'new days\n')
    invisible(TRUE)
}
if(sys.nframe()==0L) wp11g_extend(getwd())
