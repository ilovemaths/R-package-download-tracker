# WP11A-F: matched-age recorded CRAN download activity.
# No writes inside the repository. External peer downloads require a reviewed registry.
wp11_targets <- data.frame(
    package = c('risdr', 'spfcICOMP', 'ssurvdr'),
    release_date = as.Date(c('2026-07-28', '2026-09-03', '2026-10-21')),
    evidence = c('https://cran.r-project.org/web/packages/risdr/news/news.html',
                 'https://cran.r-project.org/web/packages/spfcICOMP/index.html',
                 'https://cran.r-project.org/web/packages/ssurvdr/index.html'),
    stringsAsFactors = FALSE
)
wp11_horizons <- c(7L, 30L, 42L, 90L, 180L, 365L)
wp11_floor <- as.Date('2012-10-01')
wp11_counts <- function(x) {
    y <- suppressWarnings(as.numeric(x))
    stopifnot(all(is.finite(y)), all(y >= 0), all(y == floor(y)))
    y
}
wp11_validate <- function(d) {
    stopifnot(all(c('package','date','downloads') %in% names(d)), nrow(d)>0L)
    d <- d[c('package','date','downloads')]
    d$package <- as.character(d$package)
    d$date <- as.Date(d$date)
    d$downloads <- wp11_counts(d$downloads)
    stopifnot(!anyNA(d$date), !anyNA(d$package), all(nzchar(d$package)),
              !anyDuplicated(d[c('package','date')]))
    d[order(d$package,d$date),,drop=FALSE]
}
wp11_window <- function(d, start, n) {
    days <- seq.Date(as.Date(start), by='day', length.out=n)
    i <- match(days,d$date)
    if(anyNA(i)) return(c(total=NA_real_, zero_days=NA_real_))
    x <- d$downloads[i]
    c(total=sum(x), zero_days=sum(x==0))
}
wp11_first_positive <- function(d, start) {
    z <- d$date[d$date>=start & d$downloads>0]
    if(length(z)) min(z) else as.Date(NA_character_)
}
wp11_age_metrics <- function(d, release, cutoff, horizons=wp11_horizons) {
    d <- wp11_validate(d)
    stopifnot(length(unique(d$package))==1L, !is.na(release), cutoff>=release)
    d <- d[d$date<=cutoff,,drop=FALSE]
    first <- wp11_first_positive(d,release)
    do.call(rbind,lapply(horizons,function(h) {
        a <- wp11_window(d,release,h)
        b <- if(is.na(first)) c(total=NA_real_,zero_days=NA_real_) else wp11_window(d,first,h)
        # No extrapolation for immature or incomplete windows.
        data.frame(package=unique(d$package), release_date=release,
                   first_positive_date=first, horizon_days=h,
                   release_total=unname(a['total']), release_zero_days=unname(a['zero_days']),
                   first_positive_total=unname(b['total']),
                   first_positive_zero_days=unname(b['zero_days']),
                   mean_per_day=unname(a['total'])/h,
                   status=if(release+h-1>cutoff) 'not_mature' else if(is.na(a['total'])) 'incomplete' else 'observed',
                   stringsAsFactors=FALSE)
    }))
}
wp11_percentile <- function(x, peers) {
    if(!is.finite(x) || !length(peers) || any(!is.finite(peers))) return(NA_real_)
    100*(sum(peers<x)+0.5*sum(peers==x))/length(peers)
}
wp11_peer_summary <- function(x, peers, minimum=5L) {
    n <- length(peers)
    p <- if(n>=minimum) wp11_percentile(x,peers) else NA_real_
    loo <- if(n>=minimum && is.finite(x)) vapply(seq_len(n),function(i) wp11_percentile(x,peers[-i]),numeric(1)) else NA_real_
    med <- if(n) median(peers) else NA_real_
    c(n=n, median=med, q25=if(n) unname(quantile(peers,.25)) else NA_real_,
      q75=if(n) unname(quantile(peers,.75)) else NA_real_, percentile=p,
      ratio_to_median=if(is.finite(x)&&is.finite(med)&&med>0) x/med else NA_real_,
      loo_min=if(all(is.na(loo))) NA_real_ else min(loo),
      loo_max=if(all(is.na(loo))) NA_real_ else max(loo))
}
wp11_tests <- function() {
    s <- as.Date('2026-01-01')
    d <- data.frame(package='fixture',date=s+0:59,downloads=c(0,rep(2,29),rep(4,30)))
    m <- wp11_age_metrics(d,s,s+59,c(7L,30L,42L,90L))
    stopifnot(m$release_total[1]==12, m$release_total[2]==58,
              m$first_positive_total[2]==62, m$release_zero_days[2]==1,
              is.na(m$release_total[4]), m$status[4]=='not_mature',
              is.na(wp11_window(d[-2,],s,7)['total']),
              wp11_percentile(2,c(1,2,2,3))==50,
              is.na(wp11_peer_summary(2,c(1,2,3))['percentile']),
              wp11_peer_summary(3,c(1,2,3,4,5))['percentile']==50,
              inherits(try(wp11_validate(rbind(d,d[1,])),silent=TRUE),'try-error'))
    cat('WP11 synthetic tests: PASS | age, missing dates, zeros, ties, cohort threshold, duplicates\n')
}
wp11_internal <- function(project_directory) {
    d <- wp11_validate(read.csv(file.path(project_directory,'data/cran/daily_downloads_full.csv'), stringsAsFactors=FALSE))
    p <- wp11_targets$package
    stopifnot(all(p %in% d$package))
    d <- d[d$package %in% p,,drop=FALSE]
    cutoff <- min(vapply(p,function(k) as.numeric(max(d$date[d$package==k])),numeric(1)))
    cutoff <- as.Date(cutoff,origin='1970-01-01')
    d <- d[d$date<=cutoff,,drop=FALSE]
    metrics <- do.call(rbind,lapply(seq_along(p),function(i) {
        wp11_age_metrics(d[d$package==p[i],],wp11_targets$release_date[i],cutoff)
    }))
    trajectories <- do.call(rbind,lapply(seq_along(p),function(i) {
        start <- wp11_targets$release_date[i]
        z <- d[d$package==p[i]&d$date>=start,,drop=FALSE]
        expected <- seq.Date(start,cutoff,by='day')
        stopifnot(identical(unname(as.character(z$date)),unname(as.character(expected))))
        data.frame(package=p[i],date=z$date,age_day=as.integer(z$date-start)+1L,
                   downloads=z$downloads,cumulative_downloads=cumsum(z$downloads))
    }))
    momentum <- do.call(rbind,lapply(p,function(k) {
        z <- trajectories[trajectories$package==k,]
        x <- z$downloads; n <- length(x)
        recent <- if(n>=30) sum(tail(x,30)) else NA_real_
        prior <- if(n>=60) sum(tail(head(x,n-30),30)) else NA_real_
        data.frame(package=k,age_days=n,total=sum(x),mean_daily=mean(x),median_daily=median(x),
                   sd_daily=if(n>1) sd(x) else NA_real_,positive_day_share=mean(x>0),
                   returned_zero_days=sum(x==0),recent_30=recent,previous_30=prior,
                   momentum_ratio=if(is.finite(prior)&&prior>0) recent/prior else NA_real_)
    }))
    list(metrics=metrics,trajectories=trajectories,momentum=momentum,cutoff=cutoff,daily=d)
}
# Offline stage: reviewed peer cohort only. Reuse verified bounded snapshots;
# no network requests or count-based cohort selection.
wp11_external_offline <- function(project_directory, registry_file, cache_directory, output_directory, retrieval_manifest) {
    wp11_tests()
    z <- wp11_internal(project_directory)
    reg <- read.csv(registry_file,stringsAsFactors=FALSE,colClasses='character',na.strings='')
    needed <- c('target','peer','tier','review_status','release_date','release_evidence','method_evidence','reason','lineage_id')
    stopifnot(all(needed %in% names(reg)), !anyDuplicated(reg[c('target','peer')]),
              all(reg$target %in% wp11_targets$package), all(reg$tier %in% c('direct','adjacent')),
              all(reg$review_status %in% c('include','exclude','pending')))
    if(any(reg$review_status=='pending')) stop('Resolve every pending review before fetching peer counts.')
    a <- reg[reg$review_status=='include',,drop=FALSE]
    stopifnot(nrow(a)>0L, !anyNA(a[needed]), all(nzchar(a$release_evidence)), all(nzchar(a$method_evidence)),
              all(nzchar(a$reason)),all(nzchar(a$lineage_id)),all(grepl('^[A-Za-z][A-Za-z0-9.]*$',a$peer)),
              !any(a$peer %in% wp11_targets$package), !anyDuplicated(a[c('target','lineage_id')]))
    a$release_date <- as.Date(a$release_date)
    stopifnot(!anyNA(a$release_date))
    for(p in unique(a$peer)) stopifnot(length(unique(a$release_date[a$peer==p]))==1L)
    dir.create(cache_directory,recursive=TRUE,showWarnings=FALSE)
    dir.create(output_directory,recursive=TRUE,showWarnings=FALSE)
    # Preserve exact reviewed decisions before collecting data.
    stopifnot(file.copy(registry_file,file.path(output_directory,'frozen_peer_registry.csv'),overwrite=FALSE))
    writeLines(as.character(tools::md5sum(registry_file)),file.path(output_directory,'peer_registry_md5.txt'))
    # Fixed, checksum-verified peer snapshots only. Never retrieve data here.
    stopifnot(dir.exists(cache_directory), file.exists(retrieval_manifest))
    manifest <- read.csv(file.path(cache_directory,'peer_checksums.csv'),stringsAsFactors=FALSE)
    retrieval_source <- read.csv(retrieval_manifest,stringsAsFactors=FALSE)
    stopifnot(nrow(manifest)==13L,nrow(retrieval_source)==13L,
        !anyDuplicated(manifest$file),!anyDuplicated(retrieval_source$peer),
        !anyDuplicated(retrieval_source$cache_file),
        setequal(retrieval_source$peer,unique(a$peer)),
        setequal(manifest$file,retrieval_source$cache_file),
        all(basename(manifest$file)==manifest$file))
    paths <- file.path(cache_directory,manifest$file)
    stopifnot(all(file.exists(paths)),identical(unname(tools::md5sum(paths)),as.character(manifest$md5)))
    peer_data <- list(); retrieval <- list(); coverage <- list()
    for(p in unique(a$peer)) {
        r <- retrieval_source[retrieval_source$peer==p,,drop=FALSE]
        start <- unique(a$release_date[a$peer==p]); end <- as.Date(r$to)
        stopifnot(start>=wp11_floor,as.Date(r$from)==start,end>=start,end<=start+394L)
        d <- wp11_validate(read.csv(file.path(cache_directory,r$cache_file),stringsAsFactors=FALSE))
        stopifnot(all(d$package==p),identical(unname(as.character(d$date)),unname(as.character(seq.Date(start,end,by='day')))))
        coverage[[p]] <- data.frame(peer=p,from_date=as.character(start),to_date=as.character(end),days=nrow(d),zero_days=sum(d$downloads==0))
        stopifnot(z$cutoff>=start)
        peer_data[[p]] <- d[d$date<=z$cutoff,,drop=FALSE]
        retrieval[[p]] <- data.frame(peer=p,status='validated_snapshot',from=start,to=min(end,z$cutoff),cache_file=r$cache_file)
    }
    write.csv(do.call(rbind,retrieval),file.path(output_directory,'peer_retrieval_audit.csv'),row.names=FALSE,na='')
    detail <- do.call(rbind,lapply(seq_len(nrow(a)),function(i) {
        r <- a[i,]; start <- r$release_date; t <- wp11_targets$release_date[match(r$target,wp11_targets$package)]
        era <- if(start<=t&&as.numeric(t-start)<=1096) 'contemporary' else 'other_era'
        if(!is.null(peer_data[[r$peer]])) m <- wp11_age_metrics(peer_data[[r$peer]],start,min(z$cutoff,max(peer_data[[r$peer]]$date))) else {
            m <- data.frame(package=r$peer,release_date=start,first_positive_date=as.Date(NA_character_),horizon_days=wp11_horizons,
                            release_total=NA_real_,release_zero_days=NA_real_,first_positive_total=NA_real_,first_positive_zero_days=NA_real_,mean_per_day=NA_real_,status='unavailable')
        }
        m$status[m$status=='not_mature' & start+m$horizon_days-1L<=z$cutoff] <- 'snapshot_not_covered'
        cbind(target=r$target,peer=r$peer,tier=r$tier,era=era,m)
    }))
    write.csv(detail,file.path(output_directory,'peer_age_window_metrics.csv'),row.names=FALSE,na='')
    out <- list()
    for(i in which(z$metrics$horizon_days!=42L)) {
        t <- z$metrics[i,]
        for(cohort in c('direct_contemporary','direct_all_eras','adjacent_contemporary','adjacent_all_eras','combined_contemporary','combined_all_eras')) {
            tier <- sub('_.*','',cohort)
            d <- detail[detail$target==t$package&detail$horizon_days==t$horizon_days&(tier=='combined' | detail$tier==tier),,drop=FALSE]
            if(endsWith(cohort,'contemporary')) d <- d[d$era=='contemporary',,drop=FALSE]
            for(sensitivity in c('release','first_positive','release_no_returned_zeros')) {
                field <- if(sensitivity=='first_positive') 'first_positive_total' else 'release_total'
                keep <- is.finite(d[[field]]) & !is.na(d$first_positive_date); x <- t[[field]]
                unavailable <- sum(!keep)
                zero_excluded <- 0L
                if(sensitivity=='release_no_returned_zeros') {
                    zero_excluded <- sum(keep & !is.na(d$release_zero_days) & d$release_zero_days>0)
                    keep <- keep&!is.na(d$release_zero_days)&d$release_zero_days==0
                    if(is.na(t$release_zero_days)||t$release_zero_days!=0) x <- NA_real_
                }
                vals <- d[[field]][keep]
                v <- wp11_peer_summary(x,vals)
                # Avoid headline rankings when approved peer data are missing.
                status <- if(!is.finite(x)) 'target_window_unavailable' else if(length(vals)<5) 'insufficient_peers' else if(unavailable>0L) 'partial_cohort' else if(length(vals)<10) 'exploratory_small_cohort' else 'descriptive_benchmark'
                if(status %in% c('partial_cohort','target_window_unavailable')) v[c('percentile','loo_min','loo_max')] <- NA_real_
                out[[length(out)+1L]] <- cbind(data.frame(target=t$package,horizon_days=t$horizon_days,cohort=cohort,sensitivity=sensitivity,
                    target_total=x,approved_peers=nrow(d),unavailable_peers=unavailable,zero_excluded_peers=zero_excluded,status=status),as.data.frame(as.list(v)))
            }
        }
    }
    summary <- do.call(rbind,out)
    write.csv(summary,file.path(output_directory,'external_benchmarks.csv'),row.names=FALSE,na='')
    writeLines(c(paste('Reference cutoff:',z$cutoff),paste('Cache:',normalizePath(cache_directory,winslash='/',mustWork=TRUE)),
                 paste('Generated UTC:',format(Sys.time(),tz='UTC',usetz=TRUE)),capture.output(sessionInfo())),file.path(output_directory,'external_provenance.txt'))
    cat('WP11 EXTERNAL ANALYSIS COMPLETE | inspect cohort statuses; unavailable ranks are not failures\n')
    invisible(list(benchmarks=summary,detail=detail,retrieval=do.call(rbind,retrieval),coverage=do.call(rbind,coverage),internal=z))
}
