# WP11G offline preview builder. No downloads, no changes in repository.
wp11g_production_build <- function(project_directory, source_directory, data_directory, output) {
    root <- normalizePath(project_directory,winslash='/',mustWork=TRUE)
    source_dir <- normalizePath(source_directory,winslash='/',mustWork=TRUE)
    bundle <- normalizePath(data_directory,winslash='/',mustWork=TRUE)
    stopifnot(requireNamespace('jsonlite',quietly=TRUE),dir.exists(file.path(root,'.git')))
    parent <- normalizePath(dirname(output),winslash='/',mustWork=TRUE)
    inside <- parent==root || startsWith(paste0(parent,'/'),paste0(root,'/'))
    if(inside) stopifnot(parent==file.path(root,'docs'),basename(output)=='benchmarking.html')
    out <- file.path(parent,basename(output)); stopifnot(tolower(tools::file_ext(out))=='html')
    registry <- file.path(bundle,'frozen_peer_registry.csv')
    expected <- trimws(readLines(file.path(bundle,'peer_registry_md5.txt'),warn=FALSE))
    stopifnot(length(expected)==1L,identical(unname(tools::md5sum(registry)),expected),
        identical(expected,'126c0db33ae1bcef49c5654259766b95'))
    reg <- read.csv(registry,stringsAsFactors=FALSE,colClasses='character',na.strings='')
    approved <- reg[reg$review_status=='include',,drop=FALSE]
    stopifnot(nrow(reg)==78L,nrow(approved)==24L,length(unique(approved$peer))==13L,
        all(approved$release_status=='verified'),!any(reg$review_status=='pending'))
    env <- new.env(parent=globalenv())
    sys.source(file.path(source_dir,'WP11_benchmark_offline.R'),envir=env)
    work <- tempfile('wp11g_');stopifnot(dir.create(work));on.exit(unlink(work,recursive=TRUE),add=TRUE)
    z <- env$wp11_external_offline(root,registry,file.path(bundle,'peer_data'),work,file.path(bundle,'peer_retrieval_audit.csv'))
    b <- z$benchmarks; stopifnot(nrow(b)==270L,nrow(z$detail)==144L,
        !anyDuplicated(b[c('target','horizon_days','cohort','sensitivity')]),
        all(is.na(b$percentile[b$n<5L])),
        all(is.na(b$percentile[b$status %in% c('partial_cohort','target_window_unavailable')])))
    # The audit applies ONLY to the independently reconciled baseline snapshot.
    audit <- jsonlite::fromJSON(file.path(bundle,'daily_reconciliation.json'),simplifyVector=FALSE)
    logo <- file.path(root,'docs/assets/kwasu-logo.png')
    data <- list(cutoff=as.character(z$internal$cutoff),peer_snapshot_cutoff=max(z$coverage$to_date),
        registry_md5=expected,benchmarks=b,detail=z$detail,registry=reg,coverage=z$coverage,
        metrics=z$internal$metrics,trajectories=z$internal$trajectories,momentum=z$internal$momentum,
        audit=audit,crest=paste0('data:image/png;base64,',jsonlite::base64_enc(readBin(logo,'raw',n=file.info(logo)$size))))
    payload <- jsonlite::toJSON(data,dataframe='rows',auto_unbox=TRUE,na='null',null='null',digits=NA)
    # Escape HTML-significant opening tags so injected JSON cannot close the script.
    payload <- paste(strsplit(as.character(payload),'<',fixed=TRUE)[[1L]],collapse='\\u003c')
    template <- paste(readLines(file.path(source_dir,'benchmark_template.html'),warn=FALSE,encoding='UTF-8'),collapse='\n')
    marker <- '__WP11_DATA__'; pieces <- strsplit(template,marker,fixed=TRUE)[[1L]]
    stopifnot(length(pieces)==2L)
    tmp <- tempfile('wp11g_html_',tmpdir=parent,fileext='.html')
    on.exit(unlink(tmp),add=TRUE)
    writeLines(enc2utf8(paste0(pieces[1L],payload,pieces[2L])),tmp,useBytes=TRUE)
    stopifnot(file.info(tmp)$size>10000,file.copy(tmp,out,overwrite=TRUE))
    cat('WP11G PRODUCTION BUILD: PASS |',out,'\n')
    cat('Target cutoff:',as.character(z$internal$cutoff),'| Latest cached peer date:',max(z$coverage$to_date),'\n')
    invisible(list(output=out,results=z))
}

wp11g_link_pages <- function(root) {
    add_link <- function(path, marker, link) {
        h <- paste(readLines(path,warn=FALSE,encoding='UTF-8'),collapse='\n')
        if(!grepl(marker,h,fixed=TRUE)) {
            stopifnot(length(gregexpr('</header>',h,fixed=TRUE)[[1]])==1L,grepl('</header>',h,fixed=TRUE))
            h <- sub('</header>',paste0(marker,link,'</header>'),h,fixed=TRUE)
            writeLines(enc2utf8(h),path,useBytes=TRUE)
        }
    }
    add_link(file.path(root,'docs/index.html'),'<!-- wp11-benchmark-link -->',
        '<p><a href="benchmarking.html"><strong>Explore comparative research software adoption</strong></a></p>')
    add_link(file.path(root,'docs/international-reach.html'),'<!-- wp11-benchmark-link -->',
        '<p><a href="benchmarking.html">Comparative adoption</a></p>')
    p <- file.path(root,'README.md'); m <- readLines(p,warn=FALSE,encoding='UTF-8')
    if(!any(grepl('<!-- wp11-benchmark-link -->',m,fixed=TRUE)))
        writeLines(enc2utf8(c(m,'','<!-- wp11-benchmark-link -->','## Comparative adoption','',
            '[Age-matched benchmarking dashboard](https://ilovemaths.github.io/R-package-download-tracker/benchmarking.html)',
            '', 'Frozen methodological peer cohorts; descriptive download-event comparisons, not scientific quality rankings.')),p,useBytes=TRUE)
    cat('WP11G NAVIGATION: PASS\n')
}
if(sys.nframe()==0L) {
    wp11g_production_build(getwd(),'scripts/benchmarking','data/benchmarking','docs/benchmarking.html')
    wp11g_link_pages(getwd())
}
