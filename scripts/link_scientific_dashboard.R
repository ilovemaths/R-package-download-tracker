# Frozen evidence validation and idempotent navigation. No model fits or network calls.
wp13_link <- function(root=getwd(), link=TRUE) {
  manifest <- read.csv(file.path(root,'data/scientific/manifest.csv'),stringsAsFactors=FALSE)
  stopifnot(nrow(manifest)==14L,!anyDuplicated(manifest$path),
            all(grepl('^(data/scientific/[A-Za-z0-9_.-]+|docs/scientific-usefulness[.]html)$',manifest$path)),
            all(grepl('^[a-f0-9]{32}$',manifest$md5)))
  paths <- file.path(root,manifest$path)
  stopifnot(all(file.exists(paths)),identical(unname(tools::md5sum(paths)),manifest$md5))
  d <- read.csv(file.path(root,'data/scientific/pilot_results.csv'),stringsAsFactors=FALSE)
  a <- read.csv(file.path(root,'data/scientific/metric_reconciliation.csv'),stringsAsFactors=FALSE)
  stopifnot(nrow(d)==156L,all(d$status=='ok'),!anyDuplicated(d[c('scenario','replicate','task','method')]),
            sum(a$comparisons)==444L,all(a$max_abs_error<=1e-7))
  if(link) {
    marker <- '<!-- wp13-scientific-link -->'
    block <- paste0(marker,'<p><a href="scientific-usefulness.html"><strong>Scientific usefulness and computational evidence</strong></a></p>')
    for(p in file.path(root,'docs',c('index.html','international-reach.html','benchmarking.html','scholarly-impact.html'))) {
      h <- paste(readLines(p,warn=FALSE,encoding='UTF-8'),collapse='\n')
      if(!grepl(marker,h,fixed=TRUE)) {
        stopifnot(length(gregexpr('</header>',h,fixed=TRUE)[[1L]])==1L,grepl('</header>',h,fixed=TRUE))
        h <- sub('</header>',paste0(block,'</header>'),h,fixed=TRUE)
        writeLines(enc2utf8(h),p,useBytes=TRUE)
      }
    }
    p <- file.path(root,'README.md'); h <- readLines(p,warn=FALSE,encoding='UTF-8')
    if(!any(grepl(marker,h,fixed=TRUE))) writeLines(enc2utf8(c(h,'',marker,'## Scientific usefulness and computational evidence','','[Scientific usefulness dashboard](https://ilovemaths.github.io/R-package-download-tracker/scientific-usefulness.html)','','Frozen developer-led engineering pilot, independent metric reconciliation and explicit scope limitations.')),p,useBytes=TRUE)
  }
  cat('WP13 FROZEN EVIDENCE VALIDATION: PASS | 156 procedures | 444 metric checks\n')
  invisible(TRUE)
}
if(sys.nframe()==0L) wp13_link()
