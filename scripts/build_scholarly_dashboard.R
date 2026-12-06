# R-only, offline production builder. Run after the other dashboard builders.
wp12g_build <- function(root=getwd(),output=file.path(root,'docs/scholarly-impact.html'),link=TRUE) {
  source(file.path(root,'scripts/scholarly/common.R'),local=TRUE)
  dat <- file.path(root,'data/scholarly');d <- wp12g_read(file.path(dat,'current.json'))
  d <- wp12g_decisions(d,file.path(dat,'review_decisions.csv'));wp12g_validate(d)
  d$state <- wp12g_read(file.path(dat,'refresh_state.json'))
  logo <- file.path(root,'docs/assets/kwasu-logo.png'); stopifnot(file.exists(logo))
  h <- paste(readLines(file.path(root,'scripts/scholarly/template.html'),warn=FALSE,encoding='UTF-8'),collapse='\n')
  replace <- function(h,marker,value) {p <- strsplit(h,marker,fixed=TRUE)[[1L]];stopifnot(length(p)==2L);paste0(p[1L],value,p[2L])}
  payload <- as.character(jsonlite::toJSON(d,dataframe='rows',auto_unbox=TRUE,na='null',null='null',digits=NA));payload <- paste(strsplit(payload,'<',fixed=TRUE)[[1L]],collapse='\\u003c')
  h <- replace(h,'__DATA__',payload);h <- replace(h,'__CREST__',jsonlite::base64_enc(readBin(logo,'raw',n=file.info(logo)$size)))
  writeLines(enc2utf8(h),output,useBytes=TRUE);stopifnot(file.info(output)$size>10000)
  if(link) {
    marker <- '<!-- wp12-scholarly-link -->'; block <- paste0(marker,'<p><a href="scholarly-impact.html"><strong>Scholarly and software ecosystem impact</strong></a></p>')
    for(p in file.path(root,'docs',c('index.html','international-reach.html','benchmarking.html'))) {
      h <- paste(readLines(p,warn=FALSE,encoding='UTF-8'),collapse='\n');if(!grepl(marker,h,fixed=TRUE)){stopifnot(grepl('</header>',h,fixed=TRUE));h <- sub('</header>',paste0(block,'</header>'),h,fixed=TRUE);writeLines(enc2utf8(h),p,useBytes=TRUE)}
    }
    p <- file.path(root,'README.md');h <- readLines(p,warn=FALSE,encoding='UTF-8');if(!any(grepl(marker,h,fixed=TRUE)))writeLines(enc2utf8(c(h,'',marker,'## Scholarly and software ecosystem impact','','[Scholarly impact dashboard](https://ilovemaths.github.io/R-package-download-tracker/scholarly-impact.html)','','Verified DOI registry, bounded scholarly discovery, CRAN dependencies and public contributor evidence.')),p,useBytes=TRUE)
  };cat('WP12G PRODUCTION BUILD: PASS\n');invisible(d)
}
if(sys.nframe()==0L) wp12g_build()
