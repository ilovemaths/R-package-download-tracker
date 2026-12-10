source('scripts/refresh_cran.R')
start <- as.Date('2026-01-01'); end <- start+19L
p <- 'example'; path <- tempfile(fileext='.csv'); calls <- list()
fetch <- function(packages,from,to) {
  calls[[length(calls)+1L]] <<- c(from,to)
  d <- seq.Date(as.Date(from),as.Date(to),by='day')
  data.frame(package=packages,date=d,count=rep(2,length(d)))
}
raw <- refresh_cran_raw(p,start,end,fetch,path)
stopifnot(nrow(raw)==20L,sum(raw$count)==40,length(calls)==1L)
write.csv(data.frame(package=raw$package,date=raw$date,downloads=raw$count),path,row.names=FALSE)
calls <- list()
raw2 <- refresh_cran_raw(p,start,end+1L,fetch,path)
stopifnot(nrow(raw2)==21L,sum(raw2$count)==42,length(calls)==1L,as.Date(calls[[1]][1])==end+1L-13L)
bad <- function(packages,from,to) {d<-seq.Date(as.Date(from),as.Date(to),by='day');data.frame(package=packages,date=d[-1],count=rep(2,length(d)-1L))}
# Test missing dates without retry delay by testing a malformed archive.
write.csv(data.frame(package=raw$package[-2],date=raw$date[-2],downloads=raw$count[-2]),path,row.names=FALSE)
stopifnot(inherits(try(refresh_cran_raw(p,start,end,fetch,path),silent=TRUE),'try-error'))
unlink(path)
cat('Incremental CRAN tests: PASS\n')
