# Incremental CRAN retrieval for the validated WP3 analytics engine.
# Keep provider-returned zeroes; never manufacture missing observations.
refresh_cran_raw <- function(packages, start_date, end_date,
                             fetch = cranlogs::cran_downloads,
                             archive = 'data/cran/daily_downloads_full.csv',
                             overlap = 14L) {
  stopifnot(length(packages) > 0L, !anyDuplicated(packages),
            start_date <= end_date, overlap >= 1L)
  validate <- function(x, pkg, from, to) {
    stopifnot(all(c('package','date','count') %in% names(x)))
    x <- x[c('package','date','count')]
    x$date <- as.Date(x$date)
    expected <- seq.Date(from, to, by = 'day')
    stopifnot(nrow(x) == length(expected), !anyNA(x),
              all(x$package == pkg), !anyDuplicated(x$date),
              setequal(x$date, expected), is.numeric(x$count),
              all(is.finite(x$count)), all(x$count >= 0),
              all(x$count == floor(x$count)))
    x
  }
  old <- data.frame(package=character(), date=as.Date(character()), count=numeric())
  if (file.exists(archive)) {
    x <- read.csv(archive, stringsAsFactors=FALSE)
    stopifnot(all(c('package','date','downloads') %in% names(x)))
    old <- data.frame(package=x$package, date=as.Date(x$date), count=x$downloads)
    stopifnot(!anyNA(old), !anyDuplicated(old[c('package','date')]),
              all(old$date >= start_date), all(old$date <= end_date),
              is.numeric(old$count), all(is.finite(old$count)),
              all(old$count >= 0), all(old$count == floor(old$count)))
    # Prevent inadvertent loss of previously registered packages.
    stopifnot(all(old$package %in% packages))
  }
  result <- lapply(packages, function(pkg) {
    past <- old[old$package == pkg, , drop=FALSE]
    if (nrow(past)) {
      past <- validate(past, pkg, start_date, max(past$date))
      from <- max(start_date, min(max(past$date)+1L, end_date-overlap+1L))
    } else from <- start_date
    fresh <- list()
    while (from <= end_date) {
      to <- min(end_date, as.Date(paste0(format(from,'%Y'),'-12-31')))
      cat('CRAN refresh:', pkg, format(from), 'to', format(to), '\n')
      for (attempt in seq_len(3L)) {
        response <- tryCatch(validate(fetch(packages=pkg, from=as.character(from),
                                             to=as.character(to)), pkg, from, to),
                             error=function(e) e)
        if (!inherits(response,'error')) break
        if (attempt < 3L) Sys.sleep(2^attempt)
      }
      if (inherits(response,'error')) stop('CRAN retrieval failed for ',pkg,': ',conditionMessage(response))
      fresh[[length(fresh)+1L]] <- response
      from <- to+1L
    }
    fresh <- do.call(rbind, fresh)
    combined <- rbind(past[!past$date %in% fresh$date, , drop=FALSE], fresh)
    validate(combined, pkg, start_date, end_date)
  })
  raw <- do.call(rbind,result)
  raw[order(raw$package,raw$date),,drop=FALSE]
}

run_incremental_cran <- function() {
  # Load only the function definition, not the original auto-execution call.
  expr <- as.list(parse('scripts/track_cran_downloads.R', keep.source=FALSE))
  assignment <- function(x, name) is.call(x) && length(x)==3L &&
    identical(x[[1L]],as.name('<-')) && identical(x[[2L]],as.name(name))
  idx <- which(vapply(expr,assignment,logical(1),name='cran_engine'))
  stopifnot(length(idx)==1L)
  env <- new.env(parent=environment(run_incremental_cran))
  eval(expr[[idx]],envir=env)
  engine <- env$cran_engine
  b <- as.list(body(engine))
  first <- which(vapply(b,assignment,logical(1),name='years'))
  last <- which(vapply(b,assignment,logical(1),name='raw'))
  stopifnot(length(first)==1L,length(last)==1L,first<last,
            identical(b[[last]][[3L]],quote(bind_rows(raw_results))))
  # Replace the full-history request block only. All WP3 audits and plots remain.
  b <- c(b[seq_len(first-1L)],list(quote(raw <- refresh_cran_raw(packages,start_date,end_date))),
         b[seq.int(last+1L,length(b))])
  body(engine) <- as.call(b)
  environment(engine) <- env
  engine()
}
