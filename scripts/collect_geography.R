# WP9B: reconciled country aggregates; no individual records are retained.
archive_path <- 'data/geography/daily_country_downloads.csv'
archive_columns <- c('date','package','country','downloads','reference_downloads',
                     'raw_records','compressed_bytes','source_url','origin','retrieved_utc')
source_url <- function(day) paste0('http://cran-logs.rstudio.com/',substr(day,1,4),'/',day,'.csv.gz')
read_geo <- function(path) read.csv(path, colClasses='character', na.strings='', check.names=FALSE)
number <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  stopifnot(all(is.finite(y)),all(y>=0),all(y==floor(y)))
  y
}
read_reference <- function() {
  registry <- read.csv('config/packages.csv',stringsAsFactors=FALSE)
  pkgs <- unique(registry$package[registry$cran_enabled %in% TRUE])
  ref <- read.csv('data/cran/daily_downloads_full.csv',stringsAsFactors=FALSE)
  ref <- ref[ref$package %in% pkgs,c('date','package','downloads')]
  stopifnot(length(pkgs)>0,!anyDuplicated(ref[c('date','package')]),!anyNA(ref$date))
  ref$downloads <- number(ref$downloads)
  stopifnot(any(ref$downloads>0))
  ref$date <- as.character(ref$date)
  start_date <- as.Date(min(ref$date[ref$downloads > 0]))
  last_dates <- vapply(
    pkgs,
    function(p) max(ref$date[ref$package == p]),
    character(1)
  )
  end_date <- as.Date(min(last_dates))
  stopifnot(!is.na(start_date), !is.na(end_date),
            start_date <= end_date)
  dates <- as.character(seq.Date(
    from = start_date,
    to = end_date,
    by = 'day'
  ))
  ref <- ref[ref$date %in% dates,,drop=FALSE]
  stopifnot(nrow(ref)==length(pkgs)*length(dates))
  list(packages=pkgs,dates=dates,ref=ref)
}
validate_archive <- function(a) {
  stopifnot(identical(names(a),archive_columns),nrow(a)>0L,
            !anyNA(a[c('date','package','country','downloads','reference_downloads','raw_records','compressed_bytes','source_url','origin')]),
            !anyDuplicated(a[c('date','package','country')]),
            all(grepl('^\\d{4}-\\d{2}-\\d{2}$',a$date)),
            all(grepl('^[A-Z]{2}$|^UNKNOWN$|^NONE$',a$country)),
            all(a$source_url==source_url(a$date)))
  a$downloads <- number(a$downloads); a$reference_downloads <- number(a$reference_downloads)
  a$raw_records <- number(a$raw_records); a$compressed_bytes <- number(a$compressed_bytes)
  stopifnot(all(a$raw_records>0),all(a$compressed_bytes>0),all((a$country=='NONE')==(a$downloads==0)))
  groups <- split(seq_len(nrow(a)),interaction(a$date,a$package,drop=TRUE))
  stopifnot(all(vapply(groups,function(i) {
    length(unique(a$reference_downloads[i]))==1L && sum(a$downloads[i])==a$reference_downloads[i[1]] &&
      (!any(a$country[i]=='NONE') || length(i)==1L)
  },logical(1))))
  invisible(a)
}
reconciled_day <- function(a,day,r) {
  d <- a[a$date==day & a$package %in% r$packages,,drop=FALSE]
  e <- r$ref[r$ref$date==day,,drop=FALSE]
  if(!setequal(d$package,e$package)) return(FALSE)
  all(vapply(seq_len(nrow(e)),function(i) sum(as.numeric(d$downloads[d$package==e$package[i]]))==e$downloads[i],logical(1)))
}
write_archive <- function(a,path=archive_path) {
  validate_archive(a)
  a <- a[order(a$date,a$package,a$country),archive_columns,drop=FALSE]
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(tmpdir=dirname(path))
  on.exit(unlink(tmp),add=TRUE)
  write.csv(a,tmp,row.names=FALSE,na='')
  validate_archive(read_geo(tmp))
  # Linux runner: rename is atomic on the same filesystem. Windows installer uses a new file.
  if(!file.rename(tmp,path)) stop('Could not replace validated archive: ',path)
  invisible(a)
}
parser_check <- function() {
  x <- data.table::fread(text='record,country\n1,NA\n2,"NA"\n3,"NG"\n4,',colClasses='character',na.strings=c('NA',''))
  stopifnot(is.na(x$country[1]),identical(x$country[2],'NA'),identical(x$country[3],'NG'),is.na(x$country[4]))
}
geo_fallback <- function (path, day, packages)
{
    con <- gzfile(path, open = "rt")
    on.exit(close(con), add = TRUE)
    strict_lines <- function(n) withCallingHandlers(readLines(con, n = n, warn = TRUE), warning = function(w) stop("Fallback log read warning: ",
        conditionMessage(w), call. = FALSE))
    header_line <- strict_lines(1L)
    stopifnot(length(header_line) == 1L)
    decode <- function(x) {
        quoted <- startsWith(x, "\"") & endsWith(x, "\"")
        x[quoted] <- substring(x[quoted], 2L, nchar(x[quoted]) - 1L)
        x
    }
    header <- decode(strsplit(header_line, ",", fixed = TRUE)[[1L]])
    required <- c("date", "package", "country")
    positions <- match(required, header)
    stopifnot(!anyNA(positions), !anyDuplicated(header), header[1L] == "date", all(grepl("^[A-Za-z][A-Za-z0-9_]*$",
        header)))
    field <- "(?:\"(?:[^\"\\\\]|\\\\.|\"\")*\"|[^\",\\r\\n]*)"
    fields <- rep(field, length(header))
    fields[positions] <- paste0("(", field, ")")
    pattern <- paste0("^", paste(fields, collapse = ","), "$")
    capture_order <- match(positions, sort(positions))
    chunks <- list()
    n_records <- 0
    repeat {
        lines <- strict_lines(100000L)
        if (!length(lines))
            break
        valid_shape <- grepl(pattern, lines, perl = TRUE, useBytes = TRUE)
        valid_date <- startsWith(lines, paste0(day, ",")) | startsWith(lines, paste0("\"", day, "\","))
        if (!all(valid_shape & valid_date)) {
            stop("Fallback rejected an invalid record structure/date in ", day, " at data row ", n_records +
                which(!(valid_shape & valid_date))[1L], call. = FALSE)
        }
        n_records <- n_records + length(lines)
        candidate <- rep(FALSE, length(lines))
        for (p in packages) candidate <- candidate | grepl(p, lines, fixed = TRUE, useBytes = TRUE)
        if (!any(candidate))
            next
        selected <- lines[candidate]
        matches <- regmatches(selected, regexec(pattern, selected, perl = TRUE, useBytes = TRUE))
        stopifnot(all(lengths(matches) == 4L))
        tokens <- do.call(rbind, lapply(matches, function(m) m[-1L][capture_order]))
        package <- decode(tokens[, 2L])
        keep <- package %in% packages
        if (!any(keep))
            next
        country_token <- tokens[keep, 3L]
        country <- decode(country_token)
        country[country_token %in% c("NA", "", "\"\"")] <- NA
        chunks[[length(chunks) + 1L]] <- data.table::data.table(date = decode(tokens[keep, 1L]), package = package[keep],
            country = country)
    }
    stopifnot(n_records > 0)
    d <- if (length(chunks))
        data.table::rbindlist(chunks)
    else data.table::data.table(date = character(), package = character(), country = character())
    stopifnot(all(d$date == day), all(d$package %in% packages))
    list(data = d, raw_records = n_records, origin = "cloud_raw_log_fallback")
}
read_daily_geo <- function (path, day, packages)
{
    warnings <- character()
    raw <- withCallingHandlers(data.table::fread(path, select = c("date", "package", "country"), colClasses = "character",
        na.strings = c("NA", ""), showProgress = FALSE), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
    if (length(warnings)) {
        recognised <- startsWith(warnings, "Found and resolved improper quoting") | startsWith(warnings,
            "Previous fread() session was not cleaned up properly. Cleaned up ok")
        if (!all(recognised))
            stop("Unrecognised fread warning; date rejected.", call. = FALSE)
        rm(raw)
        invisible(gc())
        cat("Strict fallback parser invoked | ", day, "\n", sep = "")
        return(geo_fallback(path, day, packages))
    }
    stopifnot(nrow(raw) > 0L, !anyNA(raw$date), all(raw$date == day))
    n <- nrow(raw)
    d <- raw[raw$package %in% packages]
    list(data = d, raw_records = n, origin = "cloud_raw_log")
}
collect_day <- function(day,r) {
  url <- source_url(day); f <- tempfile(fileext='.csv.gz'); on.exit(unlink(f),add=TRUE)
  # Public HTTP source: no tokens, cookies or authentication. Transport is not authenticated.
  response <- httr2::request(url) |> httr2::req_timeout(600) |> httr2::req_retry(max_tries=2) |> httr2::req_perform(path=f)
  stopifnot(httr2::resp_status(response)==200L,identical(readBin(f,'raw',n=2L),as.raw(c(31,139))))
  bytes <- file.info(f)$size
  parsed <- read_daily_geo(f, day, r$packages)
  n <- parsed$raw_records
  d <- parsed$data
  codes <- unique(na.omit(countrycode::codelist$iso2c))
  d$country <- toupper(trimws(d$country)); d$country[is.na(d$country)|!d$country %in% codes] <- 'UNKNOWN'
  counts <- as.data.frame(d[,list(downloads=.N),by=c('package','country')]); stopifnot(sum(counts$downloads)==nrow(d))
  e <- r$ref[r$ref$date==day,,drop=FALSE]
  out <- do.call(rbind,lapply(seq_len(nrow(e)),function(i) {
    p <- e$package[i]; z <- counts[counts$package==p,,drop=FALSE]
    stopifnot(sum(z$downloads)==e$downloads[i])
    if(!nrow(z)) z <- data.frame(package=p,country='NONE',downloads=0L)
    data.frame(date=day,package=p,country=z$country,downloads=z$downloads,reference_downloads=e$downloads[i],raw_records=n,compressed_bytes=bytes,source_url=url,origin=parsed$origin,retrieved_utc=format(Sys.time(),'%Y-%m-%dT%H:%M:%SZ',tz='UTC'))
  }))
  validate_archive(out); out
}
run_geography <- function() {
  stopifnot(all(vapply(c('data.table','R.utils','httr2','countrycode'),requireNamespace,quietly=TRUE,FUN.VALUE=logical(1))))
  parser_check()
  r <- read_reference(); a <- read_geo(archive_path); validate_archive(a)
  max_days <- as.integer(Sys.getenv('GEO_MAX_DAYS','1')); stopifnot(length(max_days)==1L,!is.na(max_days),max_days>=1L,max_days<=30L)
  pending <- r$dates[!vapply(r$dates,function(day) reconciled_day(a,day,r),logical(1))]
  cat('Eligible dates:',length(r$dates),' | Pending or revised:',length(pending),'\n')
  if(!length(pending)) {cat('GEOGRAPHY ARCHIVE UP TO DATE\n');return(invisible(NULL))}
  successes <- 0L
  batch_started <- Sys.time()
  for(day in head(pending,max_days)) {
    elapsed_minutes <- as.numeric(
      difftime(Sys.time(), batch_started, units='mins')
    )
    if(elapsed_minutes >= 45) {
      cat('Batch time budget reached.\n')
      break
    }
    cat('Processing ',day,'\n',sep='')
    result <- tryCatch(collect_day(day,r),error=function(e) {message('Date not accepted: ',day,' | ',conditionMessage(e));NULL})
    if(is.null(result)) next
    candidate <- rbind(a[!(a$date==day & a$package %in% r$packages),,drop=FALSE],result)
    write_archive(candidate); a <- read_geo(archive_path)
    stopifnot(reconciled_day(a,day,r)); successes <- successes+1L
    cat('DATE RECONCILIATION: PASS | ',day,' | ',sum(result$downloads),' downloads\n',sep='')
  }
  remaining <- sum(!vapply(r$dates,function(day) reconciled_day(a,day,r),logical(1)))
  cat('Accepted dates this run:',successes,' | Remaining:',remaining,'\n')
  if(successes==0L) stop('No pending date could be validated; archive unchanged.')
  cat(if(remaining==0L) 'GEOGRAPHY BACKFILL COMPLETE\n' else 'GEOGRAPHY BATCH PASS; BACKFILL INCOMPLETE\n')
}
if (sys.nframe()==0L) run_geography()
