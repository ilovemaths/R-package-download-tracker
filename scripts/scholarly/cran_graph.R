# WP12: read-only scholarly and ecosystem discovery. R >= 4.1.
# Outputs are review evidence, not automatically verified scholarly impact.
wp12_doi <- function(x) tolower(trimws(sub('^(https?://(dx\\.)?doi\\.org/|doi:[[:space:]]*)','',as.character(x),ignore.case=TRUE)))
wp12_s <- function(x, default='') { if(is.null(x)||!length(x)||is.na(x[[1L]])) default else as.character(x[[1L]]) }
wp12_n <- function(x) suppressWarnings(as.numeric(wp12_s(x,NA_character_)))
wp12_token <- function(text, p) grepl(paste0('(?<![[:alnum:]_])',p,'(?![[:alnum:]_])'),text,perl=TRUE,ignore.case=TRUE)
wp12_edges <- function(db) {
  fields <- c('Depends','Imports','LinkingTo','Suggests','Enhances')
  rows <- lapply(intersect(fields,names(db)),function(f) {
    # Parse each distinct field once, with the same parser used for reconciliation.
    values <- as.character(db[[f]])
    u <- unique(values)
    signatures <- vapply(u,wp12_dep_signature,character(1),USE.NAMES=FALSE)
    parts <- strsplit(signatures,', ',fixed=TRUE)[match(values,u)]
    n <- lengths(parts)
    data.frame(dependent=rep(as.character(db$Package),n),dependency=as.character(unlist(parts,use.names=FALSE)),field=rep(f,sum(n)),stringsAsFactors=FALSE)
  })
  if(!length(rows)) return(data.frame(dependent=character(),dependency=character(),field=character()))
  unique(do.call(rbind,rows))
}
wp12_reverse <- function(edges,p) {
  hard <- edges[edges$field %in% c('Depends','Imports','LinkingTo'),,drop=FALSE]
  reached <- p; front <- p; depth <- 0L; rows <- list()
  while(length(front)) {
    next_front <- setdiff(unique(hard$dependent[hard$dependency %in% front]),reached)
    if(!length(next_front)) break
    depth <- depth+1L; rows[[length(rows)+1L]] <- data.frame(package=p,dependent=next_front,distance=depth)
    reached <- c(reached,next_front); front <- next_front
  }
  if(!length(rows)) return(data.frame(package=character(),dependent=character(),distance=integer()))
  do.call(rbind,rows)
}
wp12_tests <- function() {
  stopifnot(identical(wp12_doi(c('https://doi.org/10.1/ABC','doi:10.1/abc')),rep('10.1/abc',2)))
  stopifnot(wp12_token('Use risdr (v0.4)','risdr'),!wp12_token('crisdr','risdr'))
  db <- data.frame(Package=c('A','B','C','D','E'),Depends=c('C','A (>= 1.0)','B',NA,NA),Imports=c(NA,NA,NA,'B',NA),Suggests=c(NA,NA,NA,NA,'A'),stringsAsFactors=FALSE)
  e <- wp12_edges(db); r <- wp12_reverse(e,'A'); stopifnot(setequal(r$dependent,c('B','C','D')),all(r$distance[match(c('B','C','D'),r$dependent)]==c(1,2,2)),!any(r$dependent %in% c('A','E')))
  cat('WP12 SYNTHETIC TESTS: PASS | DOI, exact token, dependency fields, cycle, shortest distance\n')
}
# WP12 Patch 02: canonical dependency GRAPH, with explicit conflict resolution.
wp12_fields <- c('Package','Version','Depends','Imports','LinkingTo','Suggests','Enhances')
# Patch 03: normalise folded DCF whitespace before parsing. Version constraints
# are validated syntactically, but not used as edge weights or graph identities.
wp12_dep_signature <- function(x) {
  stopifnot(length(x)==1L)
  if (is.na(x)) return('')
  x <- trimws(gsub('[[:space:]]+',' ',enc2utf8(x),perl=TRUE))
  if (!nzchar(x)) return('')
  tokens <- trimws(strsplit(x,',',fixed=TRUE)[[1L]])
  pattern <- '^([A-Za-z][A-Za-z0-9.]*)(?: *\\( *(?:>=|<=|==|!=|>|<|=) *[0-9]+(?:[.-][0-9]+)* *\\))?$'
  valid <- grepl(pattern,tokens,perl=TRUE)
  if (any(!valid)) stop(paste('Invalid dependency expression:',paste(encodeString(tokens[!valid],quote='"'),collapse='; ')),call.=FALSE)
  a <- sub(pattern,'\\1',tokens,perl=TRUE)
  a <- a[a!='R']
  paste(sort(unique(a),method='radix'),collapse=', ')
}
wp12_graph_projection <- function(raw) {
  stopifnot(all(wp12_fields %in% colnames(raw)))
  d <- as.data.frame(raw[,wp12_fields,drop=FALSE],stringsAsFactors=FALSE)
  rownames(d) <- NULL
  d[] <- lapply(d,as.character)
  stopifnot(nrow(d)>0L,!anyNA(d$Package),all(nzchar(d$Package)),!anyNA(d$Version),all(nzchar(d$Version)))
  for(f in wp12_fields[-c(1L,2L)]) {
    values <- d[[f]]; u <- unique(values)
    sig <- vapply(seq_along(u),function(i) {
      tryCatch(wp12_dep_signature(u[i]),error=function(e) {
        k <- which(match(values,u)==i)[1L]
        stop(paste0('Package ',d$Package[k],' ',d$Version[k],' | ',f,' | ',conditionMessage(e)),call.=FALSE)
      })
    },character(1),USE.NAMES=FALSE)
    d[[f]] <- sig[match(values,u)]
  }
  d
}
# Resolve only substantive graph conflicts. Check official DESCRIPTION first;
# if missing or a different version, use the exact-version CRAN source archive.
# No package is installed or executed.
wp12_official_description <- function(p,v,repo,evidence_dir) {
  stopifnot(grepl('^[A-Za-z][A-Za-z0-9.]*$',p),grepl('^[0-9][0-9.-]*$',v))
  dir.create(evidence_dir,recursive=TRUE,showWarnings=FALSE)
  decode <- function(path) {
    x <- as.data.frame(read.dcf(path),stringsAsFactors=FALSE)
    stopifnot(nrow(x)==1L,all(c('Package','Version') %in% names(x)),identical(x$Package,p),identical(x$Version,v))
    for(f in setdiff(wp12_fields,names(x))) x[[f]] <- NA_character_
    x[,wp12_fields,drop=FALSE]
  }
  url <- paste0(repo,'/web/packages/',p,'/DESCRIPTION')
  dest <- file.path(evidence_dir,paste0(p,'_',v,'.DESCRIPTION'))
  get <- function(url,dest) {
    req <- httr2::req_timeout(httr2::request(url),60)
    req <- httr2::req_user_agent(req,'WP12-CRAN-graph-audit/1.1')
    httr2::req_perform(req,path=dest)
    invisible(dest)
  }
  tmp <- tempfile(tmpdir=evidence_dir); on.exit(unlink(tmp),add=TRUE)
  x <- tryCatch({get(url,tmp); decode(tmp)},error=function(e) NULL)
  if (!is.null(x)) {
    stopifnot(file.copy(tmp,dest,overwrite=TRUE))
    return(list(record=x,source=url,evidence=basename(dest)))
  }
  # Version-pinned fallback. Extract only DESCRIPTION; never source code.
  url <- paste0(repo,'/src/contrib/',p,'_',v,'.tar.gz')
  tarfile <- tempfile(fileext='.tar.gz'); td <- tempfile(); dir.create(td)
  on.exit(unlink(c(tarfile,td),recursive=TRUE),add=TRUE)
  get(url,tarfile)
  member <- paste0(p,'/DESCRIPTION')
  members <- utils::untar(tarfile,list=TRUE)
  stopifnot(sum(members==member)==1L)
  utils::untar(tarfile,files=member,exdir=td)
  x <- decode(file.path(td,member))
  stopifnot(file.copy(file.path(td,member),dest,overwrite=TRUE))
  list(record=x,source=url,evidence=basename(dest))
}
wp12_canonical_db <- function(raw,resolver=NULL) {
  stopifnot(all(wp12_fields %in% colnames(raw)))
  original <- as.data.frame(raw[,wp12_fields,drop=FALSE],stringsAsFactors=FALSE)
  rownames(original) <- NULL
  z <- wp12_graph_projection(original)
  dup <- unique(z$Package[duplicated(z$Package)])
  audit <- original[original$Package %in% dup,,drop=FALSE]
  audit$selected_version <- rep('',nrow(audit))
  audit$resolution <- rep('',nrow(audit))
  audit$resolution_source <- rep('',nrow(audit))
  audit$resolution_evidence <- rep('',nrow(audit))
  keep <- !duplicated(z$Package) & !z$Package %in% dup
  resolved <- list()
  for(p in dup) {
    at <- which(z$Package==p)
    v <- package_version(z$Version[at]); top <- order(v,decreasing=TRUE)[1L]
    latest <- at[v==v[top]]; selected_version <- z$Version[at[top]]
    q <- z[latest,,drop=FALSE]; q$Version <- selected_version
    q <- unique(q)
    if(nrow(q)==1L) {
      row <- q
      status <- if(length(latest)>1L) 'equivalent_latest_dependency_graph' else 'latest_version'
      source <- 'CRAN source index'; evidence <- ''
    } else {
      if(is.null(resolver)) stop(paste('Conflicting latest-version dependency graph:',p,selected_version),call.=FALSE)
      a <- resolver(p,selected_version)
      row <- wp12_graph_projection(a$record)
      stopifnot(nrow(row)==1L,identical(row$Package,p),identical(row$Version,selected_version))
      # Never silently reconcile a third, incompatible graph against an older index.
      compatible <- vapply(seq_len(nrow(q)),function(i) all(unlist(q[i,wp12_fields,drop=FALSE],use.names=FALSE)==unlist(row[1L,wp12_fields,drop=FALSE],use.names=FALSE)),logical(1))
      if(!any(compatible)) stop(paste('Official DESCRIPTION disagrees with all latest index records:',p,selected_version),call.=FALSE)
      status <- 'official_description_resolved'; source <- a$source; evidence <- a$evidence
      cat('WP12 graph conflict resolved |',p,selected_version,'|',source,'\n')
    }
    resolved[[length(resolved)+1L]] <- row
    k <- audit$Package==p
    audit$selected_version[k] <- selected_version; audit$resolution[k] <- status
    audit$resolution_source[k] <- source; audit$resolution_evidence[k] <- evidence
  }
  db <- do.call(rbind,c(list(z[keep,,drop=FALSE]),resolved)); rownames(db) <- NULL
  stopifnot(!anyDuplicated(db$Package),setequal(original$Package,db$Package))
  list(db=db,audit=audit,raw_rows=nrow(original),canonical_rows=nrow(db),duplicate_names=length(dup))
}
wp12_cran_snapshot_tests <- function() {
  stopifnot(identical(wp12_dep_signature('enrichR (>=\n3.4)'), 'enrichR'),
    identical(wp12_dep_signature(' approximator (>=\r\n1.2-6), R (>=\n4.7), graphics, stats '),'approximator, graphics, stats'),
    identical(wp12_dep_signature('dplyr(>=\n1.0.7), dplyr, spatstat.univar (>=\n3.2-1)'),'dplyr, spatstat.univar'),
    identical(wp12_dep_signature('R (>=\n3.5.0)'), ''),
    identical(wp12_dep_signature('foo (>\n1.0), bar (<= 2.0)'), 'bar, foo'),
    inherits(try(wp12_dep_signature('bad name (>= 1.0)'),silent=TRUE),'try-error'),
    inherits(try(wp12_dep_signature('foo (>= 1.0) garbage'),silent=TRUE),'try-error'))
  folded <- data.frame(Package=c('A','B'),Imports=c('R (>=\n4.7)','A (>=\n1.0)'),stringsAsFactors=FALSE)
  ee <- wp12_edges(folded)
  stopifnot(nrow(ee)==1L,ee$dependent=='B',ee$dependency=='A',ee$field=='Imports')
  cat('WP12 FOLDED DEPENDENCY TESTS: PASS\n')
  d <- data.frame(Package=c('A','A','A','B'),Version=c('1.9','1.10','1.10','1.0'),Depends=c('OLD','NEW (>= 1.0), R (>= 3.0), OTHER','OTHER, NEW','A'),Imports=NA_character_,LinkingTo=NA_character_,Suggests=c(NA,'',NA,NA),Enhances=NA_character_,stringsAsFactors=FALSE)
  z <- wp12_canonical_db(d)
  stopifnot(z$raw_rows==4L,z$canonical_rows==2L,z$duplicate_names==1L,z$db$Version[z$db$Package=='A']=='1.10',z$db$Depends[z$db$Package=='A']=='NEW, OTHER',nrow(z$audit)==3L)
  d$Depends[3L] <- 'CONFLICT'
  stopifnot(inherits(try(wp12_canonical_db(d),silent=TRUE),'try-error'))
  resolver <- function(p,v) list(record=d[3L,,drop=FALSE],source='synthetic authoritative DESCRIPTION',evidence='fixture')
  z <- wp12_canonical_db(d,resolver=resolver)
  stopifnot(z$db$Depends[z$db$Package=='A']=='CONFLICT',all(z$audit$resolution=='official_description_resolved'))
  wrong <- function(p,v) { x <- d[3L,,drop=FALSE]; x$Version <- '9.0'; list(record=x,source='fixture',evidence='fixture') }
  third <- function(p,v) { x <- d[3L,,drop=FALSE]; x$Depends <- 'THIRD'; list(record=x,source='fixture',evidence='fixture') }
  stopifnot(inherits(try(wp12_canonical_db(d,resolver=wrong),silent=TRUE),'try-error'),inherits(try(wp12_canonical_db(d,resolver=third),silent=TRUE),'try-error'),inherits(try(wp12_canonical_db(d[FALSE,]),silent=TRUE),'try-error'))
  cat('WP12 CRAN GRAPH TESTS: PASS | versions, equivalent graph, genuine conflict, authoritative resolution, wrong version, incompatible graph, empty snapshot\n')
}
wp12_cran_snapshot <- function(raw=NULL,evidence_dir=NULL,max_conflicts=20L,raw_file=NULL) {
  wp12_cran_snapshot_tests()
  repo <- 'https://cloud.r-project.org'
  if(is.null(evidence_dir)) evidence_dir <- tempfile(pattern='WP12_CRAN_evidence_')
  dir.create(evidence_dir,recursive=TRUE,showWarnings=FALSE)
  target <- file.path(evidence_dir,'cran_source_index.rds')
  stamp <- function(t=Sys.time()) format(t,'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
  if(!is.null(raw_file)) {
    stopifnot(is.null(raw),file.exists(raw_file),!file.exists(target))
    raw <- readRDS(raw_file)
    snapshot_time <- stamp(file.info(raw_file)$mtime)
    time_basis <- 'original saved RDS modification time (retrieval proxy)'
    stopifnot(file.copy(raw_file,target,overwrite=FALSE),identical(unname(tools::md5sum(raw_file)),unname(tools::md5sum(target))))
  } else {
    from_memory <- !is.null(raw)
    if(is.null(raw)) raw <- utils::available.packages(repos=repo,type='source',fields=wp12_fields[-c(1L,2L)],filters=character(0),ignore_repo_cache=TRUE)
    snapshot_time <- stamp()
    time_basis <- if(from_memory) 'supplied in-memory snapshot; original retrieval time unknown' else 'live retrieval completion'
    saveRDS(raw,target)
  }
  source_md5 <- unname(tools::md5sum(target))
  d <- as.data.frame(raw[,wp12_fields,drop=FALSE],stringsAsFactors=FALSE)
  write.csv(d[d$Package %in% unique(d$Package[duplicated(d$Package)]),,drop=FALSE],file.path(evidence_dir,'raw_duplicate_records.csv'),row.names=FALSE,na='')
  cat('Raw CRAN evidence:',normalizePath(evidence_dir,winslash='/'),'\n')
  calls <- 0L
  resolver <- function(p,v) {
    calls <<- calls+1L
    if(calls>max_conflicts) stop('Conflict resolution request limit reached; retained raw evidence for review.',call.=FALSE)
    wp12_official_description(p,v,repo,evidence_dir)
  }
  z <- wp12_canonical_db(raw,resolver=resolver)
  z$repo <- repo; z$retrieved_utc <- snapshot_time; z$snapshot_time_basis <- time_basis; z$source_md5 <- source_md5; z$reconciled_utc <- stamp(); z$evidence_dir <- normalizePath(evidence_dir,winslash='/')
  stopifnot(all(c('risdr','spfcICOMP','ssurvdr') %in% z$db$Package))
  write.csv(z$audit,file.path(evidence_dir,'cran_duplicate_audit.csv'),row.names=FALSE,na='')
  cat('WP12 CRAN SOURCE INDEX: PASS | raw rows:',z$raw_rows,'| canonical rows:',z$canonical_rows,'| duplicate names:',z$duplicate_names,'| official resolutions:',calls,'\n')
  z
}
