# Public metrics only. No repository traffic endpoints or private tokens.
source('scripts/refresh_cran.R')
stopifnot(requireNamespace('httr2',quietly=TRUE),requireNamespace('xml2',quietly=TRUE))
cran <- run_incremental_cran()
registry <- read.csv('config/packages.csv',stringsAsFactors=FALSE)
registry <- registry[registry$cran_enabled %in% TRUE & registry$github_enabled %in% TRUE,,drop=FALSE]
stopifnot(nrow(registry)>0L,!anyDuplicated(registry$package),
          all(grepl('^[A-Za-z][A-Za-z0-9.]*$',registry$package)),
          all(grepl('^[A-Za-z0-9_.-]+$',registry$github_owner)),
          all(grepl('^[A-Za-z0-9_.-]+$',registry$github_repository)))
now <- Sys.time(); day <- format(now,'%Y-%m-%d',tz='UTC'); utc <- format(now,'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
api <- function(endpoint) {
  req <- httr2::request(paste0('https://api.github.com/',endpoint)) |>
    httr2::req_headers(Accept='application/vnd.github+json',`X-GitHub-Api-Version`='2022-11-28',`User-Agent`='R-package-download-tracker') |>
    httr2::req_timeout(60) |> httr2::req_retry(max_tries=3)
  token <- Sys.getenv('GITHUB_TOKEN')
  if (nzchar(token)) req <- httr2::req_auth_bearer_token(req,token)
  httr2::resp_body_json(httr2::req_perform(req),simplifyVector=FALSE)
}
all_pages <- function(endpoint) {
  out <- list()
  for (page in seq_len(1000L)) {
    rows <- api(paste0(endpoint,'?per_page=100&page=',page))
    stopifnot(is.list(rows),is.null(names(rows)))
    out <- c(out,rows)
    if (length(rows)<100L) return(out)
  }
  stop('Pagination limit exceeded: ',endpoint)
}
badge_value <- function(repository,branch) {
  tryCatch({
    url <- paste0('https://codecov.io/gh/',repository,'/branch/',utils::URLencode(branch,reserved=TRUE),'/graph/badge.svg')
    resp <- httr2::request(url) |> httr2::req_timeout(30) |> httr2::req_retry(max_tries=3) |> httr2::req_perform()
    doc <- xml2::read_xml(httr2::resp_body_raw(resp))
    stopifnot(xml2::xml_name(xml2::xml_root(doc))=='svg')
    labels <- c(xml2::xml_text(xml2::xml_find_all(doc,"//*[local-name()='text' or local-name()='title']")),xml2::xml_attr(xml2::xml_root(doc),'aria-label'))
    labels <- labels[!is.na(labels)]
    vals <- unique(as.numeric(gsub('[[:space:]%]','',unlist(regmatches(labels,gregexpr('[0-9]+(\\.[0-9]+)?[[:space:]]*%',labels,perl=TRUE))))))
    stopifnot(length(vals)==1L,is.finite(vals),vals>=0,vals<=100)
    vals
  },error=function(e) NA_real_)
}
public <- do.call(rbind,lapply(seq_len(nrow(registry)),function(i) {
  pkg <- registry$package[i]; repo <- paste0(registry$github_owner[i],'/',registry$github_repository[i]); endpoint <- paste0('repos/',repo)
  m <- api(endpoint); stopifnot(tolower(m$full_name)==tolower(repo),identical(m$private,FALSE))
  releases <- Filter(function(r) !isTRUE(r$draft),all_pages(paste0(endpoint,'/releases')))
  assets <- unlist(lapply(releases,function(r) all_pages(paste0(endpoint,'/releases/',format(r$id,scientific=FALSE,trim=TRUE),'/assets'))),recursive=FALSE)
  counts <- vapply(assets,function(a) as.numeric(a$download_count),numeric(1))
  stopifnot(all(is.finite(counts)),all(counts>=0),all(counts==floor(counts)))
  badge <- badge_value(repo,m$default_branch)
  data.frame(package=pkg,repository=repo,branch=m$default_branch,snapshot_date=day,snapshot_utc=utc,
             stars=as.numeric(m$stargazers_count),forks=as.numeric(m$forks_count),published_releases=length(releases),
             release_assets=length(assets),release_asset_downloads=sum(counts),codecov_badge_percent=badge,
             codecov_status=if(is.na(badge)) 'unavailable' else 'observed',stringsAsFactors=FALSE)
}))
stopifnot(nrow(public)==nrow(registry),!anyDuplicated(public$package),
          all(is.finite(public$stars)),all(public$stars>=0),all(is.finite(public$forks)),all(public$forks>=0))
dir.create('data/public',recursive=TRUE,showWarnings=FALSE)
archive <- 'data/public/github_codecov_snapshots.csv'
if(file.exists(archive)) {
  old <- read.csv(archive,stringsAsFactors=FALSE,colClasses='character',na.strings='')
  stopifnot(identical(names(old),names(public)),!anyDuplicated(old[c('repository','snapshot_date')]))
  old <- old[!(old$repository %in% public$repository & old$snapshot_date==day),,drop=FALSE]
  history <- rbind(old,as.data.frame(lapply(public,as.character),stringsAsFactors=FALSE))
} else history <- public
history <- history[order(history$repository,history$snapshot_date),,drop=FALSE]
stopifnot(!anyDuplicated(history[c('repository','snapshot_date')]))
summary <- merge(as.data.frame(cran$summary),public,by='package',all.x=TRUE,sort=FALSE)
stopifnot(nrow(summary)==nrow(cran$summary),!anyDuplicated(summary$package))
summary <- summary[order(-summary$total_downloads),,drop=FALSE]
write.csv(history,archive,row.names=FALSE,na='')
write.csv(summary,'data/public/portfolio_summary.csv',row.names=FALSE,na='')
# Display actual CRAN counts and rounded badge snapshots separately.
fmt <- function(x) ifelse(is.na(x),'Unavailable',format(x,big.mark=',',trim=TRUE,scientific=FALSE))
pct <- function(x) ifelse(is.na(x),'Unavailable',paste0(x,'%'))
rows <- data.frame(Package=summary$package,`Total CRAN`=fmt(summary$total_downloads),`Last 7 days`=fmt(summary$last_7_days),`Last 30 days`=fmt(summary$last_30_days),`Release assets downloads`=fmt(summary$release_asset_downloads),Stars=fmt(summary$stars),Forks=fmt(summary$forks),`Codecov badge`=pct(summary$codecov_badge_percent),check.names=FALSE)
cutoff <- paste(unique(as.character(summary$data_through)),collapse=', ')
notes <- c('CRAN statistics are recorded download events from the RStudio/Posit CRAN mirror via cranlogs, not worldwide totals or unique users. Provider-returned zeros may reflect missing underlying logs.',
           'GitHub release download counts cover currently available uploaded assets, not automatic source archives or Git clones. GitHub and CRAN counts are not added together.',
           'Codecov values are branch-badge snapshots (often rounded), not exact new test measurements. Missing values remain unavailable.',
           'Privileged GitHub traffic and credentials are excluded. Historical CRAN data are refreshed over a 14-day overlap; new packages are backfilled from 2012-10-01. Older corrections require a deliberate full refresh.')
md_rows <- apply(rows,1,function(x) paste0('| ',paste(x,collapse=' | '),' |'))
heading <- paste0('| ',paste(names(rows),collapse=' | '),' |')
rule <- paste0('| ',paste(rep('---',ncol(rows)),collapse=' | '),' |')
readme <- c('# R package download tracker','','Public research software monitoring for the ilovemaths R package portfolio.','',paste0('**CRAN data through:** ',cutoff,' (UTC).  **Public metrics snapshot:** ',utc,'.'),'',paste0('**Combined recorded CRAN downloads:** ',fmt(sum(summary$total_downloads))), '',heading,rule,md_rows,'','## Download history','','![Monthly downloads](figures/monthly_downloads.png)','','![Cumulative downloads](figures/cumulative_downloads.png)','','## Data and reproducibility','','- [Daily CRAN history](data/cran/daily_downloads.csv)','- [Full returned CRAN history](data/cran/daily_downloads_full.csv)','- [Monthly summary](data/cran/monthly_downloads.csv)','- [Annual summary](data/cran/annual_downloads.csv)','- [Public metrics history](data/public/github_codecov_snapshots.csv)','- [Portfolio summary](data/public/portfolio_summary.csv)','- [Coverage baseline](data/coverage/coverage_baseline_20261203.csv)','- [Aggregation audit](reports/cran_aggregation_audit.csv)','- [Provenance](reports/cran_data_provenance.csv)','','## Interpretation', '',paste0('- ',notes),'','## Automation','','Updated daily via GitHub Actions at 05:17 UTC (06:17 WAT), subject to service availability. [Workflow](.github/workflows/update-dashboard.yml).','', '[Web dashboard](https://ilovemaths.github.io/R-package-download-tracker/)')
writeLines(enc2utf8(readme),'README.md',useBytes=TRUE)
esc <- function(x) {x <- gsub('&','&amp;',as.character(x),fixed=TRUE);x <- gsub('<','&lt;',x,fixed=TRUE);gsub('>','&gt;',x,fixed=TRUE)}
dir.create('docs/assets',recursive=TRUE,showWarnings=FALSE)
for (img in c('monthly_downloads.png','cumulative_downloads.png','total_downloads.png')) stopifnot(file.copy(file.path('figures',img),file.path('docs/assets',img),overwrite=TRUE))
html_rows <- apply(rows,1,function(x) paste0('<tr>',paste0('<td>',esc(x),'</td>',collapse=''),'</tr>'))
html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>R package download tracker</title>',
'<style>body{font:16px/1.55 system-ui,sans-serif;color:#172b3a;background:#f4f7fa;margin:0}main{max-width:1160px;margin:auto;padding:32px 20px}h1{font-size:clamp(28px,4vw,46px);line-height:1.1}header{border-bottom:3px solid #167c80;padding-bottom:20px}.kpi{font-size:40px;font-weight:700;color:#167c80}.panel{background:white;padding:20px;border:1px solid #d8e1e7;border-radius:12px;margin:20px 0}.scroll{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:14px}th,td{padding:12px;border-bottom:1px solid #d8e1e7;text-align:right;white-space:nowrap}th:first-child,td:first-child{text-align:left}th{background:#e9f1f4}img{max-width:100%;height:auto}a{color:#116a78}small{color:#526675}</style></head><body><main>',
'<header><small>ILOVEMATHS · RESEARCH SOFTWARE</small><h1>R package download tracker</h1>',paste0('<p>CRAN data through ',esc(cutoff),' (UTC) · Public metrics snapshot ',esc(utc),'</p></header>'),'<section class="panel"><div class="kpi">',esc(fmt(sum(summary$total_downloads))),'</div><p>Combined recorded CRAN downloads</p></section>',
'<section class="panel"><h2>Package indicators</h2><div class="scroll"><table><thead><tr>',paste0('<th>',esc(names(rows)),'</th>',collapse=''),'</tr></thead><tbody>',html_rows,'</tbody></table></div></section>',
'<section class="panel"><h2>Historical trends</h2><img src="assets/monthly_downloads.png" alt="Monthly download counts"><img src="assets/cumulative_downloads.png" alt="Cumulative download counts"><img src="assets/total_downloads.png" alt="Total download counts by package"></section>',
'<section class="panel"><h2>Methods and interpretation</h2><ul>',paste0('<li>',esc(notes),'</li>'),'</ul><p><a href="https://github.com/ilovemaths/R-package-download-tracker">Source code, CSV data and validation reports</a></p></section></main></body></html>')
writeLines(enc2utf8(html),'docs/index.html',useBytes=TRUE)
source('scripts/brand_dashboard.R')
brand_dashboard()
stopifnot(file.info('docs/index.html')$size>0, file.info('README.md')$size>0)
cat('\nWP7 PUBLIC DASHBOARD UPDATE: PASS\n');print(rows,row.names=FALSE)
