# WP10: read-only aggregation and explicit output generation.
wp10_build <- function(project_directory, source_directory, output, link_overview = FALSE) {
    project_directory <- normalizePath(project_directory, winslash = '/', mustWork = TRUE)
    source_directory <- normalizePath(source_directory, winslash = '/', mustWork = TRUE)
    old <- getwd()
    on.exit(setwd(old), add = TRUE)
    setwd(project_directory)
    stopifnot(requireNamespace('countrycode', quietly = TRUE),
              requireNamespace('jsonlite', quietly = TRUE))
    e <- new.env(parent = globalenv())
    sys.source(file.path(source_directory, 'geography_analysis.R'), envir = e)
    sys.source(file.path(source_directory, 'geography_render.R'), envir = e)
    g <- new.env(parent = globalenv())
    sys.source('scripts/collect_geography.R', envir = g)
    e$wp10a_test()
    r <- g$read_reference()
    a <- g$read_geo(g$archive_path)
    g$validate_archive(a)
    z <- e$wp10a_analyse(a, r)
    stopifnot(setequal(r$dates[vapply(r$dates, function(day) g$reconciled_day(a, day, r), logical(1))],
                       unique(z$package_date_audit$date[z$package_date_audit$date_validated])))
    e$wp10_render(z, file.path(source_directory, 'geography_template.html'), project_directory, output)
    if (link_overview) {
        # Called after the existing dashboard generator and institutional branding.
        h <- readLines('docs/index.html', warn = FALSE, encoding = 'UTF-8')
        marker <- '<!-- wp10-geography-link -->'
        if (!any(grepl(marker, h, fixed = TRUE))) {
            at <- which(grepl('</header>', h, fixed = TRUE))
            stopifnot(length(at) == 1L)
            h[at] <- sub('</header>', paste0(marker, '<p><a href="international-reach.html"><strong>Explore international reach: interactive maps, geographical statistics and data exports</strong></a></p></header>'), h[at], fixed = TRUE)
            writeLines(enc2utf8(h), 'docs/index.html', useBytes = TRUE)
        }
        m <- readLines('README.md', warn = FALSE, encoding = 'UTF-8')
        if (!any(grepl('<!-- wp10-geography-link -->', m, fixed = TRUE))) {
            m <- c(m, '', '<!-- wp10-geography-link -->', '## International reach', '',
                   '[Interactive geographical dashboard](https://ilovemaths.github.io/R-package-download-tracker/international-reach.html)', '',
                   'Historical extraction coverage and geolocation completeness are reported separately. Counts are download events, not unique users.')
            writeLines(enc2utf8(m), 'README.md', useBytes = TRUE)
        }
    }
    print(z$indicators[c('scope','eligible_dates','validated_dates','reference_downloads','processed_downloads','known_downloads','countries_territories')], row.names = FALSE)
    invisible(z)
}
if (sys.nframe() == 0L) {
    wp10_build(getwd(), 'scripts', 'docs/international-reach.html', link_overview = TRUE)
}
