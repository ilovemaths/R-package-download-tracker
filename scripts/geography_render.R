# WP10B: build an offline interactive choropleth from WP10A results.
# No raw-log downloads, Git writes, or changes to the production dashboard.
wp10_render <- function(wp10a_results, template_file, project_directory, output) {
    stopifnot(requireNamespace("jsonlite", quietly = TRUE),
              is.list(wp10a_results), file.exists(template_file))
    z <- wp10a_results
    stopifnot(all(c("indicators", "daily_geography", "package_date_audit") %in% names(z)))
    i <- z$indicators
    a <- z$package_date_audit
    d <- z$daily_geography
    stopifnot(nrow(i) > 1L, sum(i$scope == "ALL") == 1L,
              !anyDuplicated(i$scope), !anyDuplicated(a[c("date", "package")]),
              !anyDuplicated(d[c("date", "package", "country")]),
              is.logical(a$date_validated), !anyNA(a$date_validated),
              all(is.finite(a$reference_downloads)), all(a$reference_downloads >= 0),
              all(is.finite(a$processed_downloads)), all(a$processed_downloads >= 0),
              all(is.finite(d$downloads)), all(d$downloads > 0),
              all(d$country != "NONE"), !anyNA(d$country),
              all(a$processed_downloads == ifelse(a$date_validated, a$reference_downloads, 0)))
    pkgs <- i$scope[i$scope != "ALL"]
    stopifnot(setequal(pkgs, unique(a$package)),
              all(d$package %in% pkgs),
              nrow(a) == length(unique(a$date)) * length(pkgs))
    key <- function(x) paste(x$date, x$package, sep = "|")
    expected <- setNames(a$processed_downloads, key(a))
    observed <- setNames(numeric(length(expected)), names(expected))
    if (nrow(d)) {
        counts <- tapply(d$downloads, key(d), sum)
        stopifnot(all(names(counts) %in% names(expected)))
        observed[names(counts)] <- counts
    }
    stopifnot(all(observed == expected))
    for (s in i$scope) {
        x <- if (s == "ALL") d else d[d$package == s, , drop = FALSE]
        y <- if (s == "ALL") a else a[a$package == s, , drop = FALSE]
        k <- i[i$scope == s, , drop = FALSE]
        stopifnot(sum(x$downloads) == k$processed_downloads,
                  sum(x$downloads[x$country != "UNKNOWN"]) == k$known_downloads,
                  sum(y$reference_downloads) == k$reference_downloads,
                  length(unique(y$date[y$date_validated])) == k$validated_dates)
    }
    cat("WP10B input reconciliation: PASS\n")
    payload <- list(indicators = i, daily = d,
                    audit = a[c("date", "package", "reference_downloads",
                                "processed_downloads", "date_validated", "status")],
                    commit = system2("git", c("rev-parse", "HEAD"), stdout = TRUE),
                    countrycode_version = as.character(utils::packageVersion("countrycode")),
                    generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    json <- as.character(jsonlite::toJSON(payload, dataframe = "rows", auto_unbox = TRUE,
                                          na = "null", digits = NA))
    # Prevent literal HTML markup in the embedded JSON data block.
    stopifnot(!grepl("<", json, fixed = TRUE))
    html <- readLines(template_file, warn = FALSE, encoding = "UTF-8")
    marker <- "__WP10B_PAYLOAD__"
    stopifnot(sum(grepl(marker, html, fixed = TRUE)) == 1L)
    # Avoid substitution backslash interpretation by using fixed string splitting.
    at <- which(grepl(marker, html, fixed = TRUE))
    prefix <- strsplit(html[at], marker, fixed = TRUE)[[1L]]
    stopifnot(length(prefix) == 2L)
    html[at] <- paste0(prefix[1L], json, prefix[2L])
    logo <- file.path(project_directory, "docs/assets/kwasu-logo.png")
    stopifnot(file.exists(logo))
    encoded <- jsonlite::base64_enc(readBin(logo, "raw", n = file.info(logo)$size))
    logo_marker <- "__WP10_LOGO__"
    stopifnot(sum(grepl(logo_marker, html, fixed = TRUE)) == 1L)
    html <- sub(logo_marker, paste0("data:image/png;base64,", encoded), html, fixed = TRUE)
    dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
    writeLines(enc2utf8(html), output, useBytes = TRUE)
    stopifnot(file.info(output)$size > 10000, !any(grepl(marker, readLines(output, warn = FALSE), fixed = TRUE)))
    cat("WP10 PAGE BUILD: PASS |", output, "\n")
    invisible(output)
}
