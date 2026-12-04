# WP10A: read-only analysis of reconciled CRAN geography.
# No network requests, Git writes or repository changes.
# Requires the existing WP9 countrycode dependency.

wp10a_ratio <- function(numerator, denominator) {
    if (denominator > 0) numerator / denominator else NA_real_
}

wp10a_analyse <- function(a, r) {
    stopifnot(requireNamespace("countrycode", quietly = TRUE),
              length(r$packages) > 0L, length(r$dates) > 0L,
              !"ALL" %in% r$packages,
              !anyDuplicated(r$ref[c("date", "package")]),
              nrow(r$ref) == length(r$dates) * length(r$packages),
              all(r$ref$date %in% r$dates),
              all(r$ref$package %in% r$packages),
              !anyDuplicated(a[c("date", "package", "country")]))
    a$downloads <- as.numeric(a$downloads)
    a$reference_downloads <- as.numeric(a$reference_downloads)
    stopifnot(all(is.finite(a$downloads)), all(a$downloads >= 0),
              all(a$downloads == floor(a$downloads)),
              all(is.finite(a$reference_downloads)),
              all(a$reference_downloads >= 0),
              all((a$country == "NONE") == (a$downloads == 0)))

    # Compare every expected package-date, retaining missing and stale states.
    expected <- r$ref[c("date", "package", "downloads")]
    names(expected)[3L] <- "reference_downloads"
    expected <- expected[order(expected$date, expected$package), ]
    a <- a[a$date %in% r$dates & a$package %in% r$packages, , drop = FALSE]
    keys <- paste(a$date, a$package, sep = "|")
    ix <- split(seq_len(nrow(a)), keys)
    groups <- lapply(seq_len(nrow(expected)), function(i) {
        j <- ix[[paste(expected$date[i], expected$package[i], sep = "|")]]
        if (is.null(j)) return(c(observed = NA_real_, matched = 0))
        n <- sum(a$downloads[j])
        matched <- n == expected$reference_downloads[i] &&
            all(a$reference_downloads[j] == expected$reference_downloads[i])
        c(observed = n, matched = as.numeric(matched))
    })
    g <- do.call(rbind, groups)
    expected$archived_downloads <- g[, "observed"]
    expected$status <- ifelse(is.na(expected$archived_downloads), "missing",
                              ifelse(g[, "matched"] == 1, "reconciled", "stale"))
    # Only dates reconciled across the full registry enter geographical analysis.
    ok <- tapply(expected$status == "reconciled", expected$date, all)
    good <- names(ok)[ok]
    expected$date_validated <- expected$date %in% good
    expected$processed_downloads <- ifelse(expected$date_validated,
                                           expected$reference_downloads, 0)
    clean <- a[a$date %in% good & a$downloads > 0, , drop = FALSE]
    stopifnot(sum(clean$downloads) == sum(expected$processed_downloads))
    iso <- unique(stats::na.omit(countrycode::codelist$iso2c))
    stopifnot(all(clean$country %in% c(iso, "UNKNOWN")))
    known <- clean$country != "UNKNOWN"
    clean$country_name <- rep("Unknown", nrow(clean))
    clean$continent <- rep("Unknown", nrow(clean))
    if (any(known)) {
        clean$country_name[known] <- countrycode::countrycode(
            clean$country[known], "iso2c", "country.name", warn = FALSE)
        clean$continent[known] <- countrycode::countrycode(
            clean$country[known], "iso2c", "continent", warn = FALSE)
    }
    clean$country_name[is.na(clean$country_name)] <-
        clean$country[is.na(clean$country_name)]
    clean$continent[is.na(clean$continent)] <- "Unclassified"
    # No numerical continent imputation. Use the countrycode continent scheme.
    clean$region <- ifelse(clean$country == "UNKNOWN", "Unknown",
                    ifelse(clean$country == "NG", "Nigeria",
                    ifelse(clean$continent == "Africa", "Other Africa",
                    ifelse(clean$continent == "Unclassified", "Unclassified",
                           "Outside Africa"))))

    one_summary <- function(scope) {
        x <- if (scope == "ALL") clean else clean[clean$package == scope, , drop = FALSE]
        e <- if (scope == "ALL") expected else expected[expected$package == scope, , drop = FALSE]
        # Active period starts at first positive reference count (not release date).
        active <- e$date[e$reference_downloads > 0]
        active_start <- if (length(active)) min(active) else NA_character_
        active_dates <- if (length(active)) unique(e$date[e$date >= active_start]) else character()
        validated_active <- sum(active_dates %in% good)
        n <- sum(x$downloads)
        nk <- sum(x$downloads[x$country != "UNKNOWN"])
        counts <- if (nk > 0) {
            as.numeric(tapply(x$downloads[x$country != "UNKNOWN"],
                              x$country[x$country != "UNKNOWN"], sum))
        } else numeric()
        counts <- counts[is.finite(counts) & counts > 0]
        p <- if (nk > 0) counts / nk else numeric()
        h <- if (length(p)) -sum(p * log(p)) else NA_real_
        hhi <- if (length(p)) sum(p^2) else NA_real_
        ng <- sum(x$downloads[x$country == "NG"])
        other_africa <- sum(x$downloads[x$region == "Other Africa"])
        outside_africa <- sum(x$downloads[x$region == "Outside Africa"])
        unclassified <- sum(x$downloads[x$region == "Unclassified"])
        stopifnot(ng + other_africa + outside_africa + unclassified == nk)
        data.frame(scope = scope, reference_start = min(r$dates),
            reference_end = max(r$dates), eligible_dates = length(r$dates),
            validated_dates = length(good), date_coverage = wp10a_ratio(length(good), length(r$dates)),
            first_positive_date = active_start, active_dates = length(active_dates),
            validated_active_dates = validated_active,
            active_date_coverage = wp10a_ratio(validated_active, length(active_dates)),
            reference_downloads = sum(e$reference_downloads), processed_downloads = n,
            extraction_coverage = wp10a_ratio(n, sum(e$reference_downloads)),
            known_downloads = nk, unknown_downloads = n - nk,
            geolocation_completeness = wp10a_ratio(nk, n),
            countries_territories = length(counts), nigeria_downloads = ng,
            other_africa_downloads = other_africa, outside_africa_downloads = outside_africa,
            unclassified_continent_downloads = unclassified,
            nigeria_share_known = wp10a_ratio(ng, nk),
            international_share_known = wp10a_ratio(nk - ng, nk),
            africa_share_known = wp10a_ratio(ng + other_africa, nk),
            shannon_entropy_nats = h, effective_countries = exp(h),
            herfindahl_index = hhi, stringsAsFactors = FALSE)
    }
    scopes <- c("ALL", r$packages)
    indicators <- do.call(rbind, lapply(scopes, one_summary))

    # Keep zero validated dates explicit in the daily status table; never fill
    # missing geography with zero. Only positive events appear in detail.
    daily <- clean[c("date", "package", "country", "country_name", "continent",
                     "region", "downloads", "origin")]
    daily <- daily[order(daily$date, daily$package, daily$country), , drop = FALSE]
    aggregate_scope <- function(scope, grouping) {
        x <- if (scope == "ALL") daily else daily[daily$package == scope, , drop = FALSE]
        if (!nrow(x)) {
            out <- x[FALSE, grouping, drop = FALSE]
            out$downloads <- numeric()
        } else {
            out <- stats::aggregate(x$downloads, x[grouping], sum)
            names(out)[ncol(out)] <- "downloads"
        }
        out$scope <- rep(scope, nrow(out))
        n <- sum(x$downloads)
        out$share_processed <- if (n > 0) out$downloads / n else numeric(nrow(out))
        out <- out[c("scope", grouping, "downloads", "share_processed")]
        out[order(-out$downloads), , drop = FALSE]
    }
    countries <- do.call(rbind, lapply(scopes, aggregate_scope,
                                      grouping = c("country", "country_name", "continent")))
    continents <- do.call(rbind, lapply(scopes, aggregate_scope,
                                       grouping = "continent"))
    # Reconcile all displayed aggregates back to the validated event counts.
    for (s in scopes) {
        n <- indicators$processed_downloads[indicators$scope == s]
        stopifnot(sum(countries$downloads[countries$scope == s]) == n,
                  sum(continents$downloads[continents$scope == s]) == n)
    }
    stopifnot(sum(indicators$processed_downloads[indicators$scope != "ALL"]) ==
              indicators$processed_downloads[indicators$scope == "ALL"])
    list(indicators = indicators, country_summary = countries,
         continent_summary = continents, daily_geography = daily,
         package_date_audit = expected)
}

wp10a_test <- function() {
    dates <- c("2026-01-01", "2026-01-02", "2026-01-03", "2026-01-04")
    ref <- expand.grid(date = dates, package = c("a", "b"), stringsAsFactors = FALSE)
    ref$downloads <- c(4, 0, 2, 6, 0, 0, 0, 0)
    r <- list(packages = c("a", "b"), dates = dates, ref = ref)
    # Date 1: 1 Nigeria, 1 Namibia, 1 USA, 1 unknown. Date 2: validated zero.
    # Date 3: missing for both packages. Date 4: stale a, valid zero b.
    a <- data.frame(date = dates[c(1,1,1,1,1,2,2,4,4)],
        package = c("a","a","a","a","b","a","b","a","b"),
        country = c("NG","NA","US","UNKNOWN","NONE","NONE","NONE","US","NONE"),
        downloads = c(1,1,1,1,0,0,0,5,0),
        reference_downloads = c(4,4,4,4,0,0,0,5,0), origin = "fixture",
        stringsAsFactors = FALSE)
    z <- wp10a_analyse(a, r)
    p <- z$indicators[z$indicators$scope == "ALL", ]
    b <- z$indicators[z$indicators$scope == "b", ]
    eq <- function(x,y) isTRUE(all.equal(x,y,tolerance=1e-10))
    stopifnot(p$validated_dates == 2, p$processed_downloads == 4,
              p$reference_downloads == 12, p$known_downloads == 3,
              p$unknown_downloads == 1, p$countries_territories == 3,
              eq(p$date_coverage, .5), eq(p$extraction_coverage, 1/3),
              eq(p$geolocation_completeness, .75),
              eq(p$shannon_entropy_nats, log(3)), eq(p$effective_countries, 3),
              eq(p$herfindahl_index, 1/3), p$other_africa_downloads == 1,
              p$nigeria_downloads == 1, p$outside_africa_downloads == 1,
              is.na(b$geolocation_completeness), is.na(b$shannon_entropy_nats),
              is.na(b$extraction_coverage),
              sum(z$package_date_audit$status == "missing") == 2,
              sum(z$package_date_audit$status == "stale") == 1,
              any(z$country_summary$country == "NA"),
              !any(z$daily_geography$date %in% dates[3:4]))
    cat("WP10A synthetic tests: PASS | zero, missing, stale, Namibia, entropy, HHI\n")
    invisible(TRUE)
}

wp10a_run <- function(project_directory, output_directory = NULL) {
    project_directory <- normalizePath(project_directory, winslash = "/", mustWork = TRUE)
    if (is.null(output_directory)) output_directory <- file.path(dirname(project_directory), "WP10A_preview",
        format(Sys.time(), "%Y%m%d_%H%M%S"))
    old <- getwd()
    on.exit(setwd(old), add = TRUE)
    setwd(project_directory)
    stopifnot(dir.exists(".git"), file.exists("scripts/collect_geography.R"),
              requireNamespace("countrycode", quietly = TRUE))
    output_directory <- normalizePath(output_directory, winslash = "/", mustWork = FALSE)
    # Resolve the parent before writing to enforce separation from repository.
    stopifnot(!identical(tolower(output_directory), tolower(project_directory)),
              !startsWith(tolower(output_directory), paste0(tolower(project_directory), "/")))
    wp10a_test()
    engine <- new.env(parent = globalenv())
    sys.source("scripts/collect_geography.R", envir = engine)
    r <- engine$read_reference()
    a <- engine$read_geo(engine$archive_path)
    engine$validate_archive(a)
    z <- wp10a_analyse(a, r)
    check_dates <- r$dates[vapply(r$dates, function(day) engine$reconciled_day(a, day, r), logical(1))]
    stopifnot(setequal(check_dates, unique(z$package_date_audit$date[z$package_date_audit$date_validated])))
    stopifnot(!dir.exists(output_directory))
    dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
    stopifnot(dir.exists(output_directory))
    for (nm in names(z)) {
        path <- file.path(output_directory, paste0(nm, ".csv"))
        write.csv(z[[nm]], path, row.names = FALSE, na = "")
        # Read as text to preserve literal ISO code NA on CSV round trip.
        verify <- read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE)
        stopifnot(nrow(verify) == nrow(z[[nm]]), identical(names(verify), names(z[[nm]])))
    }
    writeLines(c(paste("Generated UTC:", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
                 paste("Repository commit:", system2("git", c("rev-parse", "HEAD"), stdout = TRUE)),
                 paste("countrycode version:", utils::packageVersion("countrycode")),
                 paste("R version:", R.version.string),
                 "Source: reconciled Posit CRAN mirror download events, not unique users.",
                 "Only dates validated for all registered packages enter geography.",
                 "Fractions are on [0,1]; unknown countries excluded from diversity.",
                 "Continent scheme: countrycode continent; Americas combined.",
                 "Counts represent a non-random incomplete historical archive."),
               file.path(output_directory, "provenance.txt"))
    cat("\nWP10A ANALYSIS: PASS\n")
    print(z$indicators[c("scope", "eligible_dates", "validated_dates", "reference_downloads",
                         "processed_downloads", "known_downloads", "countries_territories",
                         "geolocation_completeness", "extraction_coverage")], row.names = FALSE)
    cat("Output directory:", output_directory, "\n")
    cat("No raw-log downloads, repository modifications, commits or pushes.\n")
    invisible(z)
}
