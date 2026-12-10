# ============================================================
# CRAN DOWNLOAD ANALYTICS ENGINE
# Repository: ilovemaths/R-package-download-tracker
# ============================================================

cran_engine <-
function ()
{
    required <- c("cranlogs", "dplyr", "ggplot2", "scales")
    available <- vapply(required, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
    if (!all(available)) {
        stop("Missing packages: ", paste(required[!available], collapse = ", "))
    }
    suppressPackageStartupMessages({
        library(cranlogs)
        library(dplyr)
        library(ggplot2)
        library(scales)
    })
    registry <- read.csv("config/packages.csv", stringsAsFactors = FALSE)
    stopifnot(all(c("package", "cran_enabled") %in% names(registry)), !anyDuplicated(registry$package))
    packages <- registry$package[registry$cran_enabled %in% TRUE]
    stopifnot(length(packages) > 0L)
    cat("\nMonitored CRAN packages:\n")
    print(packages)
    start_date <- as.Date("2012-10-01")
    end_date <- as.Date(Sys.time(), tz = "UTC") - 2L
    stopifnot(start_date <= end_date)
    cat("\nRequested observation period:\n")
    cat(as.character(start_date), "to")
    cat(as.character(end_date), "\n")
    directories <- c("data/cran", "data/summary", "figures", "reports")
    for (directory in directories) {
        dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    }
    years <- seq.int(as.integer(format(start_date, "%Y")), as.integer(format(end_date, "%Y")))
    retrieve_downloads <- function(package, from, to, attempts = 3L) {
        for (attempt in seq_len(attempts)) {
            result <- tryCatch(cranlogs::cran_downloads(packages = package, from = as.character(from),
                to = as.character(to)), error = function(e) e)
            if (!inherits(result, "error")) {
                return(result)
            }
            if (attempt < attempts) {
                Sys.sleep(2^attempt)
            }
        }
        stop("CRAN download retrieval failed for ", package, " from ", from, " to ", to, ": ", conditionMessage(result))
    }
    raw_results <- vector("list", length(packages) * length(years))
    index <- 0L
    for (pkg in packages) {
        for (year in years) {
            from <- max(start_date, as.Date(paste0(year, "-01-01")))
            to <- min(end_date, as.Date(paste0(year, "-12-31")))
            cat("\nRetrieving:", pkg, "|", as.character(from), "to", as.character(to))
            index <- index + 1L
            raw_results[[index]] <- retrieve_downloads(package = pkg, from = from, to = to)
        }
    }
    cat("\n")
    raw <- bind_rows(raw_results)
    stopifnot(nrow(raw) > 0L, all(c("date", "count", "package") %in% names(raw)), all(packages %in% raw$package),
        all(raw$package %in% packages), is.numeric(raw$count), !anyNA(raw$count), all(is.finite(raw$count)),
        all(raw$count >= 0), all(raw$count == floor(raw$count)))
    raw$date <- as.Date(raw$date)
    stopifnot(!anyNA(raw$date), all(raw$date >= start_date), all(raw$date <= end_date), !anyDuplicated(raw[c("package",
        "date")]))
    expected_dates <- seq.Date(start_date, end_date, by = "day")
    coverage_audit <- summarise(group_by(raw, package), returned_days = n_distinct(date), missing_days = length(setdiff(expected_dates,
        date)), first_returned_date = min(date), last_returned_date = max(date), .groups = "drop")
    print(coverage_audit)
    stopifnot(all(coverage_audit$missing_days == 0L))
    daily_full <- arrange(transmute(raw, package = as.character(package), date = as.Date(date), downloads = as.numeric(count),
        zero_returned = count == 0), package, date)
    first_activity <- summarise(group_by(daily_full, package), first_positive_date = if (any(downloads >
        0)) {
        min(date[downloads > 0])
    }
    else {
        as.Date(NA)
    }, .groups = "drop")
    if (anyNA(first_activity$first_positive_date)) {
        stop(paste("No positive CRAN downloads returned for:", paste(first_activity$package[is.na(first_activity$first_positive_date)],
            collapse = ", ")))
    }
    daily <- ungroup(mutate(group_by(arrange(mutate(filter(left_join(daily_full, first_activity, by = "package"),
        date >= first_positive_date), year = as.integer(format(date, "%Y")), month = as.Date(format(date,
        "%Y-%m-01"))), package, date), package), cumulative_downloads = cumsum(downloads), observed_days = row_number(),
        cumulative_daily_mean = cumulative_downloads/observed_days))
    monthly <- summarise(group_by(daily, package, month), downloads = sum(downloads), observed_days = n(),
        zero_returned_days = sum(zero_returned), mean_daily_downloads = mean(downloads), maximum_daily_downloads = max(downloads),
        .groups = "drop")
    next_month <- as.Date(vapply(monthly$month, function(x) {
        as.character(seq.Date(as.Date(x, origin = "1970-01-01"), by = "month", length.out = 2L)[2])
    }, FUN.VALUE = character(1)))
    monthly$calendar_days <- as.integer(next_month - monthly$month)
    monthly$complete_month <- monthly$observed_days == monthly$calendar_days
    monthly <- ungroup(mutate(group_by(arrange(monthly, package, month), package), cumulative_downloads = cumsum(downloads)))
    annual <- ungroup(mutate(group_by(arrange(summarise(group_by(daily, package, year), downloads = sum(downloads),
        observed_days = n(), zero_returned_days = sum(zero_returned), mean_daily_downloads = mean(downloads),
        maximum_daily_downloads = max(downloads), .groups = "drop"), package, year), package), cumulative_downloads = cumsum(downloads)))
    summary <- arrange(mutate(summarise(group_by(daily, package), first_positive_date = min(date), data_through = max(date),
        total_downloads = sum(downloads), last_7_days = sum(downloads[date >= end_date - 6L]), last_30_days = sum(downloads[date >=
            end_date - 29L]), last_90_days = sum(downloads[date >= end_date - 89L]), last_365_days = sum(downloads[date >=
            end_date - 364L]), observed_days = n(), zero_returned_days = sum(zero_returned), mean_daily_downloads = mean(downloads),
        median_daily_downloads = median(downloads), sd_daily_downloads = sd(downloads), maximum_daily_downloads = max(downloads),
        peak_download_date = date[which.max(downloads)], .groups = "drop"), download_share_percent = 100 *
        total_downloads/sum(total_downloads)), desc(total_downloads))
    daily_totals <- summarise(group_by(daily, package), daily_total = sum(downloads), .groups = "drop")
    monthly_totals <- summarise(group_by(monthly, package), monthly_total = sum(downloads), .groups = "drop")
    annual_totals <- summarise(group_by(annual, package), annual_total = sum(downloads), .groups = "drop")
    cumulative_totals <- summarise(group_by(daily, package), cumulative_total = max(cumulative_downloads),
        .groups = "drop")
    aggregation_audit <- mutate(left_join(left_join(left_join(daily_totals, monthly_totals, by = "package"),
        annual_totals, by = "package"), cumulative_totals, by = "package"), passed = daily_total == monthly_total &
        daily_total == annual_total & daily_total == cumulative_total)
    stopifnot(all(aggregation_audit$passed), sum(daily_full$downloads) == sum(daily$downloads), sum(daily$downloads) ==
        sum(summary$total_downloads), all(summary$last_7_days <= summary$last_30_days), all(summary$last_30_days <=
        summary$last_90_days), all(summary$last_90_days <= summary$last_365_days), all(summary$last_365_days <=
        summary$total_downloads), isTRUE(all.equal(sum(summary$download_share_percent), 100)))
    plot_theme <- theme_minimal(base_size = 13) + theme(legend.position = "bottom", legend.title = element_blank(),
        plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0,
            size = 9))
    source_caption <- paste("Source: cranlogs, RStudio CRAN mirror.", "Data through", format(end_date,
        "%d %B %Y"), "| Downloads are not unique users.")
    monthly_plot <- ggplot(monthly, aes(x = month, y = downloads, colour = package, group = package)) +
        geom_line(linewidth = 0.8) + geom_point(aes(shape = complete_month), size = 2.5) + scale_shape_manual(values = c(`TRUE` = 16,
        `FALSE` = 1), labels = c(`FALSE` = "Partial month", `TRUE` = "Complete calendar month")) + scale_y_continuous(labels = label_comma()) +
        labs(title = "Monthly CRAN Package Downloads", x = "Month", y = "Number of downloads", caption = source_caption) +
        plot_theme
    cumulative_plot <- ggplot(daily, aes(x = date, y = cumulative_downloads, colour = package)) + geom_line(linewidth = 1) +
        scale_y_continuous(labels = label_comma()) + labs(title = "Cumulative CRAN Package Downloads",
        x = "Date", y = "Cumulative downloads", caption = source_caption) + plot_theme
    total_plot <- ggplot(summary, aes(x = reorder(package, total_downloads), y = total_downloads, fill = package)) +
        geom_col(width = 0.65) + geom_text(aes(label = comma(total_downloads)), hjust = -0.15) + coord_flip(clip = "off") +
        scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.25))) + labs(title = "Total CRAN Downloads by Package",
        x = NULL, y = "Total downloads", caption = source_caption) + plot_theme + theme(legend.position = "none")
    daily_plot <- ggplot(daily, aes(x = date, y = downloads, colour = package)) + geom_line(linewidth = 0.4,
        alpha = 0.8) + facet_wrap(~package, ncol = 1, scales = "free_y") + scale_y_continuous(labels = label_comma()) +
        labs(title = "Daily CRAN Download History", x = "Date", y = "Daily downloads", caption = source_caption) +
        plot_theme + theme(legend.position = "none")
    annual_plot <- ggplot(annual, aes(x = factor(year), y = downloads, fill = package)) + geom_col(position = "dodge") +
        scale_y_continuous(labels = label_comma()) + labs(title = "Annual CRAN Package Downloads", subtitle = paste("Publication-year and current-year",
        "observations may be partial"), x = "Year", y = "Downloads", caption = source_caption) + plot_theme
    recent_plot <- ggplot(summary, aes(x = reorder(package, last_30_days), y = last_30_days, fill = package)) +
        geom_col(width = 0.65) + geom_text(aes(label = comma(last_30_days)), hjust = -0.15) + coord_flip(clip = "off") +
        scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.25))) + labs(title = "CRAN Downloads in the Last 30 Days",
        x = NULL, y = "Downloads", caption = source_caption) + plot_theme + theme(legend.position = "none")
    datasets <- list(`data/cran/daily_downloads_full.csv` = daily_full, `data/cran/daily_downloads.csv` = daily,
        `data/cran/monthly_downloads.csv` = monthly, `data/cran/annual_downloads.csv` = annual, `data/summary/cran_download_summary.csv` = summary,
        `reports/cran_coverage_audit.csv` = coverage_audit, `reports/cran_aggregation_audit.csv` = aggregation_audit)
    for (path in names(datasets)) {
        write.csv(datasets[[path]], path, row.names = FALSE, na = "")
    }
    plots <- list(monthly_downloads = monthly_plot, cumulative_downloads = cumulative_plot, total_downloads = total_plot,
        daily_downloads = daily_plot, annual_downloads = annual_plot, recent_30_day_downloads = recent_plot)
    for (name in names(plots)) {
        height <- if (name == "daily_downloads") {
            9
        }
        else {
            6
        }
        ggsave(filename = file.path("figures", paste0(name, ".png")), plot = plots[[name]], width = 11,
            height = height, units = "in", dpi = 300, bg = "white")
        ggsave(filename = file.path("figures", paste0(name, ".pdf")), plot = plots[[name]], device = "pdf",
            width = 11, height = height, units = "in", bg = "white")
    }
    metadata <- data.frame(source = "RStudio CRAN mirror via cranlogs", requested_start = as.character(start_date),
        requested_end = as.character(end_date), retrieved_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
        cranlogs_version = as.character(packageVersion("cranlogs")), packages_monitored = length(packages),
        returned_daily_rows = nrow(daily_full), active_daily_rows = nrow(daily), total_downloads = sum(summary$total_downloads),
        stringsAsFactors = FALSE)
    write.csv(metadata, "reports/cran_data_provenance.csv", row.names = FALSE)
    writeLines(capture.output(sessionInfo()), "reports/cran_session_info.txt")
    expected_files <- c(names(datasets), file.path("figures", paste0(names(plots), ".png")), file.path("figures",
        paste0(names(plots), ".pdf")), "reports/cran_data_provenance.csv", "reports/cran_session_info.txt")
    file_audit <- data.frame(file = expected_files, exists = file.exists(expected_files), bytes = file.info(expected_files)$size)
    stopifnot(all(file_audit$exists), all(file_audit$bytes > 0))
    cat("\n--- Package download summary ---\n")
    print(as.data.frame(summary), row.names = FALSE)
    cat("\n--- Aggregation audit ---\n")
    print(as.data.frame(aggregation_audit), row.names = FALSE)
    cat("\n--- Output file audit ---\n")
    print(file_audit, row.names = FALSE)
    cat("\n========================================\n")
    cat("WP3 STATUS: PASS\n")
    cat("========================================\n")
    cat("Packages monitored:", length(packages), "\n")
    cat("Returned daily observations:", nrow(daily_full), "\n")
    cat("Active daily observations:", nrow(daily), "\n")
    cat("Total recorded downloads:", format(sum(summary$total_downloads), big.mark = ",", scientific = FALSE),
        "\n")
    cat("Validated output files:", length(expected_files), "\n")
    cat("Data through:", as.character(end_date), "\n")
    cat("========================================\n")
    invisible(list(daily_full = daily_full, daily = daily, monthly = monthly, annual = annual, summary = summary,
        aggregation_audit = aggregation_audit, coverage_audit = coverage_audit, plots = plots, metadata = metadata))
}

cran_results <- cran_engine()
