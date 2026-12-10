# Reproducibility and maintenance

## Requirements

Git; R and the packages used by the two workflows; Python 3.10 or newer (report generator and release inventory use the standard library). GitHub CLI is optional for authenticated workflow management. LibreOffice is optional for local PDF export. Do not install software automatically in the local maintenance process. The dashboard workflow currently declares cranlogs, dplyr, ggplot2, scales, httr2, xml2, curl, openssl, httr, jsonlite, tibble and countrycode. Geography adds data.table and R.utils. For exact release reproducibility record actual R, Python, OS, package versions and package licences at the validation run, rather than treating workflow package names as a lockfile. Frozen scientific replay additionally uses risdr 0.4.0, spfcICOMP 0.1.0, ssurvdr 0.1.0 and survival 3.8.6 as recorded in its version evidence; exact package builds are not authenticated.

## Read-only committed-snapshot validation

From the repository root, after synchronising and committing the documentation:

```sh
python scripts/release/audit_release.py --ref HEAD --output ../observatory_release_audit.json
```

The audit checks the exact Git blobs against the publication allowlist, scientific MD5 manifest, frozen comparator registry and report input SHA-256 manifest. It produces path-level byte sizes, hashes and preliminary rights categories, flags embedded branding where detectable and records whether the geography archive is ahead of the report build. It never downloads, fits models, stages, commits, or publishes anything. It does not certify licence ownership, secrets absence or a complete software bill of materials. Keep the audit output outside the tracked tree.

## Rebuild from a fixed snapshot

Use a disposable clean checkout/worktree of the selected commit, not the active production repository. Preserve the original source snapshot. No network required for the following validation/rebuild steps once dependencies are present:

```sh
Rscript tests/test_incremental_cran.R
Rscript tests/test_benchmark_peer_refresh.R
Rscript tests/test_scholarly_impact.R
Rscript scripts/build_geography_dashboard.R
Rscript scripts/build_benchmark_dashboard.R
Rscript scripts/build_scholarly_dashboard.R
Rscript scripts/link_scientific_dashboard.R
python -B tests/test_reporting.py .
python -B scripts/reporting/build_reports.py --root . --output ../observatory_report_preview
```

Use a new preview directory. These dashboard builders can rewrite outputs and navigation in the disposable checkout. Time stamps, generated provenance and binary packaging can differ across runs; numeric evidence reconciliation, not byte equality of regenerated pages, is the main reproducibility criterion. Exact committed artefacts are verified separately. If the archive was updated after the previous dashboard run, geography and reports may legitimately reflect a newer validated snapshot after rebuilding. The portfolio overview and public metrics snapshot are retained from the selected commit; `scripts/update_public_dashboard.R` performs live retrieval and is not an offline reproduction step. Do not rerun WP13 scientific simulations merely to regenerate a report. Its underlying observation-level local review archives are not part of the current public repository; full metric replay from those original records requires their controlled preservation.

## Maintenance and failure handling

| Frequency | Check/action |
|---|---|
| Daily | Inspect actual update and geography Actions conclusions, step logs, provider cut-offs, stale snapshots and data reconciliation. Keep concurrency gate. |
| Weekly | Confirm scholarly gate and retained adjudications; review new candidates rather than equating them with verified citations. |
| Monthly | Review geography missing/stale dates, overlap and known-location coverage, provider terms, unexpected metrics changes and dependency deprecation warnings. |
| Before release | Audit exact committed tree, verify source hashes, rights, all six browser interfaces, print layout, Word downloads, actual scheduled runs and preservation of untracked private files. |
| On failure | Preserve last verified snapshot; inspect actual failing production step rather than fixture outage messages. Never force-push, add all files, or discard unrelated work. |

## Operational verification commands

```sh
gh run list --workflow update-dashboard.yml --limit 20 --json databaseId,event,status,conclusion,createdAt,url
gh run list --workflow update-geography.yml --limit 20 --json databaseId,event,status,conclusion,createdAt,url
```

A `schedule` event and successful jobs establish actual scheduled executions. A manual dispatch is not proof of scheduled operation. Review the latest geography archive against its current reference, then the published dashboard and report cut-offs separately. Run `gh run view <run-id> --log` for targeted logs. Deliberate synthetic deferred/outage tests are expected when their test suite passes; a live deferred retrieval is a distinct event. No tokens or privileged traffic are to be included in the archive or terminal transcripts.

## Permanent archival citation

Olorede, K. O. (2026). Research Software Adoption and Impact Observatory (Version 1.0.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25053092

Concept DOI: https://doi.org/10.5281/zenodo.25053091. Both DataCite records were reported findable with HTTP 200 on 10 December 2026. The curated archive is separate from the live monitoring service: record each live report cut-off and source commit. The MIT/CC BY 4.0 component assignments apply as specified in the archived licence-scope document, not indiscriminately to the live repository. Do not rewrite the release tag, ZIP or frozen scientific evidence.
