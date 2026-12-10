# WP14 unified reporting engine

Python 3.10 or later; standard library only. Existing R dashboard generation is unchanged. The engine consumes the published dashboard JSON payloads and aggregate CSVs, validates calendar totals, reconciled geographical denominators, benchmark registry and frozen scientific evidence. Scholarly counts come from the adjudicated published page, not the unreviewed current JSON. No network retrieval or model fitting. Each profile includes source-specific dates and limitations. The generated `docs/reports/source_manifest.json` contains SHA-256 hashes of the exact inputs consumed. Reported versions refer to the scholarly snapshot, Codecov badges to the observed branch snapshot. Monthly/annual tables use counts only, not the upstream aggregate mean/max columns. The scientific HTML is checksum-protected: no direct report link is inserted there; the overview provides navigation.

Production command from repository root: `python3 scripts/reporting/build_reports.py --publish`. It writes only `docs/reports/` and appends idempotent navigation links to the four dynamic dashboard pages and README. The GitHub Actions allowlist includes all ten generated report files. The scheduled workflow generates HTML and editable Word reports; PDF printing is on demand via each report's Print / Save PDF control.

Local preview outside repository: `python scripts/reporting/build_reports.py --root . --output ../WP14_preview_new`. Optional PDF export if LibreOffice is already installed: append `--pdf-converter /path/to/soffice` (Windows use the full path to soffice.exe). It creates four PDF files in addition to the other outputs. Use a new output directory for PDF exports. No software is installed by the script. Word files contain an embedded reference crest and editable tables.

Tests: `python scripts/reporting/../../tests/test_reporting.py .` (or `python tests/test_reporting.py .`).

The annual report covers observed calendar years through the source cutoff, including a clearly labelled year-to-date current year, not a forecast. All download events are mirror observations, not people, installations or verified institutional users. No composite impact score or general methodological superiority is claimed. Reports are personal research documents, not official KWASU publications.

## Permanent archival citation

Olorede, K. O. (2026). Research Software Adoption and Impact Observatory (Version 1.0.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25053092

Concept DOI: https://doi.org/10.5281/zenodo.25053091. Both DataCite records were reported findable with HTTP 200 on 10 December 2026. The curated archive is separate from the live monitoring service: record each live report cut-off and source commit. The MIT/CC BY 4.0 component assignments apply as specified in the archived licence-scope document, not indiscriminately to the live repository. Do not rewrite the release tag, ZIP or frozen scientific evidence.
