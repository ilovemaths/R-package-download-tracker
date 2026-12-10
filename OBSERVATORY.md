# Research Software Adoption and Impact Observatory

**Maintainer:** Kabir Opeyemi Olorede, PhD, Department of Statistics and Mathematical Sciences, Kwara State University, Nigeria. [ORCID](https://orcid.org/0000-0001-5065-6516).

This is a personal research software monitoring initiative, not an official university publication or endorsement. It is a distinct software contribution; its citation does not replace citations to the monitored R packages or their methodological publications. The proposed first formal release is v1.0.0; no release date, licence or archival DOI is asserted before approval and publication.

## Purpose and scope

Monitor adoption and research visibility of `risdr`, `spfcICOMP` and `ssurvdr` through a reproducible evidence pipeline. Separate observable events, scholarly evidence, software quality indicators and exploratory scientific performance. Do not infer unique users, institutional uptake, causal impact or general estimator superiority from these measures.

## Public interfaces

| Interface | Location | Evidence |
|---|---|---|
| Portfolio overview | [Overview](https://ilovemaths.github.io/R-package-download-tracker/) | CRAN history and public GitHub/Codecov snapshots |
| International reach | [Geography](https://ilovemaths.github.io/R-package-download-tracker/international-reach.html) | Reconciled date/package/country aggregates, coverage, diversity and concentration |
| Comparative adoption | [Benchmarking](https://ilovemaths.github.io/R-package-download-tracker/benchmarking.html) | Frozen purposive peer registry and matched launch-age windows |
| Scholarly impact | [Scholarly](https://ilovemaths.github.io/R-package-download-tracker/scholarly-impact.html) | DOI identities, bounded citation discovery, CRAN reverse dependencies and public contributors |
| Scientific usefulness | [Scientific](https://ilovemaths.github.io/R-package-download-tracker/scientific-usefulness.html) | Frozen developer-led simulation pilot and independent numerical reconciliation |
| Reporting centre | [Reports](https://ilovemaths.github.io/R-package-download-tracker/reports/index.html) | Four HTML and editable Word profiles from the same validated inputs; print/PDF on demand |

## Architecture and evidence contracts

| Stage | Main implementation | Persisted evidence |
|---|---|---|
| Registry | `config/packages.csv` | Package and repository mappings |
| CRAN collection | `scripts/refresh_cran.R`, `scripts/update_public_dashboard.R` | `data/cran/`, `data/summary/`, `reports/cran_*` |
| Public repository metrics | `scripts/update_public_dashboard.R` | `data/public/`, `data/coverage/` |
| Geographical extraction | `scripts/collect_geography.R` | `data/geography/daily_country_downloads.csv` |
| Geography validation and rendering | `scripts/geography_analysis.R`, `scripts/build_geography_dashboard.R`, renderer and template | Embedded JSON and map in `docs/international-reach.html` |
| Adoption comparison | `scripts/refresh_benchmark_peers.R`, `scripts/benchmarking/`, `scripts/build_benchmark_dashboard.R` | `data/benchmarking/`, `docs/benchmarking.html` |
| Scholarly evidence | `scripts/scholarly/`, `scripts/refresh_scholarly_impact.R`, `scripts/build_scholarly_dashboard.R` | `data/scholarly/`, `docs/scholarly-impact.html` |
| Scientific pilot | `data/scientific/`, `scripts/link_scientific_dashboard.R` | Frozen manifest, protocol, source, results and reconciliation; `docs/scientific-usefulness.html` |
| Professional reports | `scripts/reporting/build_reports.py` | `docs/reports/` (ten generated files, including SHA-256 input manifest) |
| Publication | `.github/workflows/`, `scripts/public_paths.txt` | Allowlisted GitHub Pages artefact and versioned aggregate outputs |

## Interpretation and controls

- CRAN observations are recorded events from the monitored mirror. A returned zero can reflect unavailable underlying logs. The incremental refresh overlaps 14 days; older corrections require a deliberate full refresh.
- Geographical dates must reconcile for every registered package; incomplete or stale dates are not silently assigned zero. `NONE` is a zero-event sentinel, `UNKNOWN` is an unknown location, and `NA` is Namibia. Date coverage, extraction coverage and known-location completeness have different denominators. Public HTTP raw-log transport is not authenticated; matching counts do not authenticate source bytes. Raw logs and individual network identifiers are not retained in the public archive.
- Launch-age comparisons use a frozen methodological peer registry; historical eras differ. Small cohorts are exploratory; percentiles are suppressed for fewer than five usable peers and incomplete target/cohort windows. Download comparisons are not scientific quality rankings.
- Scholarly evidence is bounded by the retrieved metadata and human adjudications. OpenAlex and full text were not searched in the verified baseline. A zero identified citation/application count does not establish absence. Software DOI identities, method identifiers and pending identifiers are separate. GitHub contributors and dependencies are snapshot observations, not verified institutional users.
- Scientific evidence is a developer-led engineering pilot (two scenarios, three paired replicates; 156 procedures and 444 independently recomputed metric checks). It is not confirmatory, not an independent model refit, and exact installed source commits were not authenticated. See `data/scientific/PROTOCOL.md` and `provenance.json`. No additional simulation is required for observatory release.
- The Word reports and HTML reports share one evidence snapshot. The PDF is an on-demand export. Repository and mirror event counts are not summed across different provider definitions.

## Operational model

The update workflow is configured for 05:17 UTC (06:17 WAT), and geographical collection for 08:43 UTC (09:43 WAT); cron expressions are not evidence of actual unattended executions. Both workflows use the shared `public-dashboard` concurrency group. Geographical updates can precede the next dashboard build; therefore an archive and displayed dashboard can legitimately have different coverage. Scholarly metadata retrieval is gated at seven days, with retention of the last validated snapshot on failure. Scientific evidence remains frozen. The reporting engine uses Python 3.10+ standard library only.

Read [Reproducibility and maintenance](REPRODUCIBILITY.md), [Rights and attribution](RIGHTS_AND_ATTRIBUTION.md), [Release checklist](RELEASE_CHECKLIST.md) and [Citation metadata](CITATION.cff). These stable files are independent of the automatically regenerated README. The live site and its source repository remain distinct from an immutable release snapshot.
