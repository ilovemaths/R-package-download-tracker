# Rights and attribution review

**Status:** preliminary release-gate review, 10 December 2026. Repository examined at `fd5d7a07fb865a72fefd1f732f8752b230bd1cdc`. No repository-wide licence was present in the inspected root. This document does not grant a licence or establish ownership, consent or legal clearance. Public availability and a GitHub fork permission are not equivalent to unrestricted external redistribution.

## Recommended licensing decision (pending rights-holder approval)

Use MIT for the original observatory source code and original accompanying software documentation, after confirming ownership and contribution rights. MIT is not applied automatically to third-party materials, data, trademarks, package source or generated outputs that embed them. If any component is derived from code with different terms, retain the applicable notices and resolve compatibility before inclusion. A later release must explicitly identify which files are covered by each licence. Do not add an unconditional blanket licence or use Zenodo's default CC BY 4.0 over a mixed archive without checking scope.

## Component register

| Component | Evidence and provenance | Preliminary disposition |
|---|---|---|
| Original R/Python/HTML/CSS/JavaScript source, tests, authored documentation | `scripts/`, `tests/`, workflows; author/contributor rights and possible copied snippets require confirmation | Candidate MIT; confirm rights and inspect source before approval |
| Posit mirror observations and cranlogs aggregates | `data/cran/`, `data/summary/`, `data/geography/`, `data/benchmarking/peer_data/`, derivative tables, charts and reports; mirror logs and R-hub API | Factual aggregate observations, but explicit upstream data-redistribution licence not established in this review. Retain source attribution; confirm applicability of provider terms or obtain permission before new archival distribution. The cranlogs client MIT licence is not evidence of a data licence. No raw logs in release. |
| Natural Earth map | Embedded geometry in `scripts/geography_template.html` and generated geography dashboard. Natural Earth publishes raster/vector data as public domain. Earlier development used a low-resolution pyogrio fixture; exact upstream release not established | Credit Natural Earth and transformation; recover exact dataset/version or identify provenance limitation. Confirm fixture corresponds to upstream Natural Earth before release; do not claim an authenticated version. |
| KWASU crest and institutional identity | `docs/assets/kwasu-logo.png`; crest also embedded in geographic, benchmarking, scholarly and scientific pages, report reference DOCX and generated HTML/DOCX. README includes the crest | **Hold:** verify institutional authorisation for redistribution and archival reuse. Affiliation and disclaimer alone do not establish rights. If not authorised, build a separate neutral-brand release, including replacement of every embedded copy. Preserve original frozen evidence and its checksums; never silently modify it. |
| Crossref metadata | `data/scholarly/`, rendered scholarly page, derived report content; inspected publication fields contain titles, authors, DOI, year and adjudication fields, not an abstract column | Crossref permits broad reuse of metadata except protected abstracts. Confirm no copied abstracts/full text elsewhere; cite Crossref and original works. |
| CRAN package registry and dependency counts | `data/scholarly/`, scholarly dashboard and reports | Credit CRAN and date of registry snapshot. Factual graph counts do not transfer copyright in individual package code. |
| GitHub and Codecov public metrics | `data/public/`, `data/coverage/`, scholarly contributor data, generated reports | Credit public endpoints and dates, retain only needed public fields. Confirm provider terms and privacy scope for archived metadata; do not include privileged traffic, access tokens or individual private data. Badge values are observations, not independent test coverage measurements. |
| Scientific evidence | `data/scientific/`, frozen `docs/scientific-usefulness.html` | Developer-led simulations and derived results, candidate original content subject to rights review; confirm authorship and any copied source. Document unavailable exact package build SHAs and local observation-level replay inputs. The frozen HTML contains institutional branding. |
| Dependencies and monitored packages | R packages installed separately; package-specific DOI records are not licences | Preserve separate upstream licences; do not vendor dependency code or package tarballs without review. Generate actual installed-version/licence inventory from validation environment. |
| Word template and generated documents | `scripts/reporting/reference.docx`, `docs/reports/*.docx`, embedded images and metadata | Inspect ZIP parts for embedded logos, fonts, images, metadata and third-party content. No assumption that a generated document is cleared simply because the generator is original. |

## Authoritative sources reviewed

Accessed 10 December 2026. Recheck terms at release.

- Natural Earth, [Terms of use](https://www.naturalearthdata.com/about/terms-of-use/): public-domain raster and vector data. Cite Natural Earth even where not required; boundary choices are descriptive, not an endorsement of political claims.
- R-hub, [cranlogs documentation](https://r-hub.github.io/cranlogs/) and [API service](https://github.com/r-hub/cranlogs.app): client and service information. Posit mirror log source: `http://cran-logs.rstudio.com/`. The primary log-site terms could not be retrieved in this review; no affirmative archive licence is asserted.
- Crossref, [metadata licence information](https://www.crossref.org/documentation/retrieve-metadata/rest-api/rest-api-metadata-license-information/): metadata broadly reusable, abstracts subject to copyright.
- GitHub, [Terms of Service](https://docs.github.com/en/site-policy/github-terms/github-terms-of-service) and [licensing a repository](https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/licensing-a-repository): public repository access is not a substitute for a licence.
- Codecov, [terms](https://about.codecov.io/terms/): confirm applicable terms before archival redistribution (not independently verified here).
- Zenodo, [licences and rights](https://help.zenodo.org/docs/deposit/describe-records/licenses/) and [policies](https://about.zenodo.org/policies/): licence information required for public files; mixed licences can be described separately.

## Release decision gates

1. Maintainer confirms rights to license original code/documentation, contributor consent where needed, and selected licence scope.
2. Obtain or document applicable rights for institutional branding and the data/metadata proposed for distribution; remove uncleared materials from a separately prepared release distribution if necessary. Do not alter historical frozen evidence without a new documented version.
3. Record source version, attribution and exact file membership. Check embedded copies, generated files, binary metadata and privacy/secret exposure, not just filenames. A local automated inventory is an inspection aid, not legal clearance.
4. Prefer a curated, manually uploaded Zenodo software release if repository-wide rights remain mixed. Do not enable automatic whole-repository deposit or tag the complete repository as an unrestricted distributable archive until all included files are reviewed. GitHub release source archives normally include tracked tag contents, so review the actual tag tree too.
5. Set CFF licence/version/date and archival DOI only after the corresponding approval or publication. Keep separate licence scopes in the archive and deposit metadata.
