# First formal release checklist

**Candidate:** v1.0.0 (proposed; not released). **Review date:** 10 December 2026. **Reference inspected:** `fd5d7a07fb865a72fefd1f732f8752b230bd1cdc` (latest geographical archive commit at review). A release must select and record a new exact commit after final quality assurance.

## Snapshot observation (not a permanent release identifier)

At review, the published CRAN summary covers 7 December 2026 and reports 3,026 events (risdr 1,319; spfcICOMP 895; ssurvdr 812). Last 30 days: 394, 304 and 383, respectively (1,081 total). The embedded geographical dashboard reports 132 of 133 eligible dates, 2,997 reconciled events, 2,799 known-country events and 84 identified countries/territories. The later committed geographical archive was independently compared with the active daily reference (pre-activation counts treated as zero) and reconciled all 133 dates/3,026 events. This does not claim the dashboard has rebuilt or that geography is permanently complete. Re-evaluate all figures at release. Latest scholarly snapshot in the inspected tree: 6 December 2026 16:48:10 UTC. Frozen pilot snapshot: 6 December 2026.

## Gate 1: documentation and metadata

- [ ] Review `OBSERVATORY.md`, `REPRODUCIBILITY.md`, `RIGHTS_AND_ATTRIBUTION.md`, `CITATION.cff` and this checklist.
- [ ] Confirm authorship, institutional affiliation and permission to license original code.
- [ ] Verify the citation file using the CFF 1.2.0 schema; verify ORCID and final release metadata. No provisional DOI, publication date or licence is presented as an actual value.

## Gate 2: rights and distribution

- [ ] Confirm rights for each original source and third-party component, including embedded crest and map provenance, aggregate data and public metadata.
- [ ] Define the release distribution and actual tag tree; record per-file licence scope and retain notices.
- [ ] Review institutional permission or neutral-brand distribution. Review Word binary metadata, image provenance, privacy/secret exposure and dependency licences.
- [ ] No unrestricted whole-repository ZIP or automatic Zenodo integration until the included material is cleared. Prepare a curated release if necessary. Preserve original WP13 checksum-frozen evidence separately.

## Gate 3: validation and reproducibility

- [ ] Validate actual committed snapshot using `scripts/release/audit_release.py` and retain its JSON manifest outside the working tree.
- [ ] Record R/Python/system and installed dependency versions/licences; record known reproducibility limitations.
- [ ] Confirm latest successful live workflow, scheduled event evidence for both workflows, geographical reconciliation and source-specific cut-offs. A successful fixture test is not a live retrieval.
- [ ] Test all six public interfaces, navigation, four Word files, print-to-PDF and relevant disclaimers. Verify Node.js action deprecation status without untested upgrades.
- [ ] Verify exact source and output manifests, frozen pilot results, approved tracked file list and no untracked local reports or private outputs included.

## Gate 4: release and archival publication

- [ ] After approval, record actual version, release date, licence scope and exact release commit in appropriate metadata. Create changelog/release notes and a reproducible archive inventory. Do not assume GitHub-generated source archives exclude embedded third-party material.
- [ ] Publish approved versioned GitHub release. Do not tag or publish a full repository if the tag contents are not cleared.
- [ ] Deposit only approved archive files on Zenodo as software, with correct creators, affiliations, version, release date, licences, description, related repository link and evidence provenance. Reserve a DOI only if needed; a reserved DOI is not a published DOI.
- [ ] Verify the actual DOI landing page, archive membership and version/concept DOI distinction; update citation metadata without rewriting the archived release. Test release links and citation. Document maintenance and future version policy.

## Provisional citation (live repository, not an archived release)

Olorede, K. O. (n.d.). *Research Software Adoption and Impact Observatory* [Computer software]. GitHub. https://github.com/ilovemaths/R-package-download-tracker

For reproducible use, record the exact commit and evidence cut-off. Once the release and DOI are verified, replace the undated citation with the actual release year, version and version-specific DOI.

## Proposed Zenodo description

The Research Software Adoption and Impact Observatory integrates recorded CRAN mirror download events, geographical reconciliation, age-adjusted methodological peer comparisons, bounded scholarly and software ecosystem indicators, and frozen exploratory scientific evaluation evidence for risdr, spfcICOMP and ssurvdr. It generates validated interactive dashboards and professional reports with source-specific dates, reproducibility records and explicit limitations. Download observations do not establish unique users, institutional adoption or scientific superiority. The observatory is a personal research software initiative, not an official university publication. The archival deposit will represent a fixed software snapshot; the operational dashboard continues to update independently.
