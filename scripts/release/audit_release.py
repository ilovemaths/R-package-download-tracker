"""Read-only audit of committed observatory bytes; never a licensing clearance."""
import argparse
import base64
import csv
import hashlib
import io
import json
import re
import subprocess
from collections import defaultdict
from datetime import date, timedelta
from pathlib import Path

REGISTRY_MD5 = '126c0db33ae1bcef49c5654259766b95'
PACKAGES = {'risdr', 'spfcICOMP', 'ssurvdr'}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def git(root, *args):
    return subprocess.check_output(['git', '-C', str(root), *args])


def digest(data, algorithm='sha256'):
    return hashlib.new(algorithm, data).hexdigest()


def rows(data):
    return list(csv.DictReader(io.StringIO(data.decode('utf-8-sig'), newline='')))


def text(data):
    return data.decode('utf-8-sig')


def rights_group(path):
    if path == 'docs/assets/kwasu-logo.png':
        return 'institutional-branding-hold'
    if path == 'scripts/reporting/reference.docx':
        return 'binary-template-rights-review'
    if path == 'scripts/geography_template.html':
        return 'source-and-embedded-map-review'
    if path.startswith(('docs/', 'figures/')) or path == 'README.md':
        return 'generated-mixed-content-review'
    if path.startswith(('data/cran/', 'data/summary/', 'data/geography/', 'data/benchmarking/', 'reports/cran_')):
        return 'mirror-aggregate-or-derived-evidence-review'
    if path.startswith(('data/scholarly/', 'data/public/', 'data/coverage/')):
        return 'third-party-metadata-review'
    if path.startswith('data/scientific/'):
        return 'frozen-original-evidence-rights-review'
    if path.startswith(('scripts/', 'tests/', '.github/', 'config/')) or path in {'.gitignore', '.gitattributes', 'R-package-download-tracker.Rproj', 'CITATION.cff', 'OBSERVATORY.md', 'RIGHTS_AND_ATTRIBUTION.md', 'REPRODUCIBILITY.md', 'RELEASE_CHECKLIST.md'}:
        return 'candidate-original-source-or-documentation-review'
    return 'unclassified-hold'


def audit(root, ref):
    commit = git(root, 'rev-parse', '--verify', ref + '^{commit}').decode().strip()
    entries = git(root, 'ls-tree', '-r', '-z', '--full-tree', commit).split(b'\0')
    blobs = {}
    for e in entries:
        if not e:
            continue
        info, path = e.split(b'\t', 1)
        mode, typ, _ = info.decode().split()
        path = path.decode('utf-8')
        require(typ == 'blob' and mode in ('100644', '100755'), 'Unexpected tree entry: ' + path)
        require(path not in blobs, 'Duplicate tree path: ' + path)
        blobs[path] = git(root, 'show', commit + ':' + path)
    allowlist = text(blobs['scripts/public_paths.txt']).splitlines()
    require(len(set(allowlist)) == len(allowlist), 'Duplicate allowlist entries')
    require(set(blobs) == set(allowlist), 'Tree/allowlist difference: ' + str(sorted(set(blobs) ^ set(allowlist))))
    science = rows(blobs['data/scientific/manifest.csv'])
    require(len(science) == 14 and len({r['path'] for r in science}) == 14, 'Scientific manifest membership')
    for r in science:
        p = r['path']
        require(p in blobs and digest(blobs[p], 'md5') == r['md5'], 'Scientific MD5 mismatch: ' + p)
    require(digest(blobs['data/benchmarking/frozen_peer_registry.csv'], 'md5') == REGISTRY_MD5, 'Peer registry checksum mismatch')
    reports = json.loads(blobs['docs/reports/source_manifest.json'])
    require(reports.get('preview_fixture') is False, 'Report is not a production snapshot')
    require(len(reports['source_sha256']) == 10, 'Unexpected reporting manifest count')
    for p, sha in reports['source_sha256'].items():
        require(p in blobs and digest(blobs[p]) == sha, 'Report source SHA-256 mismatch: ' + p)
    require(len(rows(blobs['data/scientific/pilot_results.csv'])) == 156, 'Scientific fit count mismatch')
    metrics = rows(blobs['data/scientific/metric_reconciliation.csv'])
    require(sum(int(r['comparisons']) for r in metrics) == 444 and all(float(r['max_abs_error']) <= 1e-7 for r in metrics), 'Scientific reconciliation mismatch')
    daily = rows(blobs['data/cran/daily_downloads_full.csv'])
    reference = {}
    for r in daily:
        if r['package'] not in PACKAGES:
            continue
        key = (r['date'], r['package'])
        require(key not in reference, 'Duplicate CRAN package-date')
        n = int(r['downloads'])
        require(n >= 0, 'Negative download count')
        reference[key] = n
    start = min(d for (d, p), n in reference.items() if n > 0)
    cutoff = min(max(d for d, p in reference if p == pkg) for pkg in PACKAGES)
    first, last = date.fromisoformat(start), date.fromisoformat(cutoff)
    dates = [(first + timedelta(days=i)).isoformat() for i in range((last-first).days+1)]
    archive = defaultdict(list)
    seen = set()
    for r in rows(blobs['data/geography/daily_country_downloads.csv']):
        key = (r['date'], r['package'], r['country'])
        require(key not in seen, 'Duplicate geography entry')
        seen.add(key)
        archive[key[:2]].append(r)
    good, missing = [], []
    for day in dates:
        valid = True
        for pkg in sorted(PACKAGES):
            key = (day, pkg)
            require(key in reference, 'Missing CRAN reference package-date')
            n = reference[key]
            group = archive.get(key, [])
            if not group or sum(int(r['downloads']) for r in group) != n or any(int(r['reference_downloads']) != n for r in group):
                valid = False
        (good if valid else missing).append(day)
    payload = re.search(r'<script id="payload" type="application/json">(.*?)</script>', text(blobs['docs/international-reach.html']), re.S)
    require(payload is not None, 'Geography payload missing')
    published = next(r for r in json.loads(payload.group(1))['indicators'] if r['scope'] == 'ALL')
    total = sum(reference[(d, p)] for d in dates for p in PACKAGES)
    processed = sum(reference[(d, p)] for d in good for p in PACKAGES)
    require(reports['cran_cutoff'] == published['reference_end'] == cutoff, 'Dashboard/report/CRAN cutoff mismatch')
    require(int(published['reference_downloads']) == total, 'Dashboard reference total mismatch')
    crest = blobs['docs/assets/kwasu-logo.png']
    encoded = base64.b64encode(crest)
    inventory = []
    for p, data in sorted(blobs.items()):
        inventory.append({'path': p, 'bytes': len(data), 'sha256': digest(data), 'rights_category': rights_group(p), 'literal_crest_detected': bool(p == 'docs/assets/kwasu-logo.png' or (crest and crest in data) or (encoded and encoded in data)), 'embedded_binary_manual_review': p.endswith(('.docx', '.pdf', '.png'))})
    require(not any(x['rights_category'] == 'unclassified-hold' for x in inventory), 'Unclassified tracked content: review before release')
    return {'commit': commit, 'tracked_files': len(blobs), 'allowlist_exact': True, 'scientific_files_verified': 14, 'scientific_procedures': 156, 'scientific_metric_checks': 444, 'report_source_hashes_verified': 10, 'peer_registry_verified': True, 'reference_cutoff': cutoff, 'reference_events': total, 'geography_eligible_dates': len(dates), 'geography_archive_reconciled_dates': len(good), 'geography_archive_reconciled_events': processed, 'geography_unreconciled_dates': missing, 'published_geography_dates': published['validated_dates'], 'published_geography_events': published['processed_downloads'], 'archive_display_difference': len(good) - int(published['validated_dates']), 'rights_clearance': False, 'limitations': 'Preliminary inventory only. Embedded content, provenance, contribution rights, terms, privacy and dependencies require human review; literal crest search is not exhaustive. Not a scientific refit.', 'files': inventory}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--root', default='.')
    p.add_argument('--ref', default='HEAD')
    p.add_argument('--output', required=True)
    args = p.parse_args()
    root = Path(args.root).resolve()
    output = Path(args.output).resolve()
    require(not output.is_relative_to(root), 'Audit output must be outside repository')
    require(not output.exists(), 'Audit output already exists; choose a new filename')
    result = audit(root, args.ref)
    with output.open('x', encoding='utf-8', newline='\n') as f:
        json.dump(result, f, indent=2, ensure_ascii=False)
        f.write('\n')
    print('WP15 COMMITTED SNAPSHOT AUDIT: PASS')
    for key in ('commit', 'tracked_files', 'reference_events', 'geography_eligible_dates', 'geography_archive_reconciled_dates', 'published_geography_dates', 'archive_display_difference'):
        print(f'{key}: {result[key]}')
    print('Rights clearance: PENDING; no release or DOI created.')
    print('Inventory:', output)


if __name__ == '__main__':
    main()
