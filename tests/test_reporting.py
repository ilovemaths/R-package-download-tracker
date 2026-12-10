"""Offline validation, reconciliation rejection and navigation idempotence."""
import sys, tempfile, shutil, zipfile, json, csv
from pathlib import Path
from xml.etree import ElementTree as ET
ROOT=Path(sys.argv[1] if len(sys.argv)>1 else '.').resolve()
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'scripts/reporting'))
import build_reports as w

def main():
    d=w.load(ROOT)
    with tempfile.TemporaryDirectory(prefix='wp14_test_') as tmp:
        t=Path(tmp);out=t/'reports';w.build(ROOT,out)
        expected={'index.html','source_manifest.json'}|{p+'.'+ext for p in w.PROFILES for ext in ('html','docx')}
        assert {x.name for x in out.iterdir()}==expected
        for p in w.PROFILES:
            h=(out/(p+'.html')).read_text(encoding='utf-8');assert d['cutoff'] in h and w.num(d['total']) in h and 'not unique users' in h and w.ARCHIVE_DOI in h
            with zipfile.ZipFile(out/(p+'.docx')) as z:
                assert z.testzip() is None; root=ET.fromstring(z.read('word/document.xml')); text=' '.join(x.text or '' for x in root.iter(w.w('t')));assert w.num(d['total']) in text and d['cutoff'] in text and 'not unique users' in text and w.ARCHIVE_DOI in text
        index=(out/'index.html').read_text(encoding='utf-8');assert w.ARCHIVE_DOI in index and w.CONCEPT_DOI in index
        assert json.loads((out/'source_manifest.json').read_text())['source_sha256']==d['sources']
        replica=t/'replica';replica.mkdir()
        paths=set(d['sources'])|{x['path'] for x in w.csvrows(ROOT/'data/scientific/manifest.csv')}|{'README.md','docs/index.html','docs/assets/kwasu-logo.png'}
        for p in paths:
            dest=replica/p;dest.parent.mkdir(parents=True,exist_ok=True);shutil.copyfile(ROOT/p,dest)
        frozen=w.digest(replica/'docs/scientific-usefulness.html');w.link(replica);after={p:w.digest(replica/p) for p in paths};w.link(replica);assert after=={p:w.digest(replica/p) for p in paths} and frozen==w.digest(replica/'docs/scientific-usefulness.html')
        for p in ('README.md','docs/index.html'):
            h=(replica/p).read_text(encoding='utf-8');assert h.count('<!-- wp15-archive-citation -->')==1 and w.ARCHIVE_DOI in h and w.CONCEPT_DOI in h
        print('WP15 DOI REGRESSION TESTS: PASS | four HTML/Word profiles, reporting centre, overview, README, idempotence')
        # Negative test: a mismatched portfolio total must stop reporting.
        p=replica/'data/public/portfolio_summary.csv';rows=w.csvrows(p);rows[0]['total_downloads']=str(w.whole(rows[0]['total_downloads'])+1)
        with p.open('w',encoding='utf-8',newline='') as f:
            writer=csv.DictWriter(f,fieldnames=list(rows[0]));writer.writeheader();writer.writerows(rows)
        try:w.load(replica)
        except ValueError:pass
        else:raise AssertionError('Mismatch was not rejected')
    print('WP14 REPORTING TESTS: PASS | source reconciliation, four Word/HTML profiles, mismatch rejection, frozen-page integrity, idempotent navigation')
if __name__=='__main__':main()
