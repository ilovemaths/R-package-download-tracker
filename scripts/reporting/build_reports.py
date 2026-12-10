"""WP14: deterministic offline reporting from validated observatory outputs.
Python 3.10+ standard library only; optional local LibreOffice PDF conversion.
No live retrieval, simulations, Git writes or credential access.
"""
import argparse, csv, hashlib, html, json, re, shutil, subprocess, tempfile, zipfile, os
from datetime import date
from pathlib import Path
from xml.etree import ElementTree as ET
from html.parser import HTMLParser

PACKAGES = ('risdr', 'spfcICOMP', 'ssurvdr')
BASE = 'https://ilovemaths.github.io/R-package-download-tracker/'
REPO = 'https://github.com/ilovemaths/R-package-download-tracker'
ARCHIVE_DOI = 'https://doi.org/10.5281/zenodo.25053092'
CONCEPT_DOI = 'https://doi.org/10.5281/zenodo.25053091'
ARCHIVE_CITATION = 'Olorede, K. O. (2026). Research Software Adoption and Impact Observatory (Version 1.0.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25053092'
ARCHIVE_NOTE = 'Cite the fixed v1.0.0 source-and-evidence archive; live report evidence has separate cut-offs.'
PROFILES = {'academic':'Academic Impact Statement','portfolio':'Research Software Portfolio Report','institutional':'Institutional Research Impact Report','annual':'Annual Software Adoption Report'}
PAGES = {'index.html':'Portfolio overview','international-reach.html':'International reach','benchmarking.html':'Comparative adoption','scholarly-impact.html':'Scholarly impact','scientific-usefulness.html':'Scientific usefulness'}
PAGE_BREAK = {'academic':None, 'portfolio':'Scholarly and ecosystem evidence','institutional':'Scholarly and ecosystem evidence','annual':'Age-matched adoption comparison'}
DISCLAIMER = 'Personal research initiative of Kabir Opeyemi Olorede; not an official university publication or endorsement.'
LIMIT = 'Counts are recorded download events from the monitored CRAN mirror, not unique users, installations, institutions or worldwide totals. Automated traffic can contribute. Adoption does not establish scientific superiority.'

def require(test, message):
    if not test: raise ValueError(message)
def csvrows(path):
    with path.open(encoding='utf-8-sig',newline='') as f: return list(csv.DictReader(f))
def readjson(path): return json.loads(path.read_text(encoding='utf-8'))
def digest(path, alg='sha256'): return hashlib.new(alg,path.read_bytes()).hexdigest()
def whole(v):
    a=float(v); require(a>=0 and a.is_integer(),f'Invalid count {v}'); return int(a)
def num(v): return f'{whole(v):,}'
def pct(v): return 'Not available' if v is None else f'{100*float(v):.2f}%'
def pcent(v): return 'Not available' if v in (None,'','NA') else f'{float(v):.0f}%'
def dec(v): return 'Not available' if v is None else f'{float(v):.2f}'
def indexed(rows,key,expected):
    out={x[key]:x for x in rows}; require(len(out)==len(rows) and set(out)==set(expected),f'Unexpected {key} registry'); return out
class Payload(HTMLParser):
    def __init__(self, ident): super().__init__(convert_charrefs=False); self.ident=ident; self.inside=False; self.parts=[]; self.count=0
    def handle_starttag(self,tag,attrs):
        if tag=='script' and dict(attrs).get('id')==self.ident and dict(attrs).get('type')=='application/json': self.inside=True; self.count+=1
    def handle_endtag(self,tag):
        if tag=='script': self.inside=False
    def handle_data(self,data):
        if self.inside: self.parts.append(data)
def payload(path,ident):
    p=Payload(ident); p.feed(path.read_text(encoding='utf-8')); require(p.count==1,f'Payload not unique: {path}'); return json.loads(''.join(p.parts))

def load(root):
    root=Path(root); sources=['data/public/portfolio_summary.csv','data/cran/monthly_downloads.csv','data/cran/annual_downloads.csv','docs/international-reach.html','docs/benchmarking.html','docs/scholarly-impact.html','data/scientific/manifest.csv','data/scientific/provenance.json','data/scientific/pilot_results.csv','data/scientific/metric_reconciliation.csv']
    p=indexed(csvrows(root/sources[0]),'package',PACKAGES); dates={x['data_through'] for x in p.values()}; require(len(dates)==1,'Mixed CRAN cutoffs'); cutoff=dates.pop(); date.fromisoformat(cutoff)
    total=sum(whole(x['total_downloads']) for x in p.values()); recent=sum(whole(x['last_30_days']) for x in p.values())
    m=csvrows(root/sources[1]); a=csvrows(root/sources[2]);
    for rows,k in ((m,'month'),(a,'year')):
        require(len({(x['package'],x[k]) for x in rows})==len(rows),'Duplicate calendar rows')
        require(set(x['package'] for x in rows)<=set(PACKAGES),'Unknown package')
        for pkg in PACKAGES: require(sum(whole(x['downloads']) for x in rows if x['package']==pkg)==whole(p[pkg]['total_downloads']),f'Calendar reconciliation: {pkg}, {k}')
    g=payload(root/sources[3],'payload'); geo=indexed(g['indicators'],'scope',('ALL',*PACKAGES)); G=geo['ALL']
    for pkg in ('ALL',*PACKAGES):
        x=geo[pkg]; expected=total if pkg=='ALL' else whole(p[pkg]['total_downloads']); require(x['reference_end']==cutoff and whole(x['reference_downloads'])==expected,'Geography reference mismatch'); require(0<=whole(x['validated_dates'])<=whole(x['eligible_dates']),'Invalid dates'); require(whole(x['known_downloads'])+whole(x['unknown_downloads'])==whole(x['processed_downloads'])<=expected,'Geography counts mismatch')
        for k,n,d in [('date_coverage','validated_dates','eligible_dates'),('extraction_coverage','processed_downloads','reference_downloads'),('geolocation_completeness','known_downloads','processed_downloads')]:
            want=whole(x[n])/whole(x[d]) if whole(x[d]) else None; actual=x[k]; require((want is None and actual is None) or (want is not None and actual is not None and abs(want-actual)<1e-10),'Geography fraction mismatch')
    for k in ('processed_downloads','known_downloads','unknown_downloads','nigeria_downloads'): require(sum(whole(geo[z][k]) for z in PACKAGES)==whole(G[k]),'Geography aggregation mismatch')
    b=payload(root/sources[4],'data'); require(b['cutoff']==cutoff and b['registry_md5']=='126c0db33ae1bcef49c5654259766b95','Benchmark cutoff/registry mismatch')
    B=indexed([x for x in b['benchmarks'] if x['horizon_days']==30 and x['cohort']=='direct_all_eras' and x['sensitivity']=='release'],'target',PACKAGES)
    for x in B.values(): require(not (x['n']<5 or x['status'] in ('partial_cohort','target_window_unavailable')) or x['percentile'] is None,'Suppressed benchmark percentile exposed')
    s=payload(root/sources[5],'data'); S=indexed(s['summary'],'package',PACKAGES)
    # Use the published, adjudicated scholarly payload (not unreviewed current.json).
    identities=s['identities']; require(len({(x['package'],x['doi'].lower()) for x in identities})==len(identities),'Duplicate scholarly identities')
    for pkg in PACKAGES: require(sum(x['package']==pkg and x['role']!='method' for x in identities)==S[pkg]['software_dois'],'Software identity mismatch')
    manifest=csvrows(root/sources[6]); require(len(manifest)==14 and len({x['path'] for x in manifest})==14,'Scientific manifest mismatch')
    for x in manifest:
        require(re.fullmatch(r'data/scientific/[A-Za-z0-9_.-]+|docs/scientific-usefulness\.html',x['path']) is not None,'Unsafe manifest path'); require(digest(root/x['path'],'md5')==x['md5'],'Scientific frozen evidence changed: '+x['path'])
    sci=readjson(root/sources[7]); fits=csvrows(root/sources[8]); checks=csvrows(root/sources[9]); require(len(fits)==156 and all(x['status']=='ok' for x in fits) and len({(x['scenario'],x['replicate'],x['task'],x['method']) for x in fits})==156,'Scientific execution mismatch'); require(sum(whole(x['comparisons']) for x in checks)==444 and all(float(x['max_abs_error'])<=1e-7 for x in checks),'Scientific reconciliation mismatch')
    return dict(p=p,cutoff=cutoff,total=total,recent=recent,months=m,annual=a,geo=geo,gmeta={k:g.get(k) for k in ('generated_utc','commit')},bench=B,peer_cutoff=b['peer_snapshot_cutoff'],sch=S,schmeta=s['meta'],schstate=s['state'],identities=identities,sci=sci,sources={x:digest(root/x) for x in sources})

def section(title,*blocks): return (title,blocks)
def table(headers,rows): return ('table',headers,rows)
def para(text): return ('p',text)
def make_reports(d):
    p=d['p']; g=d['geo']['ALL']; S=d['sch']; B=d['bench']; cutoff=d['cutoff']; y=cutoff[:4]; total=num(d['total']); recent=num(d['recent']); geo_date=f"{num(g['validated_dates'])}/{num(g['eligible_dates'])} dates ({pct(g['date_coverage'])})"; geo_events=f"{num(g['processed_downloads'])}/{total} events ({pct(g['extraction_coverage'])})"; geo_known=f"{num(g['known_downloads'])}/{num(g['processed_downloads'])} processed events ({pct(g['geolocation_completeness'])})"; reach=num(g['countries_territories']);
    versions=table(['Package','CRAN version*','Total','Last 30 days','Mean/day','Codecov badge†'],[[z,S[z]['cran_version'],num(p[z]['total_downloads']),num(p[z]['last_30_days']),dec(p[z]['mean_daily_downloads']),pcent(p[z]['codecov_badge_percent']) if p[z]['codecov_status']=='observed' else 'Unavailable'] for z in PACKAGES]);
    # DOI identities are not citations; per-package associations are not unique works across portfolio.
    scholarly=table(['Package','Software DOIs','External citations identified','Independent applications identified','Direct required dependants'],[[z,num(S[z]['software_dois']),num(S[z]['external_citations_identified']),num(S[z]['independent_applications_identified']),num(S[z]['direct_required'])] for z in PACKAGES]);
    sch_note=f"* CRAN versions and scholarly counts: {d['schmeta']['snapshot_utc']}. Latest retrieval attempt: {d['schstate']['attempt_utc']} ({d['schstate']['status']}). Citation discovery is bounded; OpenAlex and full text are not searched by this workflow. Identified counts are not exhaustive; registered DOIs are software identities, not citations. Dependency counts describe the validated CRAN snapshot only."
    code_note='† Codecov badges are rounded observations for repository branches, not independent release-specific coverage or proof of correctness. Snapshot dates: '+', '.join(z+' '+p[z]['snapshot_utc'] for z in PACKAGES)+'.'
    adoption=section('Recorded adoption',para(f'The three-package portfolio has {total} recorded downloads through {cutoff}, including {recent} in the last 30 observed calendar days.'),versions,para(code_note))
    geography=section('International reach',para(f'The reconciled geographical archive covers {geo_date} and {geo_events}. Geolocation is known for {geo_known}. Within the processed subset, {reach} countries and territories are identified; {num(g["nigeria_downloads"])} events are attributed to Nigeria. These are partial mirror records, not verified national user populations.'))
    sci=section('Scientific and computational evidence',para(f"Frozen exploratory snapshot dated {d['sci']['snapshot_date']}: 156 original procedure executions completed without recorded warnings or failures; 444 numerical checks passed at absolute tolerance 10⁻⁷. The audit recomputed metrics from exported predictions and directions, not independently refitted estimators."),para('The pilot contains two Gaussian regimes and three replications per regime. High-dimensional generalisation and probability calibration were weak; the survival sparse path did not recover the exact support. No general superiority, large-scale scalability or external clinical validity is established.'))
    bench=section('Age-matched adoption comparison',table(['Package','First 30 days','Direct peers','Peer median','Percentile'],[[z,num(B[z]['target_total']) if B[z]['target_total'] is not None else 'Immature',num(B[z]['n']),dec(B[z]['median']),dec(B[z]['percentile']) if B[z]['percentile'] is not None else 'Suppressed'] for z in PACKAGES]),para('Primary cohort: direct methodological peers across release eras, release-anchored 30-day windows. Percentiles suppressed for fewer than five usable peers or incomplete cohorts. Purposive cohorts and historical era effects prevent population rankings. Target cutoff '+cutoff+'; latest cached peer date '+d['peer_cutoff']+'.'))
    schol=section('Scholarly and ecosystem evidence',scholarly,para(sch_note))
    capability=section('Research software contributions',para('risdr implements covariance-regularised sufficient dimension reduction for continuous responses, with sparse categorical and right-censored survival workflows. spfcICOMP provides shrinkage principal fitted components for regression and classification. ssurvdr implements survival-informed SAVE, reduced Cox models and post-estimation row-support selection.'),para('Documented application pathways: risdr Environmental Performance Index; spfcICOMP Riboflavin and Golub leukaemia; ssurvdr simulated censored-data worked example. These are existing documentation, not newly audited empirical outcomes.'))
    sources=section('Evidence and interpretation',para(LIMIT),para('Archived software: '+ARCHIVE_CITATION),para('Live source: '+BASE+' | Repository: '+REPO),para('ORCID: https://orcid.org/0000-0001-5065-6516. '+DISCLAIMER))
    # Only observed calendar totals; do not use upstream monthly mean/max fields.
    years=sorted({x['year'] for x in d['annual']}); annual_rows=[[yr,*[num(sum(whole(x['downloads']) for x in d['annual'] if x['year']==yr and x['package']==z)) for z in PACKAGES],num(sum(whole(x['downloads']) for x in d['annual'] if x['year']==yr)), 'Year to date' if yr==y and cutoff[5:]!='12-31' else 'Observed year'] for yr in years]
    months=sorted({x['month'] for x in d['months'] if x['month'][:4]==y}); month_rows=[[mo[:7],*[num(sum(whole(x['downloads']) for x in d['months'] if x['month']==mo and x['package']==z)) for z in PACKAGES],num(sum(whole(x['downloads']) for x in d['months'] if x['month']==mo)), 'Partial calendar month' if mo[:7]==cutoff[:7] and date.fromisoformat(cutoff).day < __import__('calendar').monthrange(int(y),int(mo[5:7]))[1] else 'Observed period'] for mo in months]
    calendar=section('Calendar-year and monthly download totals',table(['Year',*PACKAGES,'Portfolio','Period'],annual_rows),table(['Month',*PACKAGES,'Portfolio','Period'],month_rows),para('Months before first observed positive counts are shown as zero only in the calendar aggregate; partial launch months are not directly comparable with full months. Current year is incomplete unless the cutoff is 31 December. No extrapolation to year end.'))
    regional=section('Package-level geographical coverage',table(['Package','Processed events','Known events','Countries/territories','Nigeria events'],[[z,num(d['geo'][z]['processed_downloads']),num(d['geo'][z]['known_downloads']),num(d['geo'][z]['countries_territories']),num(d['geo'][z]['nigeria_downloads'])] for z in PACKAGES]),para('Countries are not additive across packages; the portfolio count is the union. No institutional affiliation is inferred from IP-derived country codes.'))
    doi=section('Registered CRAN software identifiers',*[para(z+': https://doi.org/'+next(x['doi'] for x in d['identities'] if x['package']==z and x['role']=='cran_package')) for z in PACKAGES])
    academic_sources=section('Evidence and interpretation',para(LIMIT),para('Archive v1.0.0: '+ARCHIVE_DOI+' | Live source: '+BASE),para(DISCLAIMER))
    academic_sci=section('Scientific evidence',para(f"Frozen snapshot {d['sci']['snapshot_date']}: 156 successful original executions; 444 independently recalculated metrics within 10⁻⁷. Only two Gaussian regimes and three replications each; weak high-dimensional generalisation, calibration and survival support recovery. Recalculation is not independent refitting; no general superiority established."))
    return {'academic':[adoption,geography,schol,academic_sci,academic_sources], 'portfolio':[capability,adoption,bench,schol,doi,sci,sources], 'institutional':[adoption,geography,regional,schol,sci,sources], 'annual':[calendar,adoption,bench,geography,sources]}

CSS='''*{box-sizing:border-box}body{margin:0;background:#f2f6f3;color:#19362b;font:15px/1.45 Arial,sans-serif}main{max-width:1040px;margin:auto;padding:30px;background:white}header{border-bottom:3px solid #176144;padding-bottom:12px;display:flex;align-items:center;gap:16px}header img{width:62px;height:auto}h1{font-size:26px;margin:4px 0}h2{font-size:18px;color:#176144;margin:20px 0 7px}p{margin:6px 0 10px}small,.muted{color:#52675e}table{width:100%;border-collapse:collapse;margin:8px 0 12px;font-size:13px}th,td{text-align:left;padding:7px 8px;border-bottom:1px solid #ccdcd3;overflow-wrap:anywhere}th{background:#e7f0ea}a{color:#176144}nav{margin:12px 0;display:flex;flex-wrap:wrap;gap:14px}button{background:#176144;color:white;border:0;border-radius:4px;padding:9px 14px;cursor:pointer}section{margin-bottom:12px}footer{border-top:1px solid #ccc;color:#52675e;font-size:12px;padding-top:10px}@page{size:A4;margin:13mm 14mm}@media print{body{background:white;font-size:10pt}main{padding:0;max-width:none}nav,button,.screen{display:none!important}header img{width:45px}h1{font-size:19pt}h2{font-size:12pt;break-after:avoid}table{font-size:9pt}tr{break-inside:avoid}thead{display:table-header-group}p{orphans:2;widows:2}section{margin-bottom:8px}.page-break{break-before:page}footer{font-size:8pt}}'''
def render_html(profile,sections,d,logo):
    e=html.escape; title=PROFILES[profile]; head=f'<header><img src="{logo}" alt="KWASU crest"><div><small>KWARA STATE UNIVERSITY · DEPARTMENT OF STATISTICS AND MATHEMATICAL SCIENCES</small><h1>{e(title)}</h1><p>Research Software Adoption and Impact Observatory · Kabir Opeyemi Olorede</p><small>CRAN evidence through {d["cutoff"]}</small></div></header>'
    if d.get('preview_fixture'): head += '<p class="muted">Preview: reconstructed fixture from inspected repository values; local production validation pending.</p>'
    nav=f'<nav><a href="index.html">Reporting centre</a><a href="{profile}.docx">Download Word</a><button onclick="window.print()">Print / Save PDF</button><a href="{BASE}">Observatory</a><a href="{ARCHIVE_DOI}">Archived software v1.0.0</a></nav>'
    parts=[]
    for t,blocks in sections:
        parts.append(('<section class="page-break">' if PAGE_BREAK[profile]==t else '<section>')+'<h2>'+e(t)+'</h2>')
        for block in blocks:
            if block[0]=='p': parts.append('<p>'+e(block[1])+'</p>')
            else:
                parts.append('<table><thead><tr>'+''.join('<th>'+e(str(v))+'</th>' for v in block[1])+'</tr></thead><tbody>'+''.join('<tr>'+''.join('<td>'+e(str(v))+'</td>' for v in r)+'</tr>' for r in block[2])+'</tbody></table>')
        parts.append('</section>')
    return '<!doctype html><html lang="en-GB"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>'+e(title)+'</title><style>'+CSS+'</style><main>'+head+nav+''.join(parts)+'<footer>'+e(DISCLAIMER)+'</footer></main></html>\n'

W='http://schemas.openxmlformats.org/wordprocessingml/2006/main'
def w(name): return '{'+W+'}'+name
def node(parent,name,**attrs): return ET.SubElement(parent,w(name),{w(k):str(v) for k,v in attrs.items()})
def paragraph(parent,text,style=None,bold=False,pagebreak=False):
    p=node(parent,'p');
    if style or pagebreak:
        pp=node(p,'pPr')
        if style: node(pp,'pStyle',val=style)
        if pagebreak: node(pp,'pageBreakBefore')
    r=node(p,'r');
    if bold: node(node(r,'rPr'),'b')
    t=node(r,'t');t.set('{http://www.w3.org/XML/1998/namespace}space','preserve');t.text=str(text);return p

def render_docx(template,output,profile,sections,d):
    with zipfile.ZipFile(template) as src:
        doc=ET.fromstring(src.read('word/document.xml')); doc.attrib.pop('{http://schemas.openxmlformats.org/markup-compatibility/2006}Ignorable',None); body=doc.find(w('body')); sect=body.find(w('sectPr')); require(sect is not None,'Template missing sectPr'); body.remove(sect)
        for child in list(body): body.remove(child)
        paragraph(body,PROFILES[profile],'Title');paragraph(body,'Research Software Adoption and Impact Observatory | Kabir Opeyemi Olorede','Subtitle');paragraph(body,'CRAN evidence through '+d['cutoff'],'Subtitle')
        if d.get('preview_fixture'): paragraph(body,'Preview: reconstructed fixture from inspected repository values; local production validation pending.','Subtitle')
        for title,blocks in sections:
            paragraph(body,title,'Heading1',pagebreak=PAGE_BREAK[profile]==title)
            for block in blocks:
                if block[0]=='p': paragraph(body,block[1]);continue
                headers,rows=block[1:]; tbl=node(body,'tbl'); pr=node(tbl,'tblPr');node(pr,'tblStyle',val='TableGrid');node(pr,'tblW',w='0',type='auto');node(pr,'tblLayout',type='fixed'); widths=[int(9600/len(headers))]*len(headers); grid=node(tbl,'tblGrid'); [node(grid,'gridCol',w=x) for x in widths]
                for i,row in enumerate([headers]+list(rows)):
                    tr=node(tbl,'tr');tp=node(tr,'trPr');node(tp,'cantSplit');
                    if i==0: node(tp,'tblHeader')
                    for val,width in zip(row,widths):
                        tc=node(tr,'tc');tcpr=node(tc,'tcPr');node(tcpr,'tcW',w=width,type='dxa');
                        if i==0: node(tcpr,'shd',fill='E7F0EA')
                        paragraph(tc,val,'ReportTable',bold=i==0)
        body.append(sect)
        data=ET.tostring(doc,encoding='utf-8',xml_declaration=True)
        # Preserve template package parts and all header/footer relationships.
        with zipfile.ZipFile(output,'w',compression=zipfile.ZIP_DEFLATED) as dst:
            for info in src.infolist(): dst.writestr(info,data if info.filename=='word/document.xml' else src.read(info.filename))

def build(root,out,pdf_converter=None,preview_fixture=False):
    root=Path(root).resolve(); out=Path(out).resolve(); d=load(root); reports=make_reports(d); d['preview_fixture']=preview_fixture; out.mkdir(parents=True,exist_ok=True)
    import base64
    logo='data:image/png;base64,'+base64.b64encode((root/'docs/assets/kwasu-logo.png').read_bytes()).decode('ascii')
    template=Path(__file__).with_name('reference.docx'); require(template.exists(),'Missing Word reference')
    for k,blocks in reports.items():
        (out/(k+'.html')).write_text(render_html(k,blocks,d,logo),encoding='utf-8',newline='\n');render_docx(template,out/(k+'.docx'),k,blocks,d)
    links=''.join(f'<section><h2>{html.escape(v)}</h2><nav><a href="{k}.html">Open printable report</a><a href="{k}.docx">Editable Word</a></nav></section>' for k,v in PROFILES.items())
    nav=' · '.join(f'<a href="{BASE+k}">{v}</a>' for k,v in PAGES.items())
    index=f'<!doctype html><html lang="en-GB"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Reporting centre</title><style>{CSS}</style><main><header><img src="{logo}" alt="KWASU crest"><div><small>KWARA STATE UNIVERSITY · DEPARTMENT OF STATISTICS AND MATHEMATICAL SCIENCES</small><h1>Research software impact reporting centre</h1><p>Kabir Opeyemi Olorede · CRAN evidence through {d["cutoff"]}</p></div></header><p>Four report profiles from the same reconciled evidence. Open a report and choose Print / Save PDF, or download its editable Word version.</p>{links}<p>{'Preview: reconstructed fixture from inspected repository values; manifest hashes identify fixture inputs, not remote file bytes.' if preview_fixture else ''}</p><p>{LIMIT}</p><p><strong>Cite archived software:</strong> {html.escape(ARCHIVE_CITATION)} <a href="{ARCHIVE_DOI}">Zenodo v1.0.0</a> · <a href="{CONCEPT_DOI}">All versions</a>. {ARCHIVE_NOTE}</p><p><a href="source_manifest.json">Source snapshot manifest (SHA-256)</a></p><nav>{nav}</nav><footer>{DISCLAIMER}</footer></main></html>\n'
    (out/'index.html').write_text(index,encoding='utf-8',newline='\n')
    (out/'source_manifest.json').write_text(json.dumps({'preview_fixture':preview_fixture,'cran_cutoff':d['cutoff'],'scholarly_snapshot':d['schmeta']['snapshot_utc'],'peer_cache_cutoff':d['peer_cutoff'],'scientific_snapshot':d['sci']['snapshot_date'],'source_sha256':d['sources']},indent=2)+'\n',encoding='utf-8',newline='\n')
    if pdf_converter:
        converter=shutil.which(pdf_converter) or str(Path(pdf_converter).resolve()); require(Path(converter).is_file(),'LibreOffice executable not found')
        with tempfile.TemporaryDirectory(prefix='wp14_pdf_') as temp:
            t=Path(temp); profile=(t/'lo_profile').as_uri()
            subprocess.run([converter,'-env:UserInstallation='+profile,'--headless','--convert-to','pdf','--outdir',str(t)]+[str(out/(k+'.docx')) for k in reports],check=True,timeout=120,capture_output=True)
            for k in reports:
                pdf=out/(k+'.pdf'); require(not pdf.exists(),f'Refusing to overwrite {pdf}'); f=t/(k+'.pdf');require(f.is_file() and f.read_bytes().startswith(b'%PDF-'),f'PDF export failed: {k}');shutil.copyfile(f,pdf)
    print(f'WP14 REPORT RECONCILIATION: PASS | {d["total"]} events | {d["geo"]["ALL"]["validated_dates"]} geography dates | 444 scientific checks')
    print('WP14 REPORT BUILD: PASS | 4 HTML + 4 DOCX + index + source manifest'+(' + 4 PDF' if pdf_converter else ''))
    return d

def link(root):
    root=Path(root); marker='<!-- wp14-report-link -->';block=marker+'<p><a href="reports/index.html"><strong>Academic and institutional impact reports</strong></a></p>'
    # Scientific page is checksum-frozen; preserve its bytes. Reports accessible via overview.
    for name in list(PAGES)[:-1]:
        p=root/'docs'/name; s=p.read_text(encoding='utf-8'); require(s.count('</header>')==1,'Unexpected header: '+name)
        if marker not in s: p.write_text(s.replace('</header>',block+'</header>',1),encoding='utf-8',newline='\n')
    p=root/'README.md';s=p.read_text(encoding='utf-8');
    if marker not in s: p.write_text(s.rstrip()+'\n\n'+marker+'\n## Academic and institutional impact reports\n\n[Reporting centre]('+BASE+'reports/index.html)\n\nFour report profiles from a common reconciled snapshot.\n',encoding='utf-8',newline='\n')
    # WP15: restore citation links after the normal overview and README rebuild.
    doi_marker='<!-- wp15-archive-citation -->'
    p=root/'docs/index.html'; s=p.read_text(encoding='utf-8')
    require(s.count('</header>')==1,'Unexpected overview header')
    if doi_marker not in s:
        badge=f'<a href="{ARCHIVE_DOI}" style="display:inline-block;background:#176144;color:white;padding:3px 8px;border-radius:4px;font-size:12px;text-decoration:none">DOI {ARCHIVE_DOI.rsplit("/",2)[-2]}/{ARCHIVE_DOI.rsplit("/",1)[-1]}</a>'
        citation=doi_marker+f'<p>{badge} · <a href="{CONCEPT_DOI}">All versions</a></p><p><small>{html.escape(ARCHIVE_CITATION)}<br>{html.escape(ARCHIVE_NOTE)}</small></p>'
        p.write_text(s.replace('</header>',citation+'</header>',1),encoding='utf-8',newline='\n')
    p=root/'README.md'; s=p.read_text(encoding='utf-8')
    if doi_marker not in s:
        block=f'\n\n{doi_marker}\n## Cite the observatory\n\n[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25053092.svg)]({ARCHIVE_DOI})\n\n{ARCHIVE_CITATION}\n\n[All versions]({CONCEPT_DOI}). {ARCHIVE_NOTE}\n'
        p.write_text(s.rstrip()+block,encoding='utf-8',newline='\n')
    print('WP15 DOI INTEGRATION: PASS | overview and README; frozen scientific page unchanged')
    print('WP14 NAVIGATION: PASS | four dynamic dashboards and README; frozen scientific page unchanged')

def main():
    a=argparse.ArgumentParser();a.add_argument('--root',default='.');a.add_argument('--output');a.add_argument('--publish',action='store_true');a.add_argument('--pdf-converter');a.add_argument('--preview-fixture',action='store_true');args=a.parse_args();root=Path(args.root).resolve();out=Path(args.output).resolve() if args.output else root/'docs/reports';
    if args.publish: require(out==root/'docs/reports' and not args.pdf_converter and not args.preview_fixture,'Publish scope must be docs/reports without local PDFs')
    else: require(root not in out.parents and out!=root,'Preview output must be outside repository')
    if args.publish:
        load(root)
        link(root)
    build(root,out,args.pdf_converter,args.preview_fixture)
if __name__=='__main__': main()
