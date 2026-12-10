# WP8: Institutional branding of generated public outputs.
# No network calls, data changes, or credential access.
brand_dashboard <- function(write = TRUE) {
  read_utf8 <- function(path) paste(readLines(path, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
  replace_once <- function(x, old, new) {
    hits <- gregexpr(old, x, fixed = TRUE)[[1L]]
    stopifnot(length(hits) == 1L, hits[1L] > 0L)
    sub(old, new, x, fixed = TRUE)
  }
  html <- read_utf8('docs/index.html')
  readme <- read_utf8('README.md')
  title <- 'Research Software Adoption and Impact Observatory'
  disclaimer <- 'Personal research software monitoring initiative; not an official university publication.'
  if (!grepl('<!-- wp8-branding -->', html, fixed = TRUE)) {
    html <- replace_once(html, '<title>R package download tracker</title>', paste0('<title>', title, '</title>'))
    old_header <- '<header><small>ILOVEMATHS \u00b7 RESEARCH SOFTWARE</small><h1>R package download tracker</h1>'
    header <- paste0('<header><!-- wp8-branding -->',
      '<div class="kwasu-brand"><img src="assets/kwasu-logo.png" alt="Kwara State University crest" width="140" height="98">',
      '<div><strong>KWARA STATE UNIVERSITY</strong><br>Department of Statistics and Mathematical Sciences<br><small>Malete, Kwara State, Nigeria</small></div></div>',
      '<p class="eyebrow">STATISTICS &middot; DATA SCIENCE &middot; RESEARCH SOFTWARE</p>',
      '<h1>', title, '</h1><p class="author">Kabir Opeyemi Olorede, Ph.D.</p>',
      '<p>Download activity and software quality monitoring</p>',
      '<p class="profile-links"><a href="https://orcid.org/0000-0001-5065-6516">ORCID</a> &middot; ',
      '<a href="https://scholar.google.com/citations?user=21IX_ZMAAAAJ">Google Scholar</a> &middot; ',
      '<a href="https://github.com/ilovemaths">GitHub</a></p><small>', disclaimer, '</small>')
    html <- replace_once(html, old_header, header)
    css <- paste0('<style id="wp8-brand-style">',
      'body{background:#f5f8f5;color:#183327}header{border-bottom-color:#18733d}',
      '.kwasu-brand{display:flex;align-items:center;gap:18px;color:#165b32;font-size:15px}',
      '.kwasu-brand img{width:140px;height:auto;flex-shrink:0;border-radius:6px}',
      '.eyebrow{font-size:12px;font-weight:700;letter-spacing:.08em;color:#18733d}',
      'h1{margin:.35em 0}.author{font-size:18px;font-weight:650;margin:.4em 0}',
      '.kpi,a{color:#18733d}th{background:#edf5ed}.panel{border-color:#d7e4d9}',
      '@media(max-width:600px){main{padding:20px 12px}.kwasu-brand{gap:8px;font-size:13px}',
      '.kwasu-brand img{width:98px}.panel{padding:12px}th,td{padding:8px}}',
      '@media print{body{background:white}main{max-width:none;padding:0}header{padding-bottom:8px}',
      'h1{font-size:24pt}.kwasu-brand img{width:90px}.panel{padding:10px;margin:10px 0;box-shadow:none}',
      '.scroll{overflow:visible}table{table-layout:fixed;width:100%;font-size:8pt}',
      'th,td{white-space:normal;overflow-wrap:anywhere;padding:4px}thead{display:table-header-group}',
      'tr{break-inside:avoid}h2{break-after:avoid}img{break-inside:avoid;max-width:100%}',
      '.kpi{font-size:28pt}}</style>')
    html <- replace_once(html, '</head>', paste0(css, '</head>'))
  }
  if (!grepl('<!-- wp8-branding -->', readme, fixed = TRUE)) {
    old <- '# R package download tracker\n\nPublic research software monitoring for the ilovemaths R package portfolio.'
    new <- paste0('# ', title, '\n\n<!-- wp8-branding -->\n',
      '<img src="docs/assets/kwasu-logo.png" alt="Kwara State University crest" width="140">\n\n',
      '**Kabir Opeyemi Olorede, Ph.D.**\n\nDepartment of Statistics and Mathematical Sciences, Kwara State University, Nigeria.\n\n',
      'Public research software monitoring for the ilovemaths R package portfolio. ', disclaimer)
    readme <- replace_once(readme, old, new)
  }
  stopifnot(grepl(title, html, fixed = TRUE), grepl(title, readme, fixed = TRUE),
            grepl('src="assets/kwasu-logo.png"', html, fixed = TRUE),
            grepl('src="docs/assets/kwasu-logo.png"', readme, fixed = TRUE),
            grepl('wp8-brand-style', html, fixed = TRUE),
            grepl('CRAN data through', html, fixed = TRUE),
            grepl('Combined recorded CRAN downloads', readme, fixed = TRUE))
  if (write) {
    stopifnot(file.exists('docs/assets/kwasu-logo.png'))
    writeLines(enc2utf8(html), 'docs/index.html', useBytes = TRUE)
    writeLines(enc2utf8(readme), 'README.md', useBytes = TRUE)
  }
  invisible(list(html = html, readme = readme))
}
