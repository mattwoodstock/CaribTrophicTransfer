"""Parse public St. Croix fishery data from downloaded documents into CSVs.
Sources (data-raw/sedar/pdf/):
  s80_wp10_landings.pdf  SEDAR80-WP-10 (Martinez-Rivera et al. 2022) Tables 6-8: St. Croix queen triggerfish
                         landings and trips by gear, total landings and trips by gear, 1998-2019
  s80_rd17_expansion.pdf SEDAR80-RD17 (= SEDAR4-DW-08) Table 21: reported and expanded St. Croix landings 1974-2002
  stx_qtf_sar_2024.pdf   St. Croix queen triggerfish SAR (SEFSC, 3 Apr 2024) Table 4: NCRMP RVC index 2001-2019
  acl_stx_fmp.html       NOAA Fisheries ACL monitoring, St. Croix FMP: landings by stock/complex 2020-2024
  acl_hist_reef.html     NOAA Fisheries historical ACL monitoring, Reef Fish FMP (St. Croix table): 2012-2019
  acl_hist_conch.html    NOAA Fisheries historical ACL monitoring, Queen Conch FMP: 2012-2019
Run (from repository root):  python3 -I Projects/StCroix_Trap/data-raw/public_fishery/parse_public_sources.py
"""
import re, html, csv, os, sys
base = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..')
pdf = os.path.join(base, 'sedar', 'pdf'); out = os.path.join(base, 'public_fishery')
num = lambda s: float(s.replace(',', '')) if s not in ('', '.', 'CONF', 'conf.', 'conf') else None
def w(name, header, rows, src):
    with open(os.path.join(out, name), 'w', newline='') as f:
        c = csv.writer(f); c.writerow(header + ['source']); [c.writerow(list(r) + [src]) for r in rows]
    print(name, len(rows))
wp10 = open(os.path.join(pdf, 's80_wp10_landings.txt')).read().split('\n')
def block(start_pat, n):
    i = next(k for k, l in enumerate(wp10) if re.search(start_pat, l)); return wp10[i:i + n]
# Table 6: year, QT lb, QT trips, total lb, total trips
rows = []
for l in block(r'St\. Croix TF\s+St\. Croix', 30):
    if l.strip().startswith('Total'): break
    m = re.match(r'\s+((?:19|20)\d\d)\s+([\d,]+)\s+([\d,]+)\s+([\d,]+)\s+([\d,]+)\s*$', l)
    if m: rows.append([int(m[1])] + [num(m[k]) for k in range(2, 6)])
w('stx_total_landings_trips_1998_2019.csv', ['year', 'qt_landings_lb', 'qt_trips', 'total_landings_lb', 'total_trips'], rows,
  'SEDAR80-WP-10 Table 6')
# Table 7: QT by gear (pots/traps, diving, hook&line, other); blanks = confidential
rows = []
for l in block(r'St\. Croix TF Landings \(lb\)', 30):
    m = re.match(r'\s+((?:19|20)\d\d)\s+(.*)$', l)
    if m:
        v = re.findall(r'[\d,]+', m[2]); v = [num(x) for x in v] + [None] * (4 - len(v))
        rows.append([int(m[1])] + v[:4])
w('stx_qt_landings_by_gear_1998_2019.csv', ['year', 'pots_traps_lb', 'diving_lb', 'hook_line_lb', 'other_lb'], rows,
  'SEDAR80-WP-10 Table 7 (blank = confidential)')
# Table 8: total trips by gear (last four numbers on each row)
rows = []
for l in block(r'St\. Croix TF Trips \(n\)', 32):
    m = re.match(r'\s+((?:19|20)\d\d)\s+(.*)$', l)
    if m:
        v = [num(x) for x in re.findall(r'[\d,]+', m[2])]
        rows.append([int(m[1])] + v[-4:])
w('stx_trips_by_gear_1998_2019.csv', ['year', 'pots_traps_trips', 'diving_trips', 'hook_line_trips', 'other_trips'], rows,
  'SEDAR80-WP-10 Table 8 (all-species trips)')
# RD17 Table 21: reported and expanded STX
rd = open(os.path.join(pdf, 's80_rd17_expansion.txt')).read().split('\n')
i = next(k for k, l in enumerate(rd) if 'Table 21.' in l); rows = []
for l in rd[i:i + 40]:
    v = re.findall(r'[\d,]+', l)
    if len(v) == 8 and v[0] == v[4] and re.match(r'(19|20)\d\d', v[0]):
        rows.append([int(v[0]), num(v[2]), num(v[6])])
w('stx_reported_expanded_1974_2002.csv', ['year', 'reported_lb', 'expanded_lb'], rows, 'SEDAR80-RD17 (SEDAR4-DW-08) Table 21')
# QT SAR Table 4: NCRMP RVC index
sar = open(os.path.join(pdf, 'stx_qtf_sar_2024.txt')).read().split('\n')
i = next(k for k, l in enumerate(sar) if l.strip().startswith('Table 4.')); rows = []
for l in sar[i:i + 80]:
    m = re.match(r'\s+((?:19|20)\d\d)\s+([\d.]+)\s+([\d.]+)\s*$', l)
    if m: rows.append([int(m[1]), float(m[2]), float(m[3])])
w('stx_qt_rvc_index_2001_2019.csv', ['year', 'index', 'se_log'], rows, 'St. Croix Queen Triggerfish SAR (SEFSC 2024) Table 4')
# ACL pages
def tables(f):
    s = open(os.path.join(pdf, f), errors='ignore').read(); res = []
    for t in re.findall(r'<table.*?</table>', s, flags=re.S):
        rr = []
        for r in re.findall(r'<tr.*?</tr>', t, flags=re.S):
            rr.append([html.unescape(re.sub(r'<[^>]+>', '', c)).strip() for c in re.findall(r'<t[hd][^>]*>(.*?)</t[hd]>', r, flags=re.S)])
        res.append(rr)
    return res
rows = []
cur = tables('acl_stx_fmp.html')
for t in cur:
    hdr = t[0]; yrs = [int(re.match(r'(\d{4})', h)[1]) for h in hdr if re.match(r'\d{4}', h)]
    for r in t[1:]:
        name = re.sub(r'\d$', '', r[0]).strip(); vals = r[-len(yrs):]
        for y, v in zip(yrs, vals): rows.append([y, name, num(v), 'preliminary' if y == 2024 else ''])
hist = tables('acl_hist_reef.html')[3]   # 4th table = St. Croix (heading verified)
yrs = [int(h) for h in hist[0][2:]]
for r in hist[1:]:
    for y, v in zip(yrs, r[2:]): rows.append([y, 'OLD:' + r[0], num(v), ''])
cq = tables('acl_hist_conch.html')[0]
for y, v in zip([int(h) for h in cq[0][1:]], cq[1][1:]): rows.append([y, 'Queen conch', num(v), ''])
w('stx_acl_landings_2012_2024.csv', ['year', 'complex', 'landings_lb', 'note'], rows,
  'NOAA Fisheries ACL monitoring (St. Croix FMP 2020-2024; historical Reef Fish and Queen Conch FMP tables 2012-2019)')
