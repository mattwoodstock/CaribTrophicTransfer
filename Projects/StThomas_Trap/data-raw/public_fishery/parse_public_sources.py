"""Parse public St. Thomas/St. John (STT/STJ) fishery data from downloaded documents into CSVs.
Sources (data-raw/sedar/pdf/, fetched by data-raw/download_public_sources.sh):
  s80_wp10_landings.pdf   SEDAR80-WP-10 (Martinez-Rivera et al. 2022) Tables 3-5: St. Thomas & St. John
                          queen triggerfish landings and trips by gear, total landings and trips by gear, 2000-2019
  s80_rd17_expansion.pdf  SEDAR80-RD17 (= SEDAR4-DW-08) Table 21: reported and expanded STT/STJ landings 1974-2002
  stt_qtf_sar_2024.pdf    St. Thomas and St. John queen triggerfish SAR (SEFSC, 3 Apr 2024) Table 4: NCRMP RVC index
  s91_dw08_lobster_landings_stt.pdf  SEDAR91-DW-08 Tables 3-4: STT/STJ spiny lobster landings, trips, traps/diving 1975-2023
  acl_sttstj_fmp.html     NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP: landings by stock/complex 2020-2024
  acl_hist_reef.html      NOAA Fisheries historical ACL monitoring, Reef Fish FMP (St. Thomas and St. John table): 2012-2019
Run (from repository root):  python3 -I Projects/StThomas_Trap/data-raw/public_fishery/parse_public_sources.py
"""
import re, html, csv, os
base = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..')
pdf = os.path.join(base, 'sedar', 'pdf'); out = os.path.join(base, 'public_fishery')
num = lambda s: float(s.replace(',', '')) if s not in ('', '.', '*', 'CONF', 'conf.', 'conf') else None
def w(name, header, rows, src):
    with open(os.path.join(out, name), 'w', newline='') as f:
        c = csv.writer(f); c.writerow(header + ['source']); [c.writerow(list(r) + [src]) for r in rows]
    print(name, len(rows))
txt = lambda f: open(os.path.join(pdf, f)).read().split('\n')
wp10 = txt('s80_wp10_landings.txt')
def block(lines, start_pat, n):
    i = next(k for k, l in enumerate(lines) if re.search(start_pat, l)); return lines[i:i + n]
# Table 3: year, QT lb, QT trips, total lb, total trips
rows = []
for l in block(wp10, r'Table 3\. Commercial', 30):
    m = re.match(r'\s+((?:19|20)\d\d)\s+([\d,]+)\s+([\d,]+)\s+([\d,]+)\s+([\d,]+)\s*$', l)
    if m: rows.append([int(m[1])] + [num(m[k]) for k in range(2, 6)])
w('stt_total_landings_trips_2000_2019.csv', ['year', 'qt_landings_lb', 'qt_trips', 'total_landings_lb', 'total_trips'], rows,
  'SEDAR80-WP-10 Table 3 (St. Thomas & St. John)')
# Table 4: QT by gear; column order pots/traps, hook&line, diving, other; blanks = confidential (column from the text position)
rows = []
for l in block(wp10, r'Table 4\. Commercial', 30):
    m = re.match(r'\s+((?:19|20)\d\d)\s+(.*)$', l)
    if not m: continue
    vals = {'trap': None, 'hook': None, 'diving': None, 'other': None}
    for mm in re.finditer(r'[\d,]+', l):
        if mm.start() < 12: continue
        end = mm.end()
        key = 'trap' if end <= 35 else 'hook' if end <= 55 else 'diving' if end <= 75 else 'other'
        vals[key] = num(mm.group())
    rows.append([int(m[1]), vals['trap'], vals['diving'], vals['hook'], vals['other']])
w('stt_qt_landings_by_gear_2000_2019.csv', ['year', 'pots_traps_lb', 'diving_lb', 'hook_line_lb', 'other_lb'], rows,
  'SEDAR80-WP-10 Table 4 (blank = confidential)')
# Table 5: total (all-species) trips by gear = last four numbers (pots/traps, diving, hook&line, other)
rows = []
for l in block(wp10, r'Table 5\. Commercial', 32):
    m = re.match(r'\s+((?:19|20)\d\d)\s+(.*)$', l)
    if m:
        v = [num(x) for x in re.findall(r'[\d,]+', m[2])]
        rows.append([int(m[1])] + v[-4:])
w('stt_trips_by_gear_2000_2019.csv', ['year', 'pots_traps_trips', 'diving_trips', 'hook_line_trips', 'other_trips'], rows,
  'SEDAR80-WP-10 Table 5 (all-species trips)')
# RD17 Table 21: reported and expanded STT/STJ (first number after the year in each half)
rd = txt('s80_rd17_expansion.txt')
i = next(k for k, l in enumerate(rd) if 'Table 21.' in l); rows = []
for l in rd[i:i + 40]:
    v = re.findall(r'[\d,]+', l)
    if len(v) == 8 and v[0] == v[4] and re.match(r'(19|20)\d\d', v[0]):
        rows.append([int(v[0]), num(v[1]), num(v[5])])
w('stt_reported_expanded_1974_2002.csv', ['year', 'reported_lb', 'expanded_lb'], rows, 'SEDAR80-RD17 (SEDAR4-DW-08) Table 21, STT/STJ')
# QT SAR Table 4: NCRMP RVC index
sar = txt('stt_qtf_sar_2024.txt')
i = next(k for k, l in enumerate(sar) if l.strip().startswith('Table 4.')); rows = []
for l in sar[i:i + 45]:
    m = re.match(r'\s+((?:19|20)\d\d)\s+([\d.]+)\s+([\d.]+)\s*$', l)
    if m: rows.append([int(m[1]), float(m[2]), float(m[3])])
w('stt_qt_rvc_index_2002_2019.csv', ['year', 'index', 'se_log'], rows, 'St. Thomas and St. John Queen Triggerfish SAR (SEFSC 2024) Table 4')
# SEDAR91-DW-08 Tables 3-4: spiny lobster
lb = txt('s91_dw08_lobster_landings_stt.txt')
t3 = {}
for l in block(lb, r'Table 3: Commercial landings', 70):
    m = re.match(r'\s*((?:19|20)\d\d)\s+([\d,]+)\s+([\d,]+)\s*$', l)
    if m: t3[int(m[1])] = (num(m[2]), num(m[3]))
t4 = {}
for l in block(lb, r'Table 4: Commercial landings', 70):
    m = re.match(r'\s*((?:19|20)\d\d)\s+([\d,]+)\s+([\d,]+)\s+([\d,*]+)\s+([\d,*]+)\s*$', l)
    if m: t4[int(m[1])] = (num(m[2]), num(m[4]))
rows = [[y, t3[y][0], t3[y][1], t4.get(y, (None, None))[0], t4.get(y, (None, None))[1]] for y in sorted(t3)]
w('stt_lobster_landings_1975_2023.csv', ['year', 'total_lb', 'trips', 'traps_lb', 'diving_lb'], rows,
  'SEDAR91-DW-08 Tables 3-4 (St. Thomas and St. John; blank = confidential)')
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
for t in tables('acl_sttstj_fmp.html'):
    hdr = t[0]; yrs = [int(re.match(r'(\d{4})', h)[1]) for h in hdr if re.match(r'\d{4}', h)]
    for r in t[1:]:
        name = re.sub(r'\s*\d\s*,?$', '', r[0].replace('\u2009', ' ')).strip(); vals = r[-len(yrs):]
        for y, v in zip(yrs, vals): rows.append([y, name, num(v), 'preliminary' if y == 2024 else ''])
s = open(os.path.join(pdf, 'acl_hist_reef.html'), errors='ignore').read()
k = s.index('Annual Catch Limits for St. Thomas and St. John Reef Fish Management Units</h')
hist = tables('acl_hist_reef.html')[s[:k].count('<table')]   # first table after the STT/STJ heading
yrs = [int(h) for h in hist[0][2:]]
for r in hist[1:]:
    for y, v in zip(yrs, r[2:]): rows.append([y, 'OLD:' + r[0], num(v), ''])
w('stt_acl_landings_2012_2024.csv', ['year', 'complex', 'landings_lb', 'note'], rows,
  'NOAA Fisheries ACL monitoring (St. Thomas and St. John FMP 2020-2024; historical Reef Fish FMP STT/STJ table 2012-2019)')
