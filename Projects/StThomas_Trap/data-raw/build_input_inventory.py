"""Inventory of model inputs: which values are available from public sources (kept in data/)
and which must still be gathered (blank in data/, assumed in data_assumed/).

Reads data/ (public, documented values only), data_assumed/ (complete set) and
data_assumed/assumption_register.csv; writes data/input_inventory.xlsx with sheets
  README      how to read the workbook
  Summary     counts by file: available vs to gather (default run / optional processes)
  Inventory   one row per input item (file x item x field; time series grouped by year)
  To gather   the rows of Inventory that are still missing
Run after build_data_split.R (it rewrites data/):
  python3 -I Projects/StThomas_Trap/data-raw/build_input_inventory.py   (repository root)
"""
import csv, os, re
from collections import OrderedDict
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment
from openpyxl.utils import get_column_letter

proj = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..')
D, A = os.path.join(proj, 'data'), os.path.join(proj, 'data_assumed')

def rd(path):
    if not os.path.exists(path): return []
    with open(path, newline='') as f: return list(csv.DictReader(f))

blank = lambda v: v is None or str(v).strip() in ('', 'NA')
reg = rd(os.path.join(A, 'assumption_register.csv'))
basis = {}
for r in reg: basis.setdefault((r['file'], r['column']), []).append((r['row'], r['basis']))

def need_for(file, item, field):
    # bases recorded for this file/column whose register row matches the item (all key parts present)
    cand = basis.get((file, field), [])
    parts = set(p.strip() for p in item.split('|')) if item else set()
    hit = [b for row, b in cand if parts and (parts <= set(p.strip() for p in row.split('|')) or
                                             set(p.strip() for p in row.split('|')) <= parts)]
    return '; '.join(OrderedDict.fromkeys(hit or [b for _, b in cand]))

# Fields used only by optional processes (all process_* switches are FALSE by default)
optional = {
    'groups.csv': {'allee_threshold', 'allee_threshold_cv', 'open_recruitment', 'open_recruitment_cv', 'nursery_dependence',
                   'refuge_dependence', 'immigration_t', 'process_sd'},
    'habitats.csv': {'quality_ref', 'init_quality', 'p1_quality_elasticity'},
    'env_response.csv': None, 'disturbances.csv': None,
    'settings.csv': {'coral_growth', 'coral_max_cover', 'bleach_mort_per_dhw', 'bleach_mort_cv', 'coral_growth_cv',
                     'ghost_efficiency', 'ghost_efficiency_cv', 'ghost_half_life', 'herbivory_elasticity',
                     'herbivory_elasticity_cv', 'disturbance_loss_cv'},
}
def is_optional(file, field):
    o = optional.get(file, set())
    return o is None or field in o

text_cols = {'data_status', 'reference', 'notes', 'source', 'units', 'basis', 'description', 'effort_units', 'npp_unit',
             'quality_model', 'quality_covariate', 'npp_covariate', 'recruit_covariate', 'nursery_habitat', 'fmp_complex',
             'guild', 'group_type', 'include', 'harvest_allowed', 'trap_relevant', 'data_tier', 'partition_method',
             'type', 'role', 'fishery_dependent', 'use_in_sir', 'lambda', 'target', 'landings_conversion_from'}
source_cols = ('reference', 'source', 'notes', 'data_status')

def src_of(row):
    parts = [row.get(c, '') for c in source_cols if not blank(row.get(c))]
    s = ' | '.join(OrderedDict.fromkeys(parts))
    return s[:400]

def years_str(ys):
    ys = sorted(set(int(float(y)) for y in ys))
    if not ys: return ''
    out, a, b = [], ys[0], ys[0]
    for y in ys[1:]:
        if y == b + 1: b = y
        else: out.append(f'{a}-{b}' if a != b else f'{a}'); a = b = y
    out.append(f'{a}-{b}' if a != b else f'{a}')
    return ', '.join(out)

rows = []   # file, item, field, years_available, years_to_gather, status, use, source, to_gather
def add(file, item, field, avail_years, gap_years, src, ts):
    use = 'Optional process (off by default)' if is_optional(file, field) else 'Default run'
    need = need_for(file, item, field)
    if ts:
        status = 'Available' if not gap_years else ('Partly available' if avail_years else 'Must still be gathered')
        rows.append([file, item, field, years_str(avail_years), years_str(gap_years), status, use, src, need if gap_years else ''])
    else:
        status = 'Available' if avail_years else 'Must still be gathered'
        rows.append([file, item, field, '', '', status, use, src, '' if avail_years else need])

# ---- keyed (non time-series) files ----
keyed = {'groups.csv': ['group'], 'habitats.csv': ['habitat'], 'habitat_preference.csv': ['group'], 'diet.csv': ['group'],
         'env_response.csv': ['group', 'variable'], 'benchmarks.csv': ['group', 'metric', 'year'], 'settings.csv': ['key'],
         'life_history_draws.csv': None}
run_control = {'hist_start', 'hist_end', 'proj_end', 'ref_years', 'substeps', 'n_draws', 'seed', 'cores', 'sir_resample',
               'sir_adaptive_rounds', 'project_name', 'use_acquired', 'use_acquired_disturbances', 'holdout_from_year',
               'gear_alloc_method', 'q_years', 'dhw_variable', 'ghost_gears', 'herbivore_groups', 'sir_feasibility_groups',
               'fishing_feedback', 'sir_catch_feasibility', 'psis', 'rec_condition', 'effort_response',
               'domain_lon_min', 'domain_lon_max', 'domain_lat_min', 'domain_lat_max'}
for f, key in keyed.items():
    da, dd = rd(os.path.join(A, f)), rd(os.path.join(D, f))
    if not da: continue
    if f == 'life_history_draws.csv':
        groups = OrderedDict((r['group'], 1) for r in da)
        for g in groups:
            for c in [c for c in da[0] if c != 'group']:
                add(f, g, c, [], [1], 'Per-recruit draws (data-raw/build_life_history_priors.R)', False)
                rows[-1][8] = need_for(f, 'all', 'all')
        continue
    for ra, rdd in zip(da, dd if dd else [{}] * len(da)):
        item = ' | '.join(ra[k] for k in key)
        if f == 'settings.csv':
            if ra['key'] in run_control or ra['key'].startswith('process_'): continue
            if blank(ra['value']): continue
            add(f, item, 'value', [] if blank(rdd.get('value')) else [1], [1], ra.get('notes', ''), False)
            if is_optional(f, ra['key']): rows[-1][6] = 'Optional process (off by default)'
            continue
        for c, v in ra.items():
            if c in key or c in text_cols or blank(v): continue
            add(f, item, c, [] if blank(rdd.get(c)) else [1], [1], src_of(ra), False)

# ---- time series files (grouped by series; years listed) ----
series = {'landings.csv': (['group', 'gear'], 'landings_lb'), 'effort.csv': (['gear'], 'effort'),
          'indices.csv': (['index'], 'value'), 'env_covariates.csv': (['variable'], 'value')}
for f, (key, field) in series.items():
    da, dd = rd(os.path.join(A, f)), rd(os.path.join(D, f))
    grp = OrderedDict()
    for ra, rdd in zip(da, dd):
        k = ' | '.join(ra[x] for x in key)
        g = grp.setdefault(k, {'a': [], 'g': [], 'src': OrderedDict(), 'cv_gap': []})
        (g['g'] if blank(rdd.get(field)) else g['a']).append(ra['year'])
        g['src'][src_of(ra)] = 1
        if 'cv' in ra and blank(rdd.get('cv')) and not blank(ra.get('cv')): g['cv_gap'].append(ra['year'])
    for k, g in grp.items():
        src = ' || '.join(list(g['src'])[:3])
        add(f, k, field, g['a'], g['g'], src, True)
        if g['cv_gap']:
            add(f, k, 'cv', [y for y in g['a'] + g['g'] if y not in g['cv_gap']], g['cv_gap'], src, True)
        if f == 'indices.csv':
            r0 = next(r for r in da if r['index'] == k)
            if not blank(r0.get('q_prior')): add(f, k, 'q_prior', [], [1], src, False)

# ---- API-acquired data (public data products) ----
for r in rd(os.path.join(D, 'acquired', 'acquisition_log.csv')):
    if r['status'] == 'ok':
        rows.append(['acquired/', r['target'], 'API acquisition (' + r['method'] + ')', '', '', 'Available', 'Default run',
                     'Public data product via API: ' + r['args'], ''])

# ---- workbook ----
wb = openpyxl.Workbook()
hdr_font, hdr_fill = Font(bold=True, color='FFFFFF'), PatternFill('solid', fgColor='1F4E78')
fills = {'Available': 'E2EFDA', 'Partly available': 'FFF2CC', 'Must still be gathered': 'FCE4D6'}
def sheet(ws, header, data, widths):
    ws.append(header)
    for c in ws[1]: c.font, c.fill = hdr_font, hdr_fill
    for r in data: ws.append(r)
    for i, w in enumerate(widths, 1): ws.column_dimensions[get_column_letter(i)].width = w
    for row in ws.iter_rows(min_row=2):
        for c in row: c.alignment = Alignment(wrap_text=True, vertical='top')
    ws.freeze_panes = 'A2'; ws.auto_filter.ref = ws.dimensions

ws = wb.active; ws.title = 'README'
for line in [
    'St. Thomas trap fishery (St. Thomas/St. John district): model input inventory',
    '',
    'data/ holds only values from public, documented sources (assessments, surveys, publications, NOAA data products).',
    'data_assumed/ holds the complete, runnable set; every value that is not in data/ is assumed there and listed in',
    'data_assumed/assumption_register.csv. The model is run with data_assumed/.',
    '',
    'Status: Available = in data/ with its source; Partly available = some years documented, others reconstructed;',
    'Must still be gathered = blank in data/ (the assumed value in data_assumed/ stands in for it).',
    'Use: Default run = needed by the default model; Optional process = needed only if that process_* switch is turned on.',
    'Time series rows list the documented years and the years still to gather.',
    'Sheets: Summary (counts by file), Inventory (all inputs), To gather (inputs still missing).',
]: ws.append([line])
ws.column_dimensions['A'].width = 120; ws['A1'].font = Font(bold=True, size=13)

summ = OrderedDict()
for r in rows:
    s = summ.setdefault(r[0], [0, 0, 0, 0])
    if r[5] == 'Available': s[0] += 1
    elif r[5] == 'Partly available': s[1] += 1
    elif r[6] == 'Default run': s[2] += 1
    else: s[3] += 1
sheet(wb.create_sheet('Summary'), ['File', 'Available', 'Partly available', 'To gather: default run', 'To gather: optional process only'],
      [[k] + v for k, v in summ.items()], [28, 12, 16, 22, 30])
hdr = ['File', 'Item', 'Field', 'Years available', 'Years to gather', 'Status', 'Use', 'Source (as documented in the input file)',
       'What must be gathered (basis of the assumed value)']
wid = [20, 34, 22, 22, 22, 20, 22, 70, 70]
inv = wb.create_sheet('Inventory'); sheet(inv, hdr, rows, wid)
for row in inv.iter_rows(min_row=2):
    row[5].fill = PatternFill('solid', fgColor=fills.get(row[5].value, 'FFFFFF'))
sheet(wb.create_sheet('To gather'), hdr, [r for r in rows if r[5] != 'Available'], wid)
out = os.path.join(D, 'input_inventory.xlsx'); wb.save(out)
print(out, len(rows), 'items;', sum(r[5] != 'Available' for r in rows), 'still to gather')
