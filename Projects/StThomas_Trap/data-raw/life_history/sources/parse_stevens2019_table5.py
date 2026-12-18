import re, sys, csv
lines = open(sys.argv[1], encoding="utf-8").read().split("\n")
# Table 5 spans from 'TA B L E 5 Life history' to the Note line
start = next(i for i,l in enumerate(lines) if l.startswith("TA B L E 5 Life history"))
end = next(i for i,l in enumerate(lines) if l.startswith("Note: Exceptions for length type"))
fams = {"Groupers","Snappers","Grunts","Porgies","Triggerfishes","Wrasses and Parrotfishes","Barracudas","Surgeonfishes","Squirrelfishes","Goatfishes","Boxfishes","Bigeyes"}
cols = ["LH","a_lambda","L_lambda","Linf","K","a0","alpha","beta","Lm","am"]
num = r"(?:−|-)?[0-9][0-9,]*(?:\.[0-9]+)?(?:E(?:−|-)[0-9]+)?|–|−"
tok = re.compile(r"(%s)\s?([abc])?(?=\s|$)" % num)
rows = []; fam = None; pend_sup = None; pend_name = None
for l in lines[start:end]:
    s = l.strip()
    if not s or s.startswith("TA B L E") or s.startswith("Species") or "Length‐Age" in s or "mm fork length" in s or "(Continues)" in s or "STEVENS et al" in s or s.startswith("1208") : continue
    if s in fams: fam = s; continue
    if re.fullmatch(r"[abc](\s+[abc])*", s):  # superscript-only line
        pend_sup = [(m.start(), m.group()) for m in re.finditer(r"[abc]", l)]; continue
    m = re.match(r"^\s*([A-Z][A-Za-z' ]+?)\s{2,}(\d)\s+(.*)$", l)
    if not m:
        # continuation of a species name (e.g. 'Squirrelfish', 'Cowfish')
        if rows and re.fullmatch(r"[A-Za-z]+", s): rows[-1]["species"] += " " + s
        continue
    name, lh, rest = m.group(1).strip(), m.group(2), m.group(3)
    restoff = l.index(rest, m.start(3))
    vals = []
    for t in tok.finditer(rest):
        vals.append([t.group(1), t.group(2) or "", restoff + t.start(), restoff + t.end()])
    if len(vals) != 9:
        print("WARN", name, len(vals), [v[0] for v in vals], file=sys.stderr)
    if pend_sup:
        for pos, letter in pend_sup:
            j = min(range(len(vals)), key=lambda k: min(abs(pos - vals[k][2]), abs(pos - vals[k][3])))
            if not vals[j][1]: vals[j][1] = letter
        pend_sup = None
    r = {"family": fam, "species": name, "LH": lh}
    for c, v in zip(cols[1:], vals):
        x = v[0].replace(",", "").replace("−", "-")
        r[c] = "" if x in ("–", "-") else x
        r[c + "_lt"] = v[1]
    rows.append(r)
w = csv.DictWriter(sys.stdout, fieldnames=["family","species","LH"] + [c for k in cols[1:] for c in (k, k + "_lt")])
w.writeheader(); [w.writerow(r) for r in rows]
