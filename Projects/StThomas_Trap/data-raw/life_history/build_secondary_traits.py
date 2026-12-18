"""Build the secondary life-history trait database for the St. Thomas case study.

Inputs (data-raw/life_history/sources/):
  stevens2019_table5.csv     Stevens et al. 2019, Fish and Fisheries 20:1196-1217, Table 5,
                             parsed from the paper by parse_stevens2019_table5.py. Lengths mm FL
                             unless the *_lt column says a (TL), b (SL) or c (converted to FL by
                             the authors' Table 7). W = alpha * L^beta with W in kg and L in mm.
  caribbean_primary_lh.csv   Values transcribed from U.S. Caribbean primary sources
                             (SEDAR data-workshop papers, peer-reviewed age/growth studies).
  ../fishbase/ncrmp_species_map.csv  species -> model group map used by the model.

Outputs (data-raw/life_history/):
  secondary_trait_database.csv  long format, one row per species x parameter x source, with
                                derived values (method column says how) appended.
  secondary_traits_by_species.csv  one preferred value per species x parameter.
  secondary_traits_by_group.csv    median across the species of each model group.

Preference order for a species value: U.S. Caribbean primary source > Stevens et al. 2019.
Derived values (method != "reported"):
  M_tmax   = 4.899 * tmax^-0.916                 Then et al. 2015 (ICES JMS 72:82-92)
  M_growth = 4.118 * K^0.73 * Linf_cm^-0.33      Then et al. 2015 growth-based estimator
  Lm_Linf  = Lm50 / Linf (same length type only)
M_growth is not computed for lobster or conch (the estimator was fitted to fishes).
Nothing here is an expert-judgement value; species without a value are left blank.

Run:  python -I build_secondary_traits.py   (from this directory)
"""
import csv, os, statistics as st

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(HERE, "sources")

STEVENS_DOI = "https://doi.org/10.1111/faf.12405"
STEVENS = "Stevens et al. 2019 Fish Fish 20:1196-1217 Table 5"
LT = {"": "FL", "a": "TL", "b": "SL", "c": "FL (converted)"}

# Stevens common name (within family) -> scientific name
SCI = {
 ("Groupers","Atlantic Creolefish"):"Paranthias furcifer", ("Groupers","Black"):"Mycteroperca bonaci",
 ("Groupers","Coney"):"Cephalopholis fulva", ("Groupers","Gag"):"Mycteroperca microlepis",
 ("Groupers","Goliath"):"Epinephelus itajara", ("Groupers","Graysby"):"Cephalopholis cruentata",
 ("Groupers","Misty"):"Hyporthodus mystacinus", ("Groupers","Mutton Hamlet"):"Alphestes afer",
 ("Groupers","Nassau"):"Epinephelus striatus", ("Groupers","Red"):"Epinephelus morio",
 ("Groupers","Red Hind"):"Epinephelus guttatus", ("Groupers","Rock Hind"):"Epinephelus adscensionis",
 ("Groupers","Scamp"):"Mycteroperca phenax", ("Groupers","Snowy"):"Hyporthodus niveatus",
 ("Groupers","Speckled Hind"):"Epinephelus drummondhayi", ("Groupers","Tiger"):"Mycteroperca tigris",
 ("Groupers","Warsaw"):"Hyporthodus nigritus", ("Groupers","Yellowedge"):"Hyporthodus flavolimbatus",
 ("Groupers","Yellowfin"):"Mycteroperca venenosa", ("Groupers","Yellowmouth"):"Mycteroperca interstitialis",
 ("Snappers","Black"):"Apsilus dentatus", ("Snappers","Blackfin"):"Lutjanus buccanella",
 ("Snappers","Cardinal"):"Pristipomoides macrophthalmus", ("Snappers","Cubera"):"Lutjanus cyanopterus",
 ("Snappers","Dog"):"Lutjanus jocu", ("Snappers","Grey"):"Lutjanus griseus", ("Snappers","Lane"):"Lutjanus synagris",
 ("Snappers","Mahogany"):"Lutjanus mahogoni", ("Snappers","Mutton"):"Lutjanus analis",
 ("Snappers","Queen"):"Etelis oculatus", ("Snappers","Red"):"Lutjanus campechanus",
 ("Snappers","Schoolmaster"):"Lutjanus apodus", ("Snappers","Silk"):"Lutjanus vivanus",
 ("Snappers","Vermilion"):"Rhomboplites aurorubens", ("Snappers","Wenchman"):"Pristipomoides aquilonaris",
 ("Snappers","Yellowtail"):"Ocyurus chrysurus",
 ("Grunts","Barred"):"Conodon nobilis", ("Grunts","Black Margate"):"Anisotremus surinamensis",
 ("Grunts","Bluestriped"):"Haemulon sciurus", ("Grunts","Burro"):"Pomadasys crocro",
 ("Grunts","Caesar"):"Haemulon carbonarium", ("Grunts","Cottonwick"):"Haemulon melanurum",
 ("Grunts","French"):"Haemulon flavolineatum", ("Grunts","Margate"):"Haemulon album",
 ("Grunts","Pigfish"):"Orthopristis chrysoptera", ("Grunts","Porkfish"):"Anisotremus virginicus",
 ("Grunts","Sailor's Choice"):"Haemulon parra", ("Grunts","Tomtate"):"Haemulon aurolineatum",
 ("Grunts","White"):"Haemulon plumierii",
 ("Porgies","Grass"):"Calamus arctifrons", ("Porgies","Jolthead"):"Calamus bajonado",
 ("Porgies","Knobbed"):"Calamus nodosus", ("Porgies","Littlehead"):"Calamus proridens",
 ("Porgies","Pluma"):"Calamus pennatula", ("Porgies","Red"):"Pagrus pagrus",
 ("Porgies","Saucereye"):"Calamus calamus", ("Porgies","Sheepshead"):"Archosargus probatocephalus",
 ("Porgies","Sheepshead Porgy"):"Calamus penna", ("Porgies","Whitebone"):"Calamus leucosteus",
 ("Triggerfishes","Grey Triggerfish"):"Balistes capriscus", ("Triggerfishes","Ocean Triggerfish"):"Canthidermis sufflamen",
 ("Triggerfishes","Queen Triggerfish"):"Balistes vetula",
 ("Wrasses and Parrotfishes","Hogfish"):"Lachnolaimus maximus", ("Wrasses and Parrotfishes","Princess"):"Scarus taeniopterus",
 ("Wrasses and Parrotfishes","Queen"):"Scarus vetula", ("Wrasses and Parrotfishes","Redband"):"Sparisoma aurofrenatum",
 ("Wrasses and Parrotfishes","Redtail"):"Sparisoma chrysopterum", ("Wrasses and Parrotfishes","Spanish Hogfish"):"Bodianus rufus",
 ("Wrasses and Parrotfishes","Stoplight"):"Sparisoma viride", ("Wrasses and Parrotfishes","Yellowtail"):"Sparisoma rubripinne",
 ("Barracudas","Great Barracuda"):"Sphyraena barracuda",
 ("Surgeonfishes","Blue Tang"):"Acanthurus coeruleus", ("Surgeonfishes","Doctorfish"):"Acanthurus chirurgus",
 ("Surgeonfishes","Ocean Surgeonfish"):"Acanthurus tractus",
 ("Squirrelfishes","Longspine Squirrelfish"):"Holocentrus rufus", ("Squirrelfishes","Squirrelfish"):"Holocentrus adscensionis",
 ("Goatfishes","Spotted Goatfish"):"Pseudupeneus maculatus", ("Goatfishes","Yellow Goatfish"):"Mulloidichthys martinicus",
 ("Boxfishes","Honeycomb Cowfish"):"Acanthostracion polygonius", ("Boxfishes","Scrawled Cowfish"):"Acanthostracion quadricornis",
 ("Boxfishes","Smooth Trunkfish"):"Lactophrys triqueter", ("Boxfishes","Spotted Trunkfish"):"Lactophrys bicaudalis",
 ("Boxfishes","Trunkfish"):"Lactophrys trigonus", ("Bigeyes","Bigeye"):"Priacanthus arenatus",
}

# Model groups for species not in the NCRMP species map (St. Croix species only; Gulf/South
# Atlantic species such as gag, red grouper or red snapper are left unmapped).
EXTRA_GROUP = {
 "Ocyurus chrysurus":"yellowtail_snapper", "Lachnolaimus maximus":"wrasses_hogfish",
 "Bodianus rufus":"wrasses_hogfish", "Epinephelus striatus":"groupers_shallow",
 "Pristipomoides macrophthalmus":"snappers_deep", "Haemulon melanurum":"grunts",
 "Acanthostracion polygonius":"boxfishes", "Sphyraena barracuda":"other_reef_predators",
 "Priacanthus arenatus":"other_invertivore_fishes", "Paranthias furcifer":"small_reef_fish",
 "Panulirus argus":"spiny_lobster", "Aliger gigas":"queen_conch", "Balistes vetula":"queen_triggerfish",
}

NOT_FISH = {"Panulirus argus", "Aliger gigas"}

STEVENS_PARAMS = [  # column, parameter, units
 ("a_lambda","tmax","yr"), ("L_lambda","L_at_tmax","mm"), ("Linf","Linf","mm"), ("K","K","yr-1"),
 ("a0","t0","yr"), ("alpha","lw_a","kg, L in mm"), ("beta","lw_b",""), ("Lm","Lm50","mm"), ("am","Am50","yr")]
LENGTHS = {"L_at_tmax","Linf","Lm50"}


def num(x):
    try:
        return float(str(x).replace("−", "-"))
    except ValueError:
        return None


def main():
    gmap = {}
    with open(os.path.join(HERE, "..", "fishbase", "ncrmp_species_map.csv"), newline="") as f:
        for r in csv.DictReader(f):
            gmap[r["species"]] = r["group"]
    gmap.update({k: v for k, v in EXTRA_GROUP.items() if k not in gmap})

    rows = []
    with open(os.path.join(SRC, "stevens2019_table5.csv"), newline="") as f:
        for r in csv.DictReader(f):
            sci = SCI[(r["family"], r["species"])]
            for col, par, unit in STEVENS_PARAMS:
                v = num(r[col])
                if v is None:
                    continue
                lt = LT.get(r[col + "_lt"], r[col + "_lt"]) if par in LENGTHS else ""
                rows.append(dict(species=sci, common_name=f"{r['species']} ({r['family']})", parameter=par,
                                 value=v, units=unit, length_type=lt, sex="combined",
                                 region="U.S. Southeast, Gulf and Caribbean compilation",
                                 source=STEVENS, link=STEVENS_DOI, reliability=f"Stevens LH score {r['LH']}",
                                 method="reported", notes=""))
    with open(os.path.join(SRC, "caribbean_primary_lh.csv"), newline="") as f:
        for r in csv.DictReader(f):
            rows.append(dict(species=r["species"], common_name="", parameter=r["parameter"], value=num(r["value"]),
                             units=r["units"], length_type=r["length_type"], sex=r["sex"], region=r["region"],
                             source=r["source"], link=r["link"], reliability=r["reliability"],
                             method="reported", notes=r["notes"]))

    # preferred value per species x parameter: Caribbean primary over Stevens; combined/female sex
    def rank(r):
        carib = 0 if r["source"] != STEVENS else 1
        return (carib, 0 if r["sex"] in ("combined", "female") else 1)
    best = {}
    for r in sorted(rows, key=rank):
        best.setdefault((r["species"], r["parameter"]), r)

    # derived values
    derived = []
    for sp in sorted({k[0] for k in best}):
        g = lambda p: best.get((sp, p))
        t, li, k, lm = g("tmax"), g("Linf"), g("K"), g("Lm50")
        base = dict(species=sp, common_name="", sex="combined", region="", link="", reliability="derived", notes="")
        if t:
            derived.append({**base, "parameter": "M_tmax", "value": round(4.899 * t["value"] ** -0.916, 4),
                            "units": "yr-1", "length_type": "", "source": f"derived from tmax ({t['source']})",
                            "method": "Then et al. 2015: M = 4.899 tmax^-0.916"})
        if li and k and li["units"] == "mm" and sp not in NOT_FISH:  # Then et al. fitted to fishes
            derived.append({**base, "parameter": "M_growth",
                            "value": round(4.118 * k["value"] ** 0.73 * (li["value"] / 10) ** -0.33, 4),
                            "units": "yr-1", "length_type": "", "source": f"derived from K and Linf ({li['source']})",
                            "method": "Then et al. 2015: M = 4.118 K^0.73 Linf(cm)^-0.33"})
        if li and lm and li["length_type"].split(" ")[0] == lm["length_type"].split(" ")[0]:
            derived.append({**base, "parameter": "Lm_Linf", "value": round(lm["value"] / li["value"], 4),
                            "units": "ratio", "length_type": li["length_type"],
                            "source": f"Lm50 ({lm['source']}); Linf ({li['source']})",
                            "method": "ratio of reported Lm50 to Linf, same length type"})
    for r in derived:
        best[(r["species"], r["parameter"])] = r
    rows += derived

    fields = ["model_group", "species", "common_name", "parameter", "value", "units", "length_type", "sex",
              "region", "source", "link", "reliability", "method", "notes"]
    for r in rows:
        r["model_group"] = gmap.get(r["species"], "")
    rows.sort(key=lambda r: (r["model_group"] or "~", r["species"], r["parameter"], r["source"]))
    with open(os.path.join(HERE, "secondary_trait_database.csv"), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields); w.writeheader(); w.writerows(rows)

    sp_rows = sorted(best.values(), key=lambda r: (gmap.get(r["species"], "~"), r["species"], r["parameter"]))
    with open(os.path.join(HERE, "secondary_traits_by_species.csv"), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields); w.writeheader()
        for r in sp_rows:
            r["model_group"] = gmap.get(r["species"], ""); w.writerow(r)

    # group medians (unweighted across species with a value)
    params = ["tmax", "Linf", "K", "Lm50", "Am50", "Lm_Linf", "M", "M_tmax", "M_growth"]
    out = []
    for grp in sorted({v for v in gmap.values()}):
        for p in params:
            vals = [(r["species"], r["value"]) for (s, q), r in best.items() if q == p and gmap.get(s) == grp]
            if not vals:
                continue
            out.append(dict(model_group=grp, parameter=p, median=round(st.median(v for _, v in vals), 4),
                            min=min(v for _, v in vals), max=max(v for _, v in vals), n_species=len(vals),
                            species="; ".join(s for s, _ in vals)))
    with open(os.path.join(HERE, "secondary_traits_by_group.csv"), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=["model_group", "parameter", "median", "min", "max", "n_species", "species"])
        w.writeheader(); w.writerows(out)
    print(f"{len(rows)} records, {len(best)} species-parameter values, {len(out)} group summaries")


if __name__ == "__main__":
    main()
