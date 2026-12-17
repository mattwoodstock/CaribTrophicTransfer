# Case Study: The St. Thomas Trap Fishery

> **Read this first.** This case study runs the full CaribTTM workflow on public data for the St. Thomas trap fishery, USVI. The spatial unit is the **St. Thomas/St. John (STT/STJ) management district**, because commercial landings, the SEDAR assessments, the NCRMP surveys and the Fishery Management Plan all report St. Thomas and St. John together. The inputs are:
> * published landings and effort by gear;
> * the STT/STJ reporting expansion factor;
> * NCRMP reef-fish and benthic surveys of St. Thomas/St. John;
> * the SEDAR 91 STT/STJ spiny lobster MSY proxy.
>
> The run uses the complete input set in `Projects/StThomas_Trap/data_assumed/`. `Projects/StThomas_Trap/data/` holds only the publicly available values, and `data/input_inventory.xlsx` lists every input as available, partly available or still to be gathered. The remaining assumptions are flagged in every input row and listed in Section 6. **The numbers are not management advice.**

## 1. Why St. Thomas and why traps

* **A district on a shared platform.** St. Thomas and St. John sit at the eastern end of the Puerto Rico–Virgin Islands platform. Under the island-based Fishery Management Plans (effective 2022) they form one management unit (St. Thomas and St. John FMP). The model domain is the district shelf, including the Hind Bank Marine Conservation District, Grammanik Bank, the VI Coral Reef National Monument, the VI National Park and the St. Thomas East End Reserves.
* **A trap-dependent, multispecies fishery.** Fish and lobster traps take most of the reported landings. They catch spiny lobster, queen triggerfish, parrotfishes, surgeonfishes, grunts, snappers, groupers, angelfishes, hogfish, porgies, squirrelfishes and boxfishes at once. Single-species ACLs are hard to apply to such a gear; gear-level effort controls informed by multispecies caps (SEDAR103-DW-20) fit it better.
* **Surveys and an assessment provide anchors.** NCRMP reef-fish surveys (2013–2021) give absolute biomass for 12 trap groups. SEDAR 91 gives an equilibrium MSY proxy for spiny lobster. The STT/STJ queen triggerfish assessment gives a standardized survey trend; its projected OFLs are not at equilibrium and are used for comparison only. The energy budget constrains everything else.

## 2. Domain and data

| Component | St. Thomas/St. John configuration | Source / status |
|---|---|---|
| Domain | 65.10–64.62° W, 18.15–18.45° N | settings; includes some BVI waters east of 64.70° W |
| Period | history 1983–2024 (landings-driven), projection 2025–2045 (effort-driven); reference years 2022–2024 | user choice |
| Benthic habitat areas | coral reef 29.1 km², colonized pavement 34.6, seagrass 24.3, macroalgae 63.7, sand/mud 12.4, mangrove 0.8, deeper shelf (30–100 m) 788 | **API**: NOAA NCCOS USVI 2002 benthic habitat map (ArcGIS REST); deeper shelf from ETOPO 2022 |
| Benthic NPP | habitat-specific Caribbean net production (Input Dictionary); deeper shelf light-limited ≈260 t C km⁻² yr⁻¹ | literature synthesis; **API** deeper-shelf value from ETOPO depth × OC-CCI Kd490 × PAR |
| Pelagic area and NPP | 1,500 km² (placeholder); ≈122 g C m⁻² yr⁻¹ (CV 0.18); annual index 1998–2024 | **API** PFEG MODIS/VIIRS NPP ensemble and computed VGPM index |
| SST, DHW | annual mean SST 1983–2024; annual max DHW 1985–2024 | **API**: NOAA Coral Reef Watch / Pathfinder |
| Climate projections | SSP2-4.5 and SSP5-8.5 SST and NPP index, 2025–2045 | **API**: CMIP6 CESM2 + ACCESS-ESM1-5, delta method |
| Coral cover | NCRMP STT/STJ stratified cover 0.070 (2017), 0.062 (2019), 0.048 (2021); approximate before | NCRMP benthic surveys |
| Hurricanes | HURDAT2 storms 1983–2024 (Irma 2017 = 1.00, Hugo 1989 = 0.63, Marilyn 1995 = 0.59, Maria 2017 = 0.59, …), intensity CV 0.3 | **API**: NHC HURDAT2; loss magnitudes are placeholders |
| Functional groups | 19 FMP groups + 10 non-fishery competitor groups. Queen conch and Parrotfish 1 are not harvested (prohibited in federal waters). Biomass and P/B priors from Opitz (1996) × mass-balance factor, combined with FishBase M, L∞ and trophic level | **derived** |
| Fishery focus | trap-relevant groups (≥ 25% of landings from traps) + assessed stocks are SIR-calibrated (`sir_feasibility_groups = trap`); yellowtail, deepwater snappers, jacks and pelagics are carried in the food web but not calibrated | settings |
| Landings | lobster by gear 1975–2023 (SEDAR91-DW-08) + 2024 (ACL monitoring); queen triggerfish by gear 2000–2019 (SEDAR80-WP-10) + 2020–2024 (ACL monitoring); every FMP unit 2012–2024 (NOAA ACL monitoring); all-species totals 2000–2019 (WP-10) and 1983–1999 (RD17 scaled); landings CV 0.2 | **published**. Composition before 2012 = 2012–2016 shares (assumption); gear split of other reef fish = expert shares carried over from the St. Croix configuration (assumption) |
| Effort | trips by gear 2000–2019 (SEDAR80-WP-10 Table 5); other years from landings per trip; CV 0.1 | published / derived |
| Expansion factor | 1.49 ± 32% | **published**: STT/STJ 1983–2002 (SEDAR80-RD17 Table 21) |
| Survey biomass | NCRMP stratified biomass for 12 groups, 2013–2019 (anchors) and 2021 (held out); detectability prior = habitat-use share on the survey frame, CV 0.5 | **published**: NCRMP STTSTJ (NCEI) |
| Trend and validation indices | QT standardized NCRMP index 2002–2019 (`role = trend`); QT nominal CPUE 2000–2019 and lobster CPUE 1990–2023 (`role = validate`: held out) | published |
| Benchmarks | MSY proxy: lobster 129,918 lb whole weight (SEDAR 91 STT/STJ, 58.93 t), CV 0.25. QT OFLs, ABC and ACLs for comparison only | published |
| No-take areas | reef 7.3%, pavement 4.3% (NCRMP frame: VI Coral Reef NM; STEER share 0.3 assumed); deeper shelf 5.2% (Hind Bank MCD 41 km²) | derived / assumption |

### Why surveys anchor the partition

Treating 12 NCRMP biomass series as likelihood terms leaves an effective sample size of 1–2, because almost no prior draw matches all surveys at once. Each surveyed group's energy partition is therefore solved inside every draw so that the model matches the survey biomass. The survey's sampling error and detectability are drawn first, so their uncertainty propagates. The remaining likelihood (lobster MSY proxy and catch feasibility) weights the draws.

## 3. Running the case study

```r
devtools::load_all(".")
acquire_project_data("Projects/StThomas_Trap/data_assumed")   # optional: refresh API data (results are committed)
source("Projects/StThomas_Trap/run_stthomas.R")                 # main run + validation + data influence + MSE
source("Projects/StThomas_Trap/run_sobol.R")                    # formal Sobol' sensitivity
source("Projects/StThomas_Trap/run_structural_ensemble.R")      # structural variants
```

The public fishery and survey inputs are rebuilt from source documents with the scripts in `Projects/StThomas_Trap/data-raw/` (`download_public_sources.sh`, `public_fishery/`, `ncrmp/`, `conch_lobster/`). `data-raw/build_data_split.R` regenerates the public-only `data/` directory and `data-raw/build_input_inventory.py` the inventory spreadsheet. Outputs are written to `Projects/StThomas_Trap/output/tables` and `output/figures`.

## 4. Results

Full tables, figures and discussion are in the [Technical Memorandum](technical_memo/CaribTTM_Technical_Memorandum.md). Values are medians in lb yr⁻¹, Baseline, 2022–2024. Landings are expanded by 1.49 (the 1983–2002 St. Thomas/St. John mean, SEDAR 80-RD17). The run uses `data_assumed/`, with every optional process switched off, including hurricane forcing.

**Calibration.** 18,000 prior draws in three adaptive rounds took 163 minutes, with survey anchoring and recruitment conditioning in every draw. The final ESS was 89, with 158 unique draws. The Pareto tail was very heavy (k̂ = 7.0), so the weights were truncated; the largest weight was 1.5%. The posterior is therefore coarse: medians are usable, but the 5th and 95th percentiles rest on few draws. A longer run or a narrower prior would sharpen them.

| Group | MMSY p05 | **MMSY p50** | MMSY p95 | Catch | B/B_MSY | P(overfishing) | Published benchmark (lb) |
|---|---|---|---|---|---|---|---|
| Spiny lobster | 94,812 | **148,810** | 211,048 | 120,936 | 2.14 | 0.307 | MSY proxy 129,918; ACL 133,207 |
| Queen triggerfish | 103,950 | **208,644** | 441,685 | 31,119 | 2.84 | 0.000 | OFL 283,918 (2024), 193,378 (2025); ACL 92,919 |
| Parrotfish 2 | 298,482 | **1,377,504** | 7,850,280 | 7,040 | 2.84 | 0.000 | ACL 60,026 |
| Surgeonfishes | 122,820 | **528,736** | 2,198,185 | 4,900 | 2.42 | 0.000 | ACL 22,630 |
| Grunts | 56,119 | **167,339** | 593,364 | 9,142 | 2.88 | 0.000 | ACL 32,900 |
| Snapper 3–5 (shallow) | 62,058 | **168,158** | 430,468 | 3,616 | 2.90 | 0.000 | ACL 30,784 |
| Groupers (shallow) | 113,251 | **222,773** | 489,951 | 34,951 | 2.76 | 0.000 | ACL 67,674 |
| Squirrelfishes | 169,379 | **609,083** | 3,060,124 | 6,670 | 3.41 | 0.000 | — |
| Goatfishes | 25,944 | **101,822** | 464,475 | 0 | 2.94 | 0.000 | — |
| Boxfishes | 18,912 | **31,343** | 68,263 | 7,540 | 1.34 | 0.000 | — |
| Angelfishes | 40,791 | **96,114** | 406,847 | 9,353 | 2.71 | 0.000 | ACL 18,297 |
| Wrasses (hogfish) | 12,163 | **47,813** | 128,448 | 3,660 | 2.74 | 0.000 | ACL 2,951 |
| Porgies | 20,828 | **50,739** | 203,795 | 3,780 | 2.70 | 0.000 | ACL 29,039 |

Not in the table:
* **Unharvested groups.** Queen conch and Parrotfish 1 are prohibited in STT/STJ federal waters, so they are modelled without harvest and not calibrated (conch MMSY p50 10,000 lb; Parrotfish 1 94,000 lb).
* **Groups outside the trap focus.** Yellowtail, deepwater snappers, jacks and pelagics are not calibrated.

Spiny lobster is the only group fished close to its MMSY: catch is 81% of the median, and P(overfishing) is 0.31. Every finfish group is fished at under 20% of its median MMSY.

**Gear effort ceilings** (multipliers of 2022–2024 effort):

| Gear | Ceiling at median MMSY (90%) | Ceiling at P* target | Choke group |
|---|---|---|---|
| Traps | 1.17 (0.79–2.08) | 1.09 | spiny lobster (99.8%) |
| Dive | 1.17 (0.79–2.08) | 1.09 | spiny lobster (99.9%) |
| Hook and line | 5.23 (2.89–9.11) | 4.77 | queen triggerfish (46%) |
| Other | 1.17 (0.79–2.08) | 1.09 | spiny lobster (100%) |

Lobster sets the ceiling for every gear that lands it. The trap fishery can grow by about 10–17% before the median lobster catch reaches MMSY, and the 5th percentile says current effort may already be 20% too high.

**Scenarios, 2043–2045** (median MMSY, lb; landings of the calibrated, harvested groups):

| Scenario | Lobster MMSY | Lobster P(overfishing) | Queen triggerfish MMSY | Shallow groupers MMSY | Total focus MMSY | Focus catch |
|---|---|---|---|---|---|---|
| Baseline | 157k | 0.21 | 217k | 235k | 4.06M | 233k |
| Climate SSP2-4.5 | 139k | 0.22 | 192k | 202k | 3.44M | 209k |
| Climate SSP5-8.5 | 125k | 0.24 | 177k | 175k | 2.86M | 189k |
| Trap effort +30% | 157k | 0.26 | 217k | 235k | 4.06M | 271k |
| Trap effort −25% | 157k | 0.11 | 217k | 235k | 4.06M | 197k |
| Combined stress | 125k | 0.33 | 177k | 175k | 2.86M | 219k |
| No-take expansion | 157k | 0.18 | 217k | 235k | 4.06M | 226k |
| Open-access effort | 157k | 0.36 | 217k | 235k | 4.06M | 259k |
| Parrotfish harvest +50% | 157k | 0.21 | 217k | 235k | 4.06M | 242k |
| Seagrass loss (*Halophila*) | 155k | 0.21 | 212k | 234k | 4.02M | 232k |

Climate under SSP5-8.5 cuts MMSY by 20% for lobster and by about 30% in total. Effort scenarios change catch and lobster risk but not MMSY, because MMSY is a property of production. No group has P(overfished) above 0.11 in any scenario.

**Validation and robustness:**
* **Held-out indices:**
  - Lobster CPUE (34 years): every observation falls in the 90% interval, and the anomaly correlation is 0.77.
  - Queen triggerfish CPUE (20 years): 95% falls in the 90% interval, but the anomaly correlation is −0.43. The model gets the level right but not the year-to-year changes.
  - NCRMP absolute biomass: 12 of 13 groups lie inside the 90% interval. Boxfishes are far outside it (log error 3.2), because their survey biomass is small next to their landings.
* **Leave-one-benchmark-out:** without its proxy, lobster is predicted at 218,500 lb (90% 104,000–640,000). That interval contains the proxy; the median is 1.7× the proxy.
* **Self-test** (recovering known values from simulated data):
  - 90% coverage is 0.84–0.97.
  - Median bias is within ±11% except for surgeonfishes (+33%), squirrelfishes (−23%) and goatfishes (−18%).
* **Catch-only comparator (CMSY):**
  - Queen triggerfish 114,000 lb and lobster 191,000 lb. The model gives 1.8× CMSY for queen triggerfish and 0.78× for lobster.
  - Shallow snappers (8.8×) and wrasses (6.0×) show the largest gap: their catches are too small for a catch-only method to say much.
* **Formal sensitivity (Sobol' S_T on total MMSY):** life history (natural mortality, per-recruit x and B_MSY/K together) 0.51 (bootstrap 90% 0.42–0.64), recruitment variability in the survey years 0.36, and survey biomass and detectability 0.26. Every other data source has S_T ≤ 0.014. From 8,400 model evaluations (N = 400, 19 data-source factors).
* **Closed-loop MSE, 2036–2045:**

  | Procedure | P(any focus group < 0.5 B_MSY), static | Dynamic B₀ | Median focus catch (lb) |
  |---|---|---|---|
  | Status quo | 0.56 | 0.04 | 259,000 |
  | 25% trap reduction | 0.46 | 0.03 | 221,000 |
  | SPF effort-ceiling rule | 0.54 | 0.03 | 308,000 |
  | SPF rule, +50% biased assessment | 0.71 | 0.19 | 433,000 |
  | Catch-rate rule | 0.54 | 0.07 | 271,000 |

  The static criterion counts recruitment-driven dips of barely fished, short-lived groups as overfishing. The dynamic-B₀ criterion compares each stock with its unfished path under the same recruitment and environment. Only the biased-assessment case raises the dynamic risk materially.
* **Ecosystem indices, 2022–2024:** Ryther 0.13–0.14 t km⁻² yr⁻¹ and Fogarty 0.20–0.22‰. Both are below their thresholds; Fogarty touched the caution band in 2024.
* **Ghost fishing** is off by default, so no ghost-fishing removals are reported.

### Interpretation

1. **Spiny lobster is the binding constraint.** Expanded lobster landings (121,000 lb) are close to the published MSY proxy (129,918 lb) and to the model's median MMSY (148,800 lb). Lobster chokes every gear that lands it, which leaves the trap fishery with little room to grow.
2. **The finfish complexes are lightly exploited relative to survey-implied productivity.** This holds even for queen triggerfish, the only assessed finfish: its model MMSY (209,000 lb) sits between the 2025 OFL (193,378 lb) and the 2024 OFL (283,918 lb). The finfish MMSYs are wide and depend on how NCRMP biomass is expanded to the mapped and unmapped shelf.
3. **The ACLs are not MSY estimates.** They are set from average landings, so the model's MMSY being several times an ACL does not mean an ACL is too low. It means landings, not production, set the ACLs.
4. **Climate is the largest projected stressor**, cutting MMSY by about 20–30% under SSP5-8.5. Open-access effort is the main avoidable risk to lobster.

### Figures

All figures are in `Projects/StThomas_Trap/output/figures/`:

| Figure | Content |
|---|---|
| fig01 | energy budget |
| fig02 | group MMSY |
| fig03 | scenario status |
| fig04–05 | trajectories |
| fig06 | coral quality |
| fig07 | effort ceilings |
| fig08 | SIR prior vs posterior |
| fig09 | environment |
| fig11 | rank-regression sensitivity |
| fig12 | held-out indices and NCRMP |
| fig13 | leave-one-benchmark-out |
| fig14 | ecosystem indices |
| fig15 | structural ensemble |
| fig16 | catch-only comparator |
| fig17 | value of information |
| fig18 | MSE (static and dynamic-B₀ status) |
| fig19 | Sobol' indices by data source |

fig10 (hurricanes) is drawn only when hurricane forcing is switched on.

## 5. What would change the answers most

Ranked by the formal Sobol' analysis (details by FMP unit in [Data Requirements, Sources and Model Sensitivity](data_requirements.md)):

1. **Life history: natural mortality, growth and maturity** (S_T 0.51 on total MMSY). St. Thomas/St. John TIP length compositions, growth and maturity studies would set M, the per-recruit x and B_MSY/K for every unit. Life history is the top source for surgeonfishes (0.57) and porgies (0.39).
2. **Longer and more frequent surveys, and survey detectability** (recruitment variability 0.36; survey biomass 0.26). Annual NCRMP surveys would pin down recruitment in the survey years. A detectability calibration and a habitat map of the whole 0–100 m shelf would fix how survey biomass is expanded. Survey biomass is the top source for queen triggerfish (0.61), shallow snappers (0.55) and groupers (0.47).
3. **Lobster and conch density surveys.** Lobster MMSY depends on the energy budget: survey biomass of its competitors 0.25, benthic NPP 0.15, competitor biomass 0.12, transfer efficiency 0.11.
4. **Transfer efficiency and benthic production** for the units without surveys: yellowtail (0.37), deepwater snappers (0.25), jacks (0.44) and pelagics (0.33).
5. **Species-level landings by gear** (SEFSC Caribbean Commercial Landings, confidential), especially for boxfishes (0.29), porgies (0.14) and queen triggerfish (0.12).

## 6. Remaining assumptions

See [Data Needs](data_needs.md) for what was replaced and what is still assumed, and the [Assumptions Register](assumptions.md) for every assumption with its basis and test. The public-data-only inputs are in `Projects/StThomas_Trap/data/`, and `data/input_inventory.xlsx` lists each input as available or still to gather.
