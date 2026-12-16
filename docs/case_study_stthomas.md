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

Full tables, figures and discussion are in the [Technical Memorandum](technical_memo/CaribTTM_Technical_Memorandum.md). Values are medians in lb yr⁻¹, Baseline, 2022–2024, with landings expanded by 1.41.

**Calibration.** 18,000 prior draws in three adaptive rounds took 194 minutes, with survey anchoring and recruitment conditioning in every draw. The final ESS was 178, with 416 unique draws. The weights were truncated because the Pareto tail was too heavy (k̂ = 0.94); the largest weight was 1.0%.

| Group | MMSY p05 | **MMSY p50** | MMSY p95 | Catch | B/B_MSY | P(overfishing) | Benchmark |
|---|---|---|---|---|---|---|---|
| Spiny lobster | 94,688 | **139,959** | 209,247 | 35,337 | 2.37 | 0.000 | MSY proxy 127,000; OFL 163,823 |
| Queen triggerfish | 19,674 | **28,283** | 39,304 | 5,861 | 3.08 | 0.000 | MSY proxy 22,025; OFL 22,773 |
| Parrotfish 2 | 193,742 | **452,390** | 2,497,695 | 26,932 | 2.63 | 0.000 | ACL 72,365 |
| Surgeonfishes | 95,371 | **391,960** | 1,762,377 | 3,582 | 2.63 | 0.000 | — |
| Grunts | 18,740 | **44,494** | 124,906 | 2,293 | 2.41 | 0.000 | — |
| Snapper 3–5 (shallow) | 14,029 | **30,159** | 72,028 | 6,461 | 1.79 | 0.000 | ACL 14,156 |
| Groupers (shallow) | 23,849 | **52,346** | 128,255 | 6,673 | 2.54 | 0.000 | — |
| Squirrelfishes | 28,795 | **165,156** | 705,853 | 711 | 2.90 | 0.000 | — |
| Goatfishes | 6,354 | **30,174** | 90,322 | 1,281 | 2.38 | 0.000 | — |
| Boxfishes | 4,075 | **12,345** | 43,231 | 872 | 2.18 | 0.000 | — |
| Angelfishes | 8,630 | **17,576** | 43,220 | 639 | 1.65 | 0.000 | — |
| Wrasses (hogfish) | 1,178 | **3,675** | 10,780 | 94 | 2.75 | 0.000 | — |
| Porgies | 260 | **591** | 1,832 | 253 | 2.18 | 0.033 | — |

Conch, yellowtail, deepwater snappers, jacks and pelagics are outside the trap focus and are not calibrated. Pelagic catch exceeds the local-shelf MMSY because dolphinfish and wahoo are regional stocks.

**Gear effort ceilings** (multipliers of 2022–2024 effort):

| Gear | Ceiling at median MMSY (90%) | Ceiling at P* target | Choke group |
|---|---|---|---|
| Traps | 2.23 (1.04–4.24) | 1.97 | porgies (69%) |
| Dive | 3.22 (1.87–5.87) | 3.02 | spiny lobster (47%) |
| Hook and line | 2.36 (1.04–4.47) | 2.06 | porgies (77%) |
| Other | 4.63 (2.80–8.66) | 4.27 | queen triggerfish (100%) |

**Scenarios, 2043–2045** (median MMSY, lb):

| Scenario | Lobster | Queen triggerfish | Parrotfish 2 | Shallow snappers | P(OF) lobster / QT / snappers |
|---|---|---|---|---|---|
| Baseline | 173k | 32.1k | 560k | 32.4k | 0.01 / 0.00 / 0.01 |
| Climate SSP2-4.5 | 154k | 28.8k | 420k | 29.9k | 0.02 / 0.00 / 0.01 |
| Climate SSP5-8.5 | 134k | 25.4k | 300k | 28.2k | 0.02 / 0.00 / 0.02 |
| Combined stress | 133k | 25.3k | 300k | 28.1k | 0.02 / 0.00 / 0.02 |
| Open-access effort | 173k | 32.1k | 560k | 32.4k | 0.15 / 0.05 / 0.07 |
| Seagrass loss (*Halophila*) | 149k | 30.5k | 505k | 26.5k | 0.01 / 0.00 / 0.02 |

Hurricane, trap ±25–30%, SCTLD, no-take expansion and parrotfish-harvest scenarios change these medians by less than 2%.

**Validation and robustness:**
* **Recruitment conditioning improves prediction of held-out data.**
  - Held-out queen triggerfish CPUE: the anomaly correlation rises from 0.59 to 0.80.
  - Held-out NCRMP 2021: the mean log error falls from 0.74 to 0.68. 11 of 12 groups lie inside the 90% interval; queen triggerfish is still above it.
  - Lobster, which has no survey, gains little.
* **Leave-one-benchmark-out:**
  - Without its proxy, lobster is predicted at 242,000 lb (90% 82,000–920,000), which contains the proxy.
  - Queen triggerfish is predicted at 69,000 lb (28,000–166,000), 3.1× the assessment.
* **Self-test:** 90% coverage 0.83–0.93; median bias within ±4% except squirrelfishes (+31%).
* **Catch-only comparator:** queen triggerfish 28,300 lb; lobster 117,000 lb.
* **Formal sensitivity (Sobol' ST on total MMSY):** recruitment variability 0.44, survey biomass 0.36, natural mortality 0.20, life-history x 0.09, P/B, TTE and benthic NPP 0.04 each.
* **Closed-loop MSE, 2036–2045:**

  | Procedure | P(any focus group < 0.5 B_MSY), static | Dynamic B₀ | Median focus catch (lb) |
  |---|---|---|---|
  | Status quo | 0.55 | 0.11 | 122,000 |
  | 25% trap reduction | 0.55 | 0.11 | 111,000 |
  | SPF effort-ceiling rule | 0.56 | 0.11 | 233,000 |
  | SPF rule, +50% biased assessment | 0.57 | 0.11 | 298,000 |
  | Catch-rate rule | 0.55 | 0.11 | 183,000 |

  The static criterion counts recruitment-driven dips of barely fished, short-lived groups (boxfishes, squirrelfishes, surgeonfishes) as overfishing. The dynamic-B₀ criterion compares each stock with its unfished path under the same recruitment and environment.
* **Ecosystem indices:** Ryther 0.18–0.19 t km⁻² yr⁻¹ and Fogarty 0.18–0.19‰, both below their thresholds.
* **Ghost fishing** removed the equivalent of about 1–10% of landings over 1983–2024.

### Interpretation

1. **The trap fishery is lightly exploited relative to survey-implied productivity.** Real landings are far below the earlier placeholders. The choke groups identified with placeholder data (hogfish, porgies) were an artefact of those data.
2. **The assessed stocks are reproduced within uncertainty, but surveys see more queen triggerfish than the assessment.** Survey detectability is the most likely cause.
3. **The model is now dynamic between years.** Recruitment variability conditioned on survey trends improves held-out prediction. Status must then be judged against a dynamic unfished baseline, not a fixed B_MSY.
4. **Climate is the largest projected stressor**, cutting MMSY by about 13–46% under SSP5-8.5. Open-access effort is the main avoidable risk.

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
| fig10 | hurricanes |
| fig11 | rank-regression sensitivity |
| fig12 | held-out indices and NCRMP 2021 |
| fig13 | leave-one-benchmark-out |
| fig14 | ecosystem indices |
| fig15 | structural ensemble |
| fig16 | catch-only comparator |
| fig17 | value of information |
| fig18 | MSE (static and dynamic-B₀ status) |
| fig19 | Sobol' indices by data source |

## 5. What would change the answers most

Ranked by the formal Sobol' analysis (details by FMP unit in [Data Requirements, Sources and Model Sensitivity](data_requirements.md)):

1. **Longer and more frequent surveys, and survey detectability.** Annual (not biennial) NCRMP surveys would pin down recruitment variability in the survey years. A diver–trap or video calibration would fix detectability, and surveys of the 30–100 m shelf would improve coverage.
2. **Biomass surveys for lobster, conch and deepwater snappers.**
3. **Natural mortality and growth.** St. Croix otolith ages and TIP length compositions.
4. **Species-level landings before 2012** (SEFSC Caribbean Commercial Landings, confidential), especially for shallow snappers, angelfishes and groupers.
5. **Benthic production and transfer efficiency** for the units without surveys.

## 6. Remaining assumptions

See [Data Needs](data_needs.md) for what was replaced and what is still assumed, and the [Assumptions Register](assumptions.md) for every assumption with its basis and test.
