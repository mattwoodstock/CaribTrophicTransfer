# Model Theory and Process Justification

This chapter explains the theory behind each process in CaribTTM. For each process it gives:

* what the process represents;
* its equation;
* a figure that shows the theory;
* the alternatives that were considered, and why this form was chosen;
* the data it needs;
* whether it is part of the **baseline** model or an **optional** process (off unless switched on in `settings.csv`).

The equations are given in full in the [Model Description](model_description.md). The [Assumptions Register](assumptions.md) lists every assumed value.

**Selection rule.** A process is in the baseline only if both of these hold:

1. it has strong theoretical support; and
2. its inputs can come from documented data for the U.S. Caribbean.

Processes that fail either test are kept in the code as optional and switched off (Section 2 of the Model Description). The model is meant to be as simple as the evidence allows: adding a process whose strength cannot be measured adds uncertainty and opportunities for error, but no information.

**Rebuilding the figures.** All figures in this chapter are produced by one script from documented inputs:

```bash
Rscript docs/figures/build_theory_figures.R
```

It writes `docs/figures/theory/th*.png`.

**Published values only.** Figures that show values for particular species use only published values:

* SEDAR stock-assessment benchmarks for the South Atlantic (`published_reference_points.csv`), and for the Gulf of America and U.S. Caribbean (`published_reference_points_gulf_caribbean.csv`), with the table number and a link for every value;
* for all U.S. stocks, values from the RAM Legacy Stock Assessment Database v4.61, with the source assessment of every value (`ram_us_reference_points.csv`);
* meta-analyses cited in the captions.

The files are in `docs/figures/theory/`. `sedar_reports_reviewed.csv` lists every SEDAR report read, whether it was used, and why.

The other figures illustrate an equation using cited parameter values.

---

## Summary of processes

| Process | Status | Theory | Inputs for the U.S. Caribbean | Main alternative rejected |
|---|---|---|---|---|
| Primary production × habitat area | Baseline | Established | Habitat maps, satellite and literature NPP | Catch-only MSY (no ecosystem basis) |
| Trophic transfer (Lindeman spine) | Baseline | Established | TTE from meta-analyses; SEDAR103-DW-20 default | Full Ecopath mass balance (data not available at the needed resolution) |
| Diet × habitat partitioning | Baseline | Supported | Diet compositions, habitat preference, survey biomass | Species-by-species predation matrix |
| Capacity K = P/M | Baseline | Established | Production from the pools; M from life history | K = P/(P/B), which understates K in exploited systems |
| MMSY = x·M·K, x from per-recruit theory | Baseline | Established | Growth, maturity, M, steepness prior | Gulland's x = 0.5 (kept as a sensitivity variant) |
| Pella–Tomlinson production, B_MSY/K from per-recruit theory | Baseline | Established | Same life-history inputs; checked against published SEDAR values | Schaefer (B_MSY/K fixed at 0.5); full age-structured dynamics |
| AR(1) recruitment deviations conditioned on surveys | Baseline | Established | NCRMP and other survey trends | White-noise process error; free annual deviations |
| Thermal performance | Baseline | Supported | AquaMaps/FishBase temperature preferences; SST | No temperature effect (kept as a sensitivity variant) |
| Fishing feedback on pools | Baseline | Supported | Landings | No multispecies interaction |
| No-take areas | Baseline | Supported | MPA maps | — |
| Depensation (Allee effect) | Optional, off | Established for conch | No U.S. Caribbean threshold | — |
| Open recruitment | Optional, off | Established | Imported share cannot be measured locally | — |
| Nursery dependence | Optional, off | Supported | No elasticity estimates | — |
| Habitat refuge, coral dynamics, herbivory feedback | Optional, off | Supported | Elasticities unknown | — |
| Ghost fishing | Optional, off | Supported | STT/STJ loss rates and efficiency unknown | — |
| Hurricane losses | Optional, off | Supported | Event-specific losses largely unknown | — |
| Fixed immigration | Optional, off | Weak | None | — |
| Extra process error | Optional, off | Redundant with recruitment deviations | — | — |
| Placeholder environmental responses (lionfish, *Sargassum*) | Optional, off | Plausible | Magnitude is a placeholder | — |

![Why each process is in or out of the baseline](figures/theory/th10_evidence_map.png)

*Figure T10. Qualitative placement of each process by strength of theory and availability of inputs. The positions are a judgement; the reasons are given in the sections below.*

---

## 1. Overall structure

![CaribTTM baseline structure](figures/theory/th01_structure.png)

*Figure T1. Baseline structure. Energy enters as habitat-specific and pelagic primary production. It moves up trophic-level pools, is divided among consumers, and sets each group's carrying capacity and MMSY. Biomass dynamics are conditioned on surveys and catch; last year's catch is removed from the pools.*

**What it is.** CaribTTM is a *model of intermediate complexity* (Plagányi et al. 2014; Collie et al. 2016). It sits between catch-only methods, which have no ecosystem basis, and whole-ecosystem models such as Ecopath with Ecosim or Atlantis, which need data the U.S. Caribbean does not have. The model keeps only the links that determine how much production each harvested group can sustain:

* energy supply;
* transfer efficiency;
* who eats from which pool;
* natural mortality;
* the life-history shape of production.

**Why this design and not the alternatives.**

* **Catch-only methods** (Martell & Froese 2013; Froese et al. 2017) estimate MSY from catch history and a resilience prior. In the U.S. Caribbean, catch histories are short and heavily affected by reporting changes, and these methods do not respond to habitat or ocean change. CaribTTM keeps a catch-only comparator (Section 19 of the Model Description) as an independent check.
* **Ecopath with Ecosim** (Christensen & Walters 2004) needs biomass, P/B, Q/B and a full diet matrix for every group, and a mass-balanced base year. The only Caribbean reef Ecopath model (Opitz 1996) dates from the 1980s and is not specific to St. Thomas. CaribTTM uses it as a source of priors (P/B, diets), not as a structure.
* **Single-species assessments** exist for only a few U.S. Caribbean stocks: spiny lobster (SEDAR 57/91), queen triggerfish (SEDAR 80), and yellowtail snapper and stoplight parrotfish (SEDAR 84). The TTM supplies ecosystem-based limits for the many unassessed groups, as set out in SEDAR103-DW-20.

---

## 2. Primary production (energy input) — baseline

**What it represents.** Fish production is ultimately limited by the primary production at the base of the food web (Ryther 1969; Iverson 1990). Habitat-specific net primary production (NPP) is multiplied by habitat area and by the fraction that enters metazoan food webs:

$$
P1_h = A_h \cdot \text{NPP}_h \cdot f_h \cdot c_{WW}
$$

The environmental index, disturbance and habitat-quality terms in the Model Description (Section 3) equal 1 in the baseline, apart from the NPP anomaly index.

**Theory.** Across ecosystems, fishery yield scales with primary production and with the number and efficiency of trophic steps. This relationship underlies the "primary production required" analysis (Pauly & Christensen 1995) and global limits on production (Link & Watson 2019).

**Alternatives.**

* A single platform-wide NPP would ignore the large contrast between seagrass, reef, macroalgal and pelagic production, and the fact that consumers use these habitats differently.
* Chlorophyll-based pelagic NPP alone would miss benthic production, which dominates shallow insular shelves.

**Data.**

* Habitat areas come from NCCOS benthic habitat maps.
* Benthic NPP comes from literature syntheses, converted to a common unit (Model Description, Section 3).
* Pelagic NPP comes from a satellite ensemble.
* The food-web fraction $f_h$ is uncertain and carries a CV; it is one of the factors in the Sobol' analysis.

---

## 3. Trophic transfer (Lindeman spine) — baseline

![Production reaching each trophic level](figures/theory/th02_transfer.png)

*Figure T2. Share of primary production reaching each trophic level for transfer efficiencies of 10, 15 and 20%.*

**What it represents.** Energy passes up trophic-level pools, TL1 to TL4, in each habitat (Lindeman 1942). A fraction TTE passes at each step:

$$
E_{h,k+1} = \text{TTE}_h\,\big[E_{h,k} - R_{h,k}(t-1)\big]
$$

$R$ is the previous year's catch from that pool (Section 9).

**Theory.** A transfer efficiency of about 10% is the long-standing ecological rule. The mean across 48 trophic models is close to 10% (Pauly & Christensen 1995). SEDAR103-DW-20 uses 15% as the default, with 10–20% as the sensitivity range.

The figure shows why TTE is a key uncertainty: it compounds over trophic levels. A TL4 predator receives TTE³ of NPP, so moving from 10% to 20% changes its production 8-fold. The model therefore:

* draws TTE in every Monte Carlo draw;
* includes TTE 0.10 and 0.20 as structural-ensemble variants (`tte_0.10`, `tte_0.20`);
* reports it as a Sobol' factor.

**Alternatives.**

* A food-web mass balance (Ecopath) resolves transfer group by group, but needs consumption and production rates for every group (Section 1).
* A size-spectrum model replaces trophic level with body size. It needs size-resolved biomass and growth for the whole community, which the surveys do not provide for invertebrates and plankton.

The Lindeman spine is the simplest form that conserves energy and uses only quantities that can be documented.

---

## 4. Diet and habitat partitioning — baseline

**What it represents.** Each pool in each habitat is divided among the groups that feed on it. Each group's share is proportional to:

* its diet fraction from that trophic level ($D_{ik}$);
* its preference for the habitat ($\pi_{ih}$);
* a partition weight $w_i$, usually survey biomass × P/B.

$$
s_{ihk} = \frac{w_i D_{ik} \pi_{ih}}{\sum_j w_j D_{jk} \pi_{jh}}
$$

**Theory.** Consumers can only take energy from the habitats and trophic levels they use. Weighting by biomass × P/B divides production in proportion to each group's observed share of consumer production. The partition conserves energy exactly: the shares of all consumers of a pool sum to 1. This is tested in the package.

**Alternatives.**

* **A species-to-species predation matrix** (Ecopath). It is far more data-hungry. SEDAR 103 slide 10 notes that the TTM needs only trophic-level-specific feeding.
* **An equal split among consumers** (`uniform_pb`). It is kept for groups with no information, but it ignores the large biomass differences shown by surveys.
* **Foraging-arena or functional-response models** (Ecosim). They need vulnerability parameters that cannot be estimated for these groups.

**Data.**

* NCRMP stratified biomass for the survey-anchored groups.
* Opitz (1996) priors for diets and P/B.
* Habitat preferences from the literature.

---

## 5. Carrying capacity K = P/M — baseline

![Why K = P/M](figures/theory/th03_k_over_m.png)

*Figure T3. Ratio of carrying capacity computed with M to carrying capacity computed with the Ecopath P/B, as a function of the fishing mortality in the system when the Ecopath model was built.*

**What it represents.** The biomass that a group's energy supply can support when unfished:

$$
K_i = \frac{P_i}{M_i}
$$

**Theory.** For an unfished population at equilibrium, production equals natural deaths: $P = M B_0$ (Allen 1971 showed that P/B equals total mortality Z at equilibrium). So $B_0 = P/M$.

The original SEDAR103-DW-20 formulation divided by the Ecopath P/B. In an exploited system that ratio equals Z = M + F, not M, so it understates unfished biomass by the factor $M/(M+F)$:

* by one-third when F = M/2;
* by half when F = M.

The Ecopath P/B is still used, but only to set each group's *share* of production (the partition weights).

**Alternatives.**

* K = P/(P/B) is kept as the structural-ensemble variant `gulland_PB`.
* The Gulland (1971) P/B relationships give similar answers only for lightly exploited systems.

---

## 6. Reference point: MMSY = x·M·K — baseline

![Published F_MSY/M and x](figures/theory/th04_xmsy.png)

*Figure T4. (a) F_MSY/M and (b) x = MSY/(M·B₀) from published South Atlantic SEDAR stock assessments (Beaufort Assessment Model). Every input is a published value: F_MSY, MSY and M come from each assessment's benchmark table, and unfished total biomass B₀ comes from its time-series table (B divided by B/B_unfished in the same row). The source tables are listed in `docs/figures/theory/published_reference_points.csv`. In panel (b), stocks whose MSY is reported in gutted weight (gag, golden tilefish) are left out, and MSY in pounds is converted to metric tons.*

**What it represents.** The maximum sustainable yield for each group:

$$
\text{MMSY}_i = x_i\,M_i\,K_i
$$

**Theory.** Gulland (1971) proposed MSY ≈ 0.5·M·B₀, which is x = 0.5. Age-structured theory shows that x depends on four things (Beddington & Cooke 1983; Clark 1991; Zhou et al. 2012):

* growth;
* the age at maturity relative to the age at first capture;
* gear selectivity;
* stock–recruit steepness.

For most stocks, 0.5 is an upper bound.

**What published assessments show.** Eight South Atlantic SEDAR assessments estimate MSY directly from an age-structured model with a Beverton–Holt stock–recruit relationship. A ninth, black sea bass, uses mean recruitment, so it has no stock–recruit relationship.

* **F_MSY/M** ranges from 0.82 (red porgy) to 3.0 (blueline tilefish), with a median of 1.7. That is above the meta-analytic teleost mean of 0.87 (Zhou et al. 2012). Assessed F is the apical F on fully selected ages, while M applies to all ages.
* **x** ranges from 0.14 (red porgy) to 0.30 (red grouper) for five of the six stocks where it can be calculated, with a median of 0.25. The exception is blueline tilefish, at 0.54. The mean-recruitment black sea bass assessment gives 0.08.

All but one stock is well below Gulland's 0.5. These values confirm the range of the per-recruit priors the model uses for St. Thomas groups (x = 0.17–0.31 for fishes; Model Description, Section 8).

**How the model sets x.** Published MSY exists for only a few southeast species. No U.S. Caribbean assessment estimates MSY directly, and Gulf and Caribbean SEDAR benchmark tables report F as a harvest rate rather than instantaneous F, so they are not plotted in Figure T4 (see Section 7), and none of the model groups is a single assessed stock. So the model derives x for each group with `life_history_xmsy()`, a Beverton–Holt per-recruit calculation from documented growth, maturity and M and a steepness prior h ~ N(0.75, 0.1) (Myers et al. 1999; Shertzer & Conn 2012). The published assessments above are the empirical check on that calculation.

**Alternatives.**

* **Gulland's x = 0.5.** It overstates MSY for all but one of the published stocks. It is kept as the `gulland_PB` structural variant.
* **Total production (x = 1),** the SEDAR 103 slide formula. That is the group's whole production, including the part that supplies natural mortality and predators, so it is an upper bound and not an MSY. It is reported as `production_p50_t` for comparison only.
* **An empirical F_MSY/M ratio (Zhou et al. 2012).** It gives F_MSY but not MSY, because MSY also depends on B_MSY.

---

## 7. Production shape: Pella–Tomlinson with B_MSY/B₀ from age-structured theory — baseline

![Pella–Tomlinson shape with published values](figures/theory/th05_pt_shape.png)

*Figure T5. (a) The Pella–Tomlinson relationship between the shape parameter n and B_MSY/K. Each MSY-based ratio published in a southeast U.S. stock assessment is placed at the n that reproduces it. Blue circles are total-biomass ratios from South Atlantic assessments (Beaufort Assessment Model): B_MSY from the benchmark table, and B_unfished from the time-series table. The orange square is black sea bass, assessed with mean recruitment and no stock–recruit relationship. Green diamonds are spawning-biomass ratios SSB_MSY/SSB₀:*

* *South Atlantic red porgy, stated in the SEDAR 60 text;*
* *South Atlantic vermilion snapper, from the SEDAR 55 time series, which starts unfished;*
* *Gulf of America red grouper, from the SEDAR 88 MSY benchmark table.*

*Reference values: Fox (n → 1, B_MSY/K = 1/e ≈ 0.37); the Thorson et al. (2012) mean SB_MSY/SB₀ of 0.40 across 147 assessed stocks; Schaefer (n = 2, 0.5). (b) Every ratio by assessment and region, including SPR-proxy benchmarks (grey triangles). Gulf of America and U.S. Caribbean values are SSB_ref/SSB₀ from each assessment's Magnuson–Stevens Act (MSRA) benchmark table (Stock Synthesis). Labels give steepness h and, for proxies, the SPR target.*

**What it represents.** Biomass dynamics follow the generalized surplus-production model (Pella & Tomlinson 1969; Fletcher 1978):

$$
\frac{dB}{dt} = g(B) - C, \qquad
g(B) \propto B\Big[1 - (B/K)^{n-1}\Big], \qquad
\frac{B_{MSY}}{K} = n^{1/(1-n)}
$$

The production function is scaled so that its maximum is MSY = x·M·K (Section 6).

The shape n is not assumed. For each group, n is solved from the B_MSY/B₀ given by the same per-recruit calculation that gives x. The dynamics and the reference point therefore share one theory.

**Why B_MSY/B₀ should come from age-structured models.** In an age-structured population with a stock–recruit relationship, the biomass at which yield is maximized follows from growth, maturity, selectivity, M and steepness. It is an output of the population's biology, not a free choice.

Stock assessments that estimate MSY report it. Figure T5 maps each published ratio onto the n that a surplus-production model needs to reproduce it.

**Sources.** Every value is taken from a published SEDAR stock assessment report. SEDAR (SouthEast Data, Assessment, and Review) assesses stocks in three U.S. regions: the South Atlantic, the Gulf of America and the Caribbean. No value comes from this model. The files are:

| Region | Assessment model | Values used | File |
|---|---|---|---|
| U.S. South Atlantic | Beaufort Assessment Model | MSY benchmark table and the B/B_unfished time-series table | `docs/figures/theory/published_reference_points.csv` |
| U.S. Gulf of America | Stock Synthesis | MSRA benchmark table: SSB₀ (virgin SSB) and SSB at the benchmark | `docs/figures/theory/published_reference_points_gulf_caribbean.csv` |
| U.S. Caribbean | Stock Synthesis | MSRA benchmark table: SSB₀ (or S₀) and SSB at the benchmark | same file |

Each row in these files gives the report, its date, the table number and a link. `docs/figures/theory/sedar_reports_reviewed.csv` lists all 27 reports read: the 24 used, and the 3 not used with the reason.

**U.S. South Atlantic (total biomass)**

| Assessment | Benchmark | Steepness | B_ref/B_unfished | Implied n | SSB_MSY/SSB₀ (published) | Tables |
|---|---|---|---|---|---|---|
| Red grouper, SEDAR 19 (2010) | MSY | 0.91 (estimated) | 0.30 | 0.70 | — | 3.17, 3.7 |
| Snowy grouper, SEDAR 36 (2013) | MSY | 0.84 (fixed) | 0.34 | 0.84 | — | 18, 10 |
| Spanish mackerel, SEDAR 78 (2022) | MSY | 0.75 (fixed) | 0.34 | 0.85 | — | 22, 11 |
| Gag, SEDAR 10 update (2014) | MSY | 0.84 (fixed) | 0.35 | 0.89 | — | 17, 10 |
| Golden tilefish, SEDAR 66 (2021) | MSY | 0.84 (fixed) | 0.35 | 0.89 | — | 18, 10 |
| Blueline tilefish, SEDAR 32 (2013) | MSY | 0.84 (fixed) | 0.36 | 0.96 | — | 3.12, 3.4 |
| Vermilion snapper, SEDAR 55 (2018) | MSY | 0.69 (fixed) | 0.37 | 1.03 | 0.37 | 18, 8 |
| Red porgy, SEDAR 60 (2020) | MSY | 0.38 (estimated) | 0.46 | 1.63 | 0.48 | 29, 19, §4.9 |
| Black sea bass, SEDAR 76 (2023) | MSY | mean recruitment | 0.71 | 6.4 | — | 20, 10 |
| Red snapper, SEDAR 73 (2021) | F30% SPR proxy | mean recruitment | 0.20 | — | — | 27, 12 |
| Scamp, SEDAR 68 OA (2022) | F40% SPR proxy | — | 0.48 | — | — | 17, 9 |

**U.S. Gulf of America and U.S. Caribbean (spawning biomass, MSRA benchmark tables)**

| Assessment | Benchmark | Steepness | SSB_ref/SSB₀ | B–H check* | Table |
|---|---|---|---|---|---|
| Red grouper, Gulf, SEDAR 88 (2025) | **MSY** | 0.661 | **0.39** (n = 1.11) | — | 41 |
| Red grouper, Gulf, SEDAR 88 (2025) | F30% SPR | 0.661 | 0.20 | 0.20 | 40 |
| Scamp, Gulf, SEDAR 68 OA (2022) | F30% SPR | 0.694 (fixed) | 0.21 | 0.21 | 39 |
| Yellowedge grouper, Gulf, SEDAR 85 (2023) | F30% SPR | 0.827 (fixed) | 0.26 | 0.26 | 40 |
| Gag, Gulf, SEDAR 72 (2021) | Fmax (31% SPR) | 0.855 (fixed) | 0.28 | 0.28 | 31 |
| Gray snapper, Gulf, SEDAR 75 (2022) | F30% SPR | 0.99 (fixed) | 0.30 | 0.30 | 34 |
| Vermilion snapper, Gulf, SEDAR 67 (2020) | F30% SPR | 0.713 (not used in benchmarks) | 0.30 | 0.22 | 22 |
| Greater amberjack, Gulf, SEDAR 70 (2020) | F30% SPR | 0.777 (not used in benchmarks) | 0.30 | 0.25 | 23 |
| Queen triggerfish, Puerto Rico, SEDAR 80 (2022) | F30% SPR | 0.70 (fixed) | 0.22 | 0.22 | 14 |
| Queen triggerfish, St. Thomas/St. John, SEDAR 80 (2022) | F30% SPR | 0.70 (fixed) | 0.22 | 0.22 | 11 |
| Spiny lobster, St. Croix, SEDAR 57 (2019) | F30% SPR | 0.95 (fixed) | 0.29 | 0.29 | VI-11 |
| Spiny lobster, St. Thomas/St. John, SEDAR 57 (2019) | F30% SPR | 0.95 (fixed) | 0.29 | 0.29 | VI-11 |
| Spiny lobster, Puerto Rico, SEDAR 57 (2019) | F30% SPR | 0.95 (fixed) | 0.29 | 0.29 | VI-11 |

\*At a fixed SPR target, a Beverton–Holt stock–recruit relationship gives SSB/SSB₀ = (4h·SPR − (1 − h))/(5h − 1). The published ratio matches this identity for 11 of the 13 rows. The two exceptions (Gulf vermilion snapper and greater amberjack) state that steepness was not used in the benchmarks, and their ratio equals the SPR target of 0.30. The check shows the published SPR-proxy ratios are set mostly by the SPR target and the assumed steepness, not by the stock's biology.

**Reports read but not used:**

* Gulf red snapper, SEDAR 74 (2024): the benchmark table could not be read from the PDF text layer, so it was not transcribed.
* St. Croix spiny lobster, SEDAR 91 (2025), and St. Croix stoplight parrotfish and Puerto Rico/St. Thomas yellowtail snapper, SEDAR 84 (2025): these report SSB₀ and the MSY-proxy yield, but not SSB at the proxy. Steepness is fixed at 0.99.
* St. Croix queen triggerfish, SEDAR 80: no final report is posted.
* Gulf red grouper, SEDAR 61 (2019): superseded by SEDAR 88.

The full list is in `sedar_reports_reviewed.csv`.

What the published values show:

* **The MSY-based assessments with a stock–recruit relationship** give B_MSY/B₀ = 0.30–0.48, with a median of 0.37 (12 values from both regions, including the spawning-biomass ratios). The implied n is mostly 0.7–1.6. All lie below the Schaefer value of 0.5. Gulf red grouper (SEDAR 88, h = 0.66) gives SSB_MSY/SSB₀ = 0.39, beside the Thorson et al. (2012) mean of 0.40.
* **Steepness drives the ratio, as theory predicts.** The lowest steepness (South Atlantic red porgy, h = 0.38) gives the highest ratio (0.46 total, 0.48 SSB), and the highest steepness (South Atlantic red grouper, h = 0.91) gives the lowest (0.30). Black sea bass, assessed without a stock–recruit relationship, gives 0.71. That shows how much the ratio depends on the recruitment assumption rather than on the population.
* **SPR proxies are not MSY.** Southeast SPR-proxy ratios cover 0.20–0.48 (median 0.28). For Gulf red grouper, the two benchmark tables in the same report differ by a factor of two: 0.20 at F30% SPR and 0.39 at MSY. MSY is equivalent to 47% SPR in that assessment.
* **The U.S. Caribbean has no MSY-based value.** All Caribbean assessments use SPR proxies, and many fix steepness at 0.95–0.99. Their ratios (0.22–0.29) therefore restate the proxy and the assumed steepness, as the B–H check shows. They cannot be used to estimate n for Caribbean stocks.

These ratios match the values the per-recruit calculation gives St. Thomas groups (B_MSY/B₀ ≈ 0.29–0.38; Model Description, Section 8). That agreement is the check on using per-recruit theory for unassessed groups.

![Published reference points across U.S. stocks](figures/theory/th06_us_reference_points.png)

*Figure T6. Published (a) B_MSY/B₀ and (b) F_MSY/M across U.S. stocks. Blue points come from the RAM Legacy Stock Assessment Database v4.61 (Ricard et al. 2012; Zenodo record 7814638). RAM transcribes each value from a named stock assessment, which is listed for every stock in `docs/figures/theory/ram_us_reference_points.csv`. Orange points are the southeast SEDAR values above. Panel (a) keeps only MSY-based values: SSB_MSY and SSB₀ in the same units, not annotated as an SPR or B40% proxy. Panel (b) leaves out F_MSY values annotated as proxies, and U.S. West Coast entries equal to a 1 − SPR target (0.5–0.75), which are SPR rates rather than F. Gulf and Caribbean SEDAR F values are harvest rates (proportion removed), not instantaneous F, so they are not plotted in (b). Boxes are drawn for groups with at least five stocks. Lines as in Figure T5.*

**Across all U.S. stocks.** The national values come from RAM Legacy and are extracted by `docs/figures/extract_ram_us.R`.

* **B_MSY/B₀.** Across 18 MSY-based U.S. stocks, mostly West Coast and Alaska groundfish, the median is 0.34. The southeast median is 0.37. Both are close to the Fox value and the Thorson mean, and both are below Schaefer. RAM holds no MSY-based SSB₀ for any "US Southeast and Gulf" stock, which is why the southeast values had to come from the SEDAR reports.
* **F_MSY/M.** Across 46 stocks, the median is 1.28. It is lower for the Northeast (1.0) than for Alaska (1.5) and the southeast (1.6–1.7). Most are above the teleost mean of 0.87 because assessed F is the apical F on fully selected ages.

The pattern in Figure T5 holds nationally: an age-structured B_MSY/B₀ is usually 0.3–0.4. A Schaefer form would put MSY at too high a biomass for most U.S. stocks.

**Method.** South Atlantic unfished total biomass is the published biomass in a year divided by the published B/B_unfished for that year. Gulf and Caribbean ratios divide the two published SSB values in the benchmark table. The figure script recomputes every ratio from the files listed above.

**Alternatives.**

* **Schaefer (n = 2, B_MSY/K = 0.5).** It is the default in many data-limited tools, but it lies above every published southeast MSY-based value with a stock–recruit relationship, above the national RAM median (0.34), and above the meta-analytic mean (Thorson et al. 2012). Fixing the shape at 0.5 forces MSY to occur at half of B₀ (Maunder 2003). It is kept as the structural variant `schaefer_shape`.
* **Fox (n → 1).** It is close to the published median, but fixing it would ignore differences among stocks, such as red porgy. Pella–Tomlinson contains Fox as a special case.
* **Full age-structured dynamics for every group.** These would represent the yield curve directly. But the model groups are aggregates of several species (for example `groupers_shallow`), the SIR needs tens of thousands of fast simulations, and selectivity and age composition cannot be estimated for most groups. A Pella–Tomlinson model with n matched to the age-structured B_MSY/B₀ keeps the feature that matters for MMSY and status: where production peaks.

**Data.** Growth, maturity, M and the steepness prior for each group (Section 6). The published assessments above are the empirical check.

---

## 8. Recruitment variability conditioned on surveys — baseline

![Recruitment deviations](figures/theory/th07_recruitment.png)

*Figure T7. One random draw of log-normal AR(1) recruitment deviations with σ_R = 0.6. Both panels use the same random innovations, so only the autocorrelation differs: top ρ = 0.4, bottom ρ = 0.*

**What it represents.** Recruitment varies strongly from year to year, and good and poor years tend to run together. Each year, biomass is multiplied by

$$
1 + m_i\left(e^{d_t - \sigma^2/2} - 1\right), \qquad
d_t = \rho\, d_{t-1} + \sqrt{1-\rho^2}\,\varepsilon_t, \quad \varepsilon_t \sim N(0, \sigma^2)
$$

Here $m_i = \min(1, M_i)$. The deviation scales the recruitment that replaces natural deaths, so short-lived groups fluctuate more than long-lived ones.

**Theory.** A meta-analysis of recruitment across exploited marine fishes found a typical σ_R of about 0.6 and lag-1 autocorrelation of about 0.4 (Thorson et al. 2014). Autocorrelation produces runs of good or poor years, as in the top panel. Those runs matter for status and projections. The deviations are conditioned, in each draw, on survey trends (Model Description, Section 23), so the model follows the observed ups and downs where surveys exist and keeps prior variability where they do not.

**Alternatives.**

* **White-noise process error (ρ = 0).** It understates the risk of extended declines. It remains available as the optional `process_error`.
* **Free annual deviations estimated without a prior.** With short, noisy surveys they overfit.
* **An explicit stock–recruit relationship.** It needs age structure (Section 7). Steepness already enters through x and B_MSY/K.

**Data.**

* NCRMP and other fishery-independent survey trends.
* σ_R and ρ from Thorson et al. (2014); group values can override them.

---

## 9. Fishing feedback on the energy pools — baseline

**What it represents.** Last year's catch of a group is removed from the trophic-level pool where it was produced. Catch of prey therefore lowers the energy available to predators in the following year.

**Theory.** Fishing removes production that would otherwise pass to predators. This is the energy-budget form of the multispecies effects that single-species MSY ignores (Walters et al. 2005). The model reports two versions:

* **MMSY**, with the feedback, under prevailing fishing;
* **MMSY0**, without it: the unfished ecosystem potential.

**Alternatives.**

* **No interaction** (`fishing_feedback = FALSE`). Then each group's MMSY is independent of the others.
* **Predator–prey functional responses** (Ecosim). They need vulnerability parameters that cannot be estimated (Section 4).

**Data.** Reported landings, with the catch-expansion factor.

---

## 10. Thermal performance — baseline

![Thermal performance curves](figures/theory/th08_thermal.png)

*Figure T8. Production multiplier against sea surface temperature for each group, relative to the 1983–2024 mean.*

**What it represents.** Each group's production is multiplied by a Gaussian thermal-performance curve, normalized to 1 at the historical mean SST:

$$
\phi(T) = \frac{\exp[-\tfrac12((T - T_{opt})/\sigma_T)^2]}{\exp[-\tfrac12((\bar T - T_{opt})/\sigma_T)^2]}
$$

**Theory.** Ectotherm performance rises to a thermal optimum and then falls. Species occupy thermal niches that can be described by their realized temperature range (AquaMaps/FishBase preferences). The U.S. Virgin Islands sit near or above the optimum for many reef groups, so warming lowers their production.

**Why baseline, despite only "supported" theory.**

* The inputs are documented for every group.
* The effect is near 1 over the historical range, so it hardly changes calibration.
* It is needed for climate projections, which are one of the model's purposes.

The `no_thermal` structural variant measures how much it matters.

**Alternatives.**

* **A linear temperature sensitivity.** It is unbounded and has no optimum.
* **An Arrhenius metabolic scaling.** It describes rate increases below the optimum but not the decline above it.

**Data.**

* Temperature preferences (AquaMaps/FishBase).
* SST from OISST, with MOM6 or other ocean-model projections for future years.

---

## 11. No-take areas — baseline

**What it represents.** Fishing mortality applies only to the fishable fraction of each group's habitat, $f_i = 1 - \sum_h u_{ih}\,\text{closed}_h$. In projections, expanding a closed area lowers exploitation of the groups that use it.

**Theory and data.** The calculation is mechanical: it needs only the share of each habitat that is closed (from MPA maps) and each group's habitat use. No spillover or behavioural response is assumed. Those would need tagging or movement data that do not exist for these groups.

---

## 12. Optional processes (off in the baseline)

![Optional processes](figures/theory/th09_optional.png)

*Figure T9. (a) Depensation: production with no depensation, with the earlier sigmoid form, and with the current linear form (θ = 0.2, B_MSY/K = 0.35). (b) Open recruitment: net production when a share φ of production comes from imported recruits.*

Each optional process is switched on with its `process_*` key in `settings.csv`, or with `set_processes()`. When a process is off, its inputs are kept but set to neutral values. The structural ensemble runs each process switched on (`optional_process_variants()`) and reports the effect, so their importance can be judged without putting them in the baseline.

### 12.1 Depensation (Allee effect) — `process_allee`

* **Theory.** Below a critical density, per-capita production falls: mates are hard to find, or group defence fails (Courchamp et al. 2008). For queen conch the evidence is strong: mating stops below about 50 adults per hectare (Stoner & Ray-Culp 2000).
* **Form.** Production is multiplied by min(1, (B/K)/θ). The effect is zero at or above θ.

  The earlier sigmoid form cut production by about 25% at B_MSY (panel a). The simulated stock could then never produce the MMSY the model reported, so the form was replaced.
* **Why off.**
  * There is no U.S. Caribbean estimate of θ.
  * Depensation does not change MMSY, only simulated status and projections at low biomass.
* **Data to switch it on.** A critical adult density divided by the unfished adult density from a survey.

### 12.2 Open recruitment — `process_open_recruitment`

* **Theory.** Larvae of spiny lobster and many reef fishes are supplied from upstream populations (Kough et al. 2013). The imported share of recruitment does not depend on local spawning biomass. The model keeps the same MSY cap (panel b), but imported recruits keep production up when local biomass is low.
* **Why off.** The imported share φ cannot be measured locally. Setting it by assumption would make low-biomass production depend on a guessed number.
* **Data to switch it on.** Biophysical connectivity estimates (larval-transport models) or recruitment indices that are not correlated with local spawning stock.

### 12.3 Nursery dependence — `process_nursery`

* **Theory.** Juveniles of several reef species depend on seagrass and mangrove nurseries (Nagelkerken et al. 2002; Mumby et al. 2004).
* **Why off.** The elasticity of adult capacity to nursery area has not been estimated for any U.S. Virgin Islands group.
* **Data to switch it on.** Juvenile density by nursery habitat, linked to adult density, or a time series of nursery area against recruitment.

### 12.4 Habitat refuge, coral dynamics and herbivory feedback — `process_habitat_refuge`, `process_coral_dynamics`, `process_herbivory_feedback`

* **Theory.** Coral cover and structural complexity provide refuge, and herbivores affect coral recovery (Mumby et al. 2006, 2007).
* **Why off.**
  * The refuge elasticity and the herbivory elasticity are unknown.
  * Coral dynamics add bleaching, disease and growth parameters that are only partly constrained.
  * The baseline already includes habitat through area and NPP (Section 2).
* **Data to switch it on.** Group-specific responses of biomass to coral cover or rugosity, from NCRMP pairs of fish and benthic surveys.

### 12.5 Ghost fishing — `process_ghost_fishing`

* **Theory.** Lost traps continue to catch fish (Renchen et al. 2010; Clark et al. 2012; Arthur et al. 2014).
* **Why off.** Trap-loss rates, ghost-fishing efficiency and decay have not been measured for the current St. Thomas/St. John fishery; published USVI values are dated and uncertain.
* **Data to switch it on.** Trap-loss rates from logbooks or surveys, and ghost-catch rates from field studies.

### 12.6 Hurricane losses — `process_disturbances`

* **Theory.** Major hurricanes reduce habitat, production and fishing effort.
* **Why off.** Event-specific losses to production and habitat are mostly unknown. Recruitment deviations conditioned on surveys already absorb the observed effects.
* **Data to switch it on.** Pre- and post-storm surveys that quantify loss and recovery.

Disturbance scenarios run only when the process is on.

### 12.7 Fixed immigration — `process_immigration`

* **Theory.** Weak. A fixed tonnage of immigrants does not scale with the source population.
* **Why off.** There is no basis for any value. In the comparison run, 25 t per year inflated pelagic biomass about 240,000-fold.
* **Use.** Only for sensitivity tests of connectivity.

### 12.8 Extra process error — `process_error`

* **Theory.** It is redundant with the AR(1) recruitment deviations (Section 8), which already carry inter-annual variability with documented magnitude.
* **Why off.** It would double-count variability.

### 12.9 Placeholder environmental responses — `process_placeholder_env`

* **Theory.** Lionfish predation on recruits (Albins & Hixon 2008) and *Sargassum* inundation are plausible drivers.
* **Why off.** The magnitude of each response is a placeholder, not an estimate.
* **Data to switch it on.** Local lionfish density together with estimated effects on recruitment, and *Sargassum* effects on nearshore production or catch.

---

## 13. Effect of the optional processes on St. Thomas results

The St. Thomas/St. John structural ensemble ran the baseline and each optional process as a separately calibrated variant, plus one variant with every optional process on (`all_optional`). With everything on, total focus-group MMSY changed by only 5%, but individual groups changed by a factor of 0.4 to 3.1:

* largest decreases: wrasses and hogfish (0.44), spiny lobster (0.74), porgies (0.78);
* largest increases: queen conch (3.14), goatfishes (1.49), angelfishes (1.31).

Lobster was the only group whose status changed: from below target to overfishing (P(overfishing) 0.30 → 0.54), because open recruitment and ghost fishing both lower its MMSY. Of the single-process variants, placeholder environmental effects (+64% total) and habitat refuge (+28%) had the largest effects on total MMSY. Nursery and immigration had none, because the St. Thomas inputs carry no nursery dependence or immigration rates.

These changes come from processes whose strength is assumed, not measured. They therefore widen the range of possible answers without adding information. This is the case for the simpler baseline. The optional-process variants in the structural ensemble show the effect of each process separately.

---

## References for this chapter

References are listed in [References](references.md). The following were added for this chapter:

* Collie, J. S., Botsford, L. W., Hastings, A., et al. (2016). Ecosystem models for fisheries management: finding the sweet spot. Fish Fish. 17: 101–125.
* Courchamp, F., Berec, L., Gascoigne, J. (2008). Allee Effects in Ecology and Conservation. Oxford University Press.
* Fox, W. W. (1970). An exponential surplus-yield model for optimizing exploited fish populations. Trans. Am. Fish. Soc. 99: 80–88.
* Iverson, R. L. (1990). Control of marine fish production. Limnol. Oceanogr. 35: 1593–1604.
* Maunder, M. N. (2003). Is it time to discard the Schaefer model from the stock assessment scientist's toolbox? Fish. Res. 61: 145–149.
* Plagányi, É. E., Punt, A. E., Hillary, R., et al. (2014). Multispecies fisheries management and conservation: tactical applications using models of intermediate complexity. Fish Fish. 15: 1–22.
* Ryther, J. H. (1969). Photosynthesis and fish production in the sea. Science 166: 72–76.
* SEDAR (2010). SEDAR 19 Stock Assessment Report: South Atlantic Red Grouper. SEDAR, North Charleston, SC.
* SEDAR (2013). SEDAR 32 Stock Assessment Report: South Atlantic Blueline Tilefish. SEDAR, North Charleston, SC.
* SEDAR (2013). SEDAR 36 Stock Assessment Report: South Atlantic Snowy Grouper. SEDAR, North Charleston, SC.
* SEDAR (2014). SEDAR 10 Update: Stock Assessment of Gag off the Southeastern United States. SEDAR, North Charleston, SC.
* SEDAR (2018). SEDAR 55 Stock Assessment Report: South Atlantic Vermilion Snapper. SEDAR, North Charleston, SC.
* SEDAR (2020). SEDAR 60 Stock Assessment Report: South Atlantic Red Porgy. SEDAR, North Charleston, SC.
* SEDAR (2021). SEDAR 66 Stock Assessment Report: South Atlantic Tilefish. SEDAR, North Charleston, SC.
* SEDAR (2021). SEDAR 73 Stock Assessment Report: South Atlantic Red Snapper. SEDAR, North Charleston, SC.
* SEDAR (2022). SEDAR 68 Operational Assessment: South Atlantic Scamp. SEDAR, North Charleston, SC.
* SEDAR (2022). SEDAR 78 Stock Assessment Report: South Atlantic Spanish Mackerel. SEDAR, North Charleston, SC.
* SEDAR (2023). SEDAR 76 Stock Assessment Report: South Atlantic Black Sea Bass. SEDAR, North Charleston, SC.
* *Gulf of America reports published before 2025 carry "Gulf of Mexico" in their titles; titles are cited as published.*
* SEDAR (2019). SEDAR 57 Stock Assessment Report: U.S. Caribbean Spiny Lobster (Section VI, Assessment Addendum, August 2019). SEDAR, North Charleston, SC.
* SEDAR (2020). SEDAR 67 Stock Assessment Report: Gulf of Mexico Vermilion Snapper. SEDAR, North Charleston, SC.
* SEDAR (2020). SEDAR 70 Stock Assessment Report: Gulf of Mexico Greater Amberjack. SEDAR, North Charleston, SC.
* SEDAR (2021). SEDAR 72 Stock Assessment Report: Gulf of Mexico Gag (October 2021). SEDAR, North Charleston, SC.
* SEDAR (2022). SEDAR 68 Operational Assessment: Gulf of Mexico Scamp. SEDAR, North Charleston, SC.
* SEDAR (2022). SEDAR 75 Stock Assessment Report: Gulf of Mexico Gray Snapper. SEDAR, North Charleston, SC.
* SEDAR (2022). SEDAR 80 Stock Assessment Reports: U.S. Caribbean Queen Triggerfish, Puerto Rico (revised July 2022) and St. Thomas and St. John. SEDAR, North Charleston, SC.
* SEDAR (2023). SEDAR 85 Operational Assessment: Gulf of Mexico Yellowedge Grouper. SEDAR, North Charleston, SC.
* SEDAR (2025). SEDAR 88 Operational Assessment: Gulf of Mexico Red Grouper (updated December 2025). SEDAR, North Charleston, SC.
* RAM Legacy Stock Assessment Database (2023). RAM Legacy Stock Assessment Database v4.61. Zenodo, record 7814638.
* Ricard, D., Minto, C., Jensen, O.P., Baum, J.K. (2012). Examining the knowledge base and status of commercially exploited marine species with the RAM Legacy Stock Assessment Database. Fish and Fisheries 13: 380–398.
