# Assumptions Register

This register lists every assumption in CaribTTM and the St. Thomas case study (St. Thomas/St. John district). Each row gives:
* the value or form used;
* its **basis** (a citation where one exists, or "expert judgement");
* its **type**;
* how its influence is **tested** and what would **replace** it.

Each input row also carries its own `data_status` and `reference` columns in `Projects/StThomas_Trap/data/` (see [St. Thomas Input Values](stthomas_input_values.md)).

**Type legend:**
* **T**: standard theory or a model form from the literature.
* **D**: derived from data (API or published dataset).
* **L**: literature value transferred from another place or system.
* **E**: expert judgement (an assumption).
* **P**: placeholder awaiting data.
* **S**: statistical convention.

**Test legend:**
* **ens:x**: structural-ensemble variant x.
* **GSA**: global sensitivity analysis on sampled CVs.
* **VOI**: value of information.
* **CV**: sampled with the stated CV.

**Optional processes.** Assumptions marked *Optional* belong to processes that are off in the baseline because their strength cannot be measured from available data or their form lacks strong theoretical support (Model Description, Section 2). They do not affect baseline results; each is tested as a separate optional-process variant. White-noise process error (`process_sd`, part of A24) and fixed immigration (`immigration_t`, pelagics) are also off (`process_error`, `process_immigration`).

## A. Model structure

| ID | Assumption | Value / form | Basis | Type | Tested / replaced by |
|---|---|---|---|---|---|
| A1 | Energy moves through four trophic-level pools per pathway (benthic, pelagic) in annual steps with monthly biomass sub-steps | Lindeman pools; 12 sub-steps | Lindeman (1942); SEDAR103-DW-20 | T | Standard trophic-transfer abstraction; not varied |
| A2 | A pool is shared among consumers in proportion to biomass-weighted demand × diet × habitat preference (no predator functional response) | $w_i D_{ik} \pi_{ih}$ | Ecopath-style mass balance (Christensen & Walters 2004) | T/E | GSA on partitions; partition CV 0.5–1.0 |
| A3 | Trophic transfer efficiency is constant within a pathway | 0.15 ± 20% | SEDAR103-DW-20 default; global mean ≈ 0.10 (Pauly & Christensen 1995) | L | CV; ens: tte_0.10, tte_0.20 |
| A4 | Only a fraction of net primary production enters the grazing/detrital food web used by fished groups | 0.20–0.50 by habitat | Expert judgement, informed by Ecopath detritus flows | E | CV 0.3; ens: fwf_low, fwf_high; VOI |
| A5 | Unfished biomass turns over at natural mortality, so K = P/M | — | Equilibrium P/B = Z, and Z = M when unfished (Allen 1971) | T | ens: gulland_PB (original P/B form) |
| A6 | Sustainable yield cap MMSY = x·M·K | x from per-recruit theory (0.17–0.32) | Gulland (1971); Beddington & Cooke (1983); Zhou et al. (2012) | T/D | CV on x; ens: gulland_PB, x_msy_low |
| A7 | Surplus production is Pella–Tomlinson with B_MSY/K equal to the per-recruit B_MSY/B₀ | 0.29–0.38 | Pella & Tomlinson (1969); Fletcher (1978); per-recruit analysis | T/D | ens: schaefer_shape |
| A8 | Stock–recruitment steepness for the x prior | h ~ N(0.75, 0.1) | Below the meta-analytic centre for demersal fishes (≈ 0.8; Shertzer & Conn 2012). Chosen as a precaution. | E/L | Carried into x_msy CV |
| A9 | Trap retention length (knife-edge-like logistic) | L50 = 15 cm TL (≤ 0.6 L∞), CV 0.3; lobster 8.9 cm CL (legal minimum) | Expert judgement for 1.5–2 in. mesh; USVI lobster size limit | E/P | Data need G8 |
| A10 | Maturity length from L∞ | Lm = 10^(0.8979 log L∞ − 0.0782) | Froese & Binohlan (2000) | L | — |
| A11 | Spiny lobster recruitment is mostly imported **[Optional; off in the baseline: `process_open_recruitment`]** | φ = 0.8 ± 25% | Kough, Paris & Butler (2013) | L/P | ens: closed_population; data need G1 |
| A12 | The open-recruitment component relaxes to K at rate 2xM, so its yield at F = 2xM equals x·M·K **[Optional; off in the baseline: `process_open_recruitment`]** | — | Model construction: keeps one reference-point definition. It understates an open population's MSY, which is conservative. | E | ens: closed_population |
| A13 | Capacity scales with nursery-habitat area × quality **[Optional; off in the baseline: `process_nursery`]** | elasticity ν = 0.2–0.5 | Nagelkerken et al. (2002); Mumby et al. (2004); Adams et al. (2006). Magnitudes are expert judgement. | E/P | ens: no_nursery; data need G3 |
| A14 | Capacity scales with structural refuge (coral cover) **[Optional; off in the baseline: `process_habitat_refuge`]** | ρ = 0–0.7 | Expert judgement | E | GSA; data need C8 |
| A15 | Relative habitat preferences | 0–1 matrix, CV 0.2 | Expert judgement from habitat descriptions (Randall 1967; FishBase/SeaLifeBase) | E | `pref_cv`; data need C7 |
| A16 | Coral recovery scales with herbivore grazing (projections only, capped at 2×) **[Optional; off in the baseline: `process_herbivory_feedback`]** | γ = 1 ± 50% | Mumby et al. (2006, 2007). Magnitude is expert judgement. | E/P | ens: no_herbivory_feedback; data need G4 |
| A17 | Coral cover dynamics **[Optional; off in the baseline: `process_coral_dynamics`]** | growth 0.10 ± 30% yr⁻¹, cap 0.30, bleaching 3% per DHW above 4 °C-weeks | Literature-typical Caribbean values. Coral cover is observed in all historical years, so this matters only in projections. | L/E | CV; scenarios |
| A18 | Thermal responses follow AquaMaps temperature-preference curves (realized niche, not physiology) | Gaussian; σ = (max − min)/2 | FishBase / SeaLifeBase AquaMaps fields | D/E | ens: no_thermal |
| A19 | Lionfish reduce K of small-prey groups (−10%) and mesopredators (−5%) at full invasion **[Optional; off in the baseline: `process_placeholder_env`]** | timeline 2009–2012 | Albins & Hixon (2008); Green et al. (2012); Albins (2013); Schofield (2010). Magnitudes are expert judgement. | E/P | ens: no_lionfish_sargassum; data need G6 |
| A20 | Sargassum degrades nursery groups (−3% K per index unit) and benefits pelagics (+3%) **[Optional; off in the baseline: `process_placeholder_env`]** | AFAI index 2016–2024; 2011–2015 relative magnitudes | Index: data (Hu et al. 2015; AOML ERDDAP). Effects: van Tussenbroek et al. (2017); Casazza & Ross (2008). Magnitudes and pre-2016 values are placeholders. | D/E/P | ens: no_lionfish_sargassum; data need G7 |
| A21 | Seagrass and macroalgae production scale with bottom light from Kd490 | depths 4 m / 8 m; elasticity 1; held at 1 before 1998 | Kd(PAR) from Morel et al. (2007); light limitation (Duarte 1991). Depths and elasticity are assumptions. | D/E | Effect ±2%; not varied |
| A22 | Stressor effects combine multiplicatively | — | Multiplicative null model | E | Recommended interaction variant |
| A23 | Last year's catch is removed from the trophic-level pool it fed on (bottom-up fishing feedback only) | — | SEDAR103-DW-20 | T/E | Earlier ensemble: < 0.1% effect on trap groups |
| A24 | Inter-annual variability comes from AR(1) recruitment deviations, scaled by min(1, M), plus a small white-noise process error | σ_R 0.6, ρ 0.4; residual process SD 0.05 | Thorson et al. (2014) meta-analysis; recruitment replacing natural deaths | L/S | Sobol' factor `recruitment_variability`; held-out CPUE and NCRMP 2021 |
| A28 | Recruitment deviations are conditioned on survey trends through a linear-Gaussian approximation, with availability SD 0.2 added to survey error | linearized impulse responses; within-series contrasts | Kalman-type conditioning; exact for small deviations | S | Unit test recovers known deviations; held-out validation |
| A25 | Deeper-shelf (30–100 m) production is light-limited | NPP from Kd(PAR), PAR and a tanh P–I curve, CV 0.6 | Morel et al. (2007); ETOPO 2022 | D/E | CV |
| A26 | Benthic NPP rates transferred from Caribbean (and, for the reef range, Indian Ocean) studies | see habitats.csv | Adey & Steneck (1985, St. Croix); Naumann et al. (2013); Juman (2005); Wanders (1976); Gattuso et al. (1998); Nair & Pillai (1972) | L | CV 0.3–0.6; VOI; data need D2 |
| A27 | Carbon-to-wet-weight conversion | 9 ± 10% | Pauly & Christensen (1995) | L | CV |

## B. Fishery and observation processes

| ID | Assumption | Value / form | Basis | Type | Tested / replaced by |
|---|---|---|---|---|---|
| B1 | Reported landings understate removals by a constant factor | 1.49 ± 32% | STT/STJ expansion factors 1983–2002 (SEDAR80-RD17, Valle-Esquivel & Díaz 2004); assumed constant after 2002 | D/E | CV; Sobol' factor `landings`; data need A3 |
| B2 | Landings and effort records have lognormal observation error | CV 0.2 / 0.1 | Expert judgement for self-reported trip tickets | E | CV |
| B3 | Catchability is constant and estimated from the last 3 historical years; projected F = qE | — | Standard effort-driven projection | S/E | MSE robustness |
| B4 | No-take areas remove a fixed share of each habitat from fishing. Historical catch is capped at 90% of fishable biomass per month, implicitly allowing spillover. | from the NCRMP sample frame | Buck Island Reef NM is all no-take (data). The no-take share of the East End Marine Park is assumed to be 0.3. | D/E | Scenario MPA_expansion; data need G2 |
| B5 | Derelict traps keep fishing **[Optional; off in the baseline: `process_ghost_fishing`]** | efficiency 0.2 ± 50%; half-life 1.5 yr; chronic loss 10% yr⁻¹; storm losses from disturbance templates | Chronic loss: Clark et al. (2012) data. Ghost fishing observed: Renchen et al. (2010); Arthur et al. (2014). Efficiency and half-life are placeholders. | D/P | ens: no_ghost_fishing; data need G5 |
| B6 | Fishery-dependent CPUE has catchability creep, and CPUE may be hyperstable | creep 2% yr⁻¹; β = 1 | Palomares & Pauly (2019); Harley et al. (2001) | L/E | Data need G9 |
| B7 | Initial (1983) depletion | B/K = 0.4–0.8 by group, CV 0.2–0.3 | Expert judgement | E | GSA; data need C10 |
| B8 | Hurricane losses (NPP, coral, traps, lobster production) and recovery half-lives **[Optional; off in the baseline: `process_disturbances`]** | 25% / 15% / 60% / …, half-lives 1.5–2 yr; intensity CV 0.3; common loss multiplier CV 0.5 | Placeholders; intensity from HURDAT2 data | P/D | CV; data need E2 |
| B9 | Effort responds to catch rate only in the Open_access_effort scenario | elasticity 0.5 | Smith (1969) | T/E | Scenario |

## C. Calibration and statistics

| ID | Assumption | Value / form | Basis | Type | Tested / replaced by |
|---|---|---|---|---|---|
| C1 | **An equilibrium MSY proxy from an assessment is treated as an observation of MMSY** (2022–2024 mean) with lognormal CV 0.25 | spiny lobster 129,918 lb (SEDAR 91, St. Thomas/St. John). Queen triggerfish has no equilibrium proxy: the STT/STJ SAR (2024) reports OFLs only, because the stock is not at equilibrium | An equilibrium MSY proxy differs from an OFL (F_MSY × current biomass). The queen triggerfish OFLs (283,918 lb in 2024; 193,378 lb in 2025) are kept for comparison only. | S/E | Leave-one-benchmark-out validation; `data_influence()` |
| C2 | Historical landings must be supportable (stock-reduction logic) | penalty on the largest annual shortfall, CV 0.25 | Kimura & Tagart (1982); Walters et al. (2006); Martell & Froese (2013) | T | Self-test; feasibility diagnostics |
| C3 | Only trap-fishery groups, the assessed stocks and queen conch constrain calibration; others are carried but not calibrated | 13 trap groups + queen conch | Project scope | E | Reported as "Outside focus (uncalibrated)" |
| C4 | 1980s Opitz (1996) Ecopath biomasses, scaled by the mass-balance factor 0.239, centre the 1983 partition priors | lognormal CV 0.5 (1.0 where weak) | Opitz (1996) | L/E | Wide CVs; VOI; data need C1 |
| C5 | Group P/B is the geometric mean of Opitz (1996) P/B and FishBase M | CV = max(0.25, \|log ratio\| / 2) | Opitz (1996); Then et al. (2015) | L | CV |
| C6 | The posterior is represented by importance-weighted prior draws | adaptive factorized proposals; Pareto smoothing, or truncation when k ≥ 0.7 | Owen & Zhou (2000); Vehtari et al. (2024); Ionides (2008) | S | ESS, Pareto k and raw ESS reported |
| C7 | Reference period and management percentile | 2022–2024; P* = 0.40 | SEDAR103-DW-20 example | E | Settings |
| C8 | Status thresholds | overfished if B < 0.5 B_MSY; Ryther ≈ 1 (3 extreme) t km⁻² yr⁻¹; Fogarty 0.22–0.92‰ | MSST proxy; Link & Watson (2019) | L | — |
| C9 | Fishery-dependent CPUE (QT, lobster) and the standardized QT survey index are held out (role = validate), not fitted | — | Hyperstability and creep make CPUE a weak abundance index; holding it out allows an honest validation | S | Out-of-sample validation |
| C10 | **NCRMP absolute biomass anchors the energy partition of surveyed groups** (2015–2019; 2021 held out) | detectability q ~ lognormal(habitat-use share on the survey frame, CV 0.5) | Stratified estimator (Cochran 1977). The detectability prior (share of habitat use on reef and pavement, full detectability within the frame) is an assumption. | D/E | Sobol' factor `biomass_surveys`; 2021 validation; residual misfit penalized (SD 0.1) |
| C11 | The 2017 NCRMP survey uses the 2019 sample frame (NTOT) | — | The 2017 data package has no NTOT table | E | Small effect: frames differ by < 2% (2015 231.5 km², 2019 and 2021 235.3 km²) |
| C12 | Landings composition before 2012 equals the 2012–2016 species-group shares. Totals for 1983–1997 come from expansion-report totals; non-monitored groups after 2019 equal their 2016–2019 mean. | — | No species-level public landings before 2012 (except QT and lobster) | E | Sobol' factor `landings`; data need A1 |
| C13 | Gear split of reef-fish landings (other than QT and lobster) | expert shares by group, carried over from the St. Croix case study | No public gear split by species group for STT/STJ | E | Data need A1 |
| C14 | Queen conch landings are cleaned meat from 2004 and are converted to soft-tissue (uncleaned meat) weight by ×1.5 | CV 0.15 | SEDAR 14 (cleaned → uncleaned 1.5); DPNR 3 cleaned or 2 uncleaned meats per lb. Some landings are still reported uncleaned (Regulatory Amendment 2, 2013). | D/E | Sobol' factor `landings` |
| C15 | Queen conch is an unharvested, uncalibrated group in St. Thomas/St. John | harvest_allowed = FALSE; no survey anchor | Harvest is prohibited in STT/STJ federal waters (NOAA ACL monitoring, STT/STJ FMP). The only USVI conch density survey (Doerr & Hill 2018) covered northeastern St. Croix, so it is not used. | D | Data need: STT/STJ conch survey |
| C16 | Queen conch reproduction is depensatory: surplus production is scaled by min(1, (B/K)/θ) (linear decline below the critical biomass; the earlier sigmoid form cut production at B_MSY) **[Optional; off in the baseline: `process_allee`]** | θ = 0.2 K, CV 0.5 | Mating ceases below ~50 adults ha⁻¹ (Stoner & Ray-Culp 2000). θ as a fraction of K is an assumption. | L/E | Allee option; data need |
| C17 | Spiny lobster absolute scale is calibrated to the SEDAR 91 St. Thomas/St. John MSY proxy | 129,918 lb whole weight (58.93 t), CV 0.25 | SEDAR 91 STT/STJ SAR (2025) Table 8.4. No fishery-independent lobster index was accepted. | S/E | Leave-one-benchmark-out |

## D. Decision tools

| ID | Assumption | Value / form | Basis | Type |
|---|---|---|---|---|
| D1 | Catch-only comparator: Schaefer dynamics; resilience range from M; start depletion 0.5–0.9; end depletion 0.2–0.8 | — | Martell & Froese (2013); Froese et al. (2017) defaults | L/E |
| D2 | Value of information uses first-order (main-effect) variance shares; interactions are ignored | 20 quantile bins, bias-corrected | Saltelli et al. (2008); Oakley & O'Hagan (2004) | S |
| D5 | Sobol' indices are computed over the prior (with survey anchoring) for grouped factors, one per data source; outputs are log MMSY | N base samples × (20 + 2) runs; bootstrap intervals | Saltelli et al. (2010); Jansen (1999); Jacques et al. (2006). Grouping inputs by data source is a modelling choice. | S |
| D3 | MSE assessment error and decision rules | MMSY CV 0.3 (and a +50% bias case); every 3 years; ±25% change cap; P* = 0.4 | Expert judgement; typical of data-limited MSE | E |
| D4 | MSE operating models are the SIR-retained draws under the Baseline scenario | 150 draws | — | S |

## Where assumptions are stated

* **Input files:** every row has `data_status` (derived / published / API / PLACEHOLDER / ASSUMPTION) and `reference`. `settings.csv` notes label ASSUMPTION and PLACEHOLDER values.
* **Placeholders to replace:** [Data Needs](data_needs.md) (A1–G9).
* **Process-level rationale and gaps:** [Ecological Review](ecological_review.md).
* **Equations:** [Model Description](model_description.md).
