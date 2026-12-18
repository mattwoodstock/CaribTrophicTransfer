# Review Readiness: Anticipated CIE Critiques and Responses

This page anticipates the questions a Center for Independent Experts (CIE) panel is likely to ask of CaribTTM and the St. Thomas trap case study. For each, it gives the response, the evidence (file or figure in `Projects/StThomas_Trap/output/`), and what remains open. Numbers come from the main run with public St. Croix data (18,000 prior draws, ESS 178), the formal Sobol' analysis (6,600 evaluations) and the 14-variant structural ensemble.

**Status legend:** ✅ addressed with evidence · ◐ addressed, but depends on a flagged assumption · ⬜ open (needs data)

## 1. Scope and purpose

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 1.1 | "What decision does this model inform?" | It provides group-, guild- and gear-level MMSY distributions, P* targets and effort ceilings that feed a stochastic production frontier (SPF) built by collaborators. It does not set ACLs directly. | `spf_*.csv`; [Model Description](model_description.md) | ✅ |
| 1.2 | "Effort is spread over groups the fishery doesn't catch." | Calibration effort targets the trap fishery: 13 groups with ≥ 25% of landings from traps, plus the two assessed stocks (`sir_feasibility_groups = trap`). Five non-trap groups stay in the food web but are labelled *Outside focus (uncalibrated)* and cannot be choke groups. | `spf_group_reference_points.csv` (`calibrated` column) | ✅ |

## 2. Model structure

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 2.1 | "MMSY = x·P/B·K is a strong assumption." | Replaced by MMSY = x·M·K on natural mortality, with group-specific x (0.17–0.32) and Pella–Tomlinson shape (B_MSY/K 0.29–0.38) from a per-recruit analysis of FishBase/SEDAR traits (Beddington & Cooke 1983; Zhou et al. 2012). The original form is kept as structural variant `gulland_PB`. | `data-raw/life_history/xmsy_priors.csv`; Assumptions A5–A10 | ✅ |
| 2.2 | "Trophic transfer efficiency is unknown." | TTE is sampled (0.15 ± 20%) and tested at 0.10 and 0.20 in the ensemble. In the Sobol' analysis its total-order index on total MMSY is 0.05; it matters for the unsurveyed units (lobster 0.12, yellowtail 0.30, deepwater snappers 0.25, jacks 0.34), because survey anchoring fixes the biomass of the surveyed groups. | `structural_ensemble_by_variant.csv`, `fig15` | ✅ |
| 2.3 | "Does the energy budget conserve mass?" | Demand is partitioned as w·D·pref, so production summed over consumers equals TTE × E. Unit tests check conservation. | `tests/testthat/test-core.R` | ✅ |
| 2.4 | "Results hinge on one structural choice." | Nine structural variants, each calibrated separately (ESS 4–12), are pooled with equal weight; nine optional-process variants are reported separately. Between-variant CV of MMSY: queen triggerfish 0.13, lobster 0.19, grunts 0.29, Parrotfish 2 0.61, shallow snappers 0.65. Lobster catch is 0.65–1.03 of MMSY in every variant. Most of the spread comes from the original Gulland form and from transfer efficiency. | `structural_ensemble_pooled.csv`, `fig15` | ✅ |
| 2.5 | "Do the added ecological processes drive the answer?" | Each one can be switched off (ensemble). Nursery, herbivory, ghost fishing, lionfish/*Sargassum* and production shape each change trap-group MMSY by less than 25%. A closed lobster population leaves lobster MMSY unchanged, because its MSY proxy re-scales it. Herbivory acts only in projections. | `structural_ensemble_by_variant.csv` | ✅ |
| 2.6 | "The unmapped deeper shelf inflates production." | The NCCOS "Unknown" class (388 km²) was mostly off-shelf. It was replaced by 41.4 km² at 30–100 m from ETOPO 2022, with light-limited NPP (Morel 2007 Kd–PAR, tanh P–I) and CV 0.6. | `acquired/`; [Data Acquisition](data_acquisition.md) | ✅ |

## 3. Priors and inputs

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 3.1 | "Biomass and P/B priors are expert guesses." | For 12 trap groups, biomass is now anchored on NCRMP stratified survey biomass for St. Thomas/St. John (2013–2019) with a detectability prior. For the rest it is derived from the Opitz (1996) Ecopath model × mass-balance factor 0.239. P/B combines Opitz with FishBase M (Then et al. 2015). Queen triggerfish life history is from the 2024 STT/STJ SAR. | `data-raw/ncrmp/`, `data-raw/build_priors_from_opitz.R`, `data-raw/fishbase/` | ◐ |
| 3.2 | "Input uncertainty is ignored." | Every input CV and observation error is sampled: habitat areas, NPP, food-web fraction, TTE, P/B, partition, diet preference, covariates, landings, effort, expansion factor, hurricane intensity and losses, and coral growth. | `R/parameters.R`; [Input Dictionary](input_dictionary.md) | ✅ |
| 3.3 | "Landings and effort are synthetic." | No longer. They are published for St. Thomas/St. John: lobster by gear 1975–2023 (SEDAR91-DW-08), queen triggerfish and all-species landings by gear 2000–2019 (SEDAR80-WP-10), every FMP unit 2012–2024 (NOAA ACL monitoring), and the expansion factor 1.49 ± 32% (SEDAR80-RD17). Pre-2012 unit composition and reef-fish gear splits (carried over from St. Croix) are assumptions, flagged row by row. `data/input_inventory.xlsx` lists what is public and what is still to gather. In the Sobol' analysis landings have S_T 0.29 for boxfishes, 0.14 for porgies, 0.12 for queen triggerfish and ≤ 0.06 elsewhere. | `data-raw/public_fishery/`; [Data Requirements](data_requirements.md) | ◐ |
| 3.4 | "Environmental data are ad hoc." | They are acquired reproducibly from public APIs (CRW, Pathfinder, OC-CCI, VGPM ensemble, CMIP6, NCCOS, HURDAT2, ETOPO), with spatial SD carried as observation error. Users can override any value. | `data_sources.csv`, `acquired/` | ✅ |

## 4. Calibration and identifiability

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 4.1 | "SIR weights are degenerate." | With 12 absolute NCRMP series as likelihood terms, ESS was 1–2. Survey-anchored partitioning solves each surveyed group's partition inside every draw, carrying survey sampling error and detectability, and the residual misfit is penalized. Recruitment deviations are conditioned on survey trends by an exact Gaussian update, with the marginal likelihood in the weights. Final St. Thomas run: 18,000 draws, raw ESS 30, Pareto k̂ = 7.0, so the weights were truncated: ESS 89, 158 unique draws, largest weight 1.5%. Medians are usable; the tails rest on few draws, so a longer run is recommended before management use. | `sir_diagnostics_summary.csv`, `fig08` | ◐ |
| 4.2 | "Are the posteriors just the priors?" | Posterior shrinkage is reported for every sampled parameter. GSA shows each group's own partition explains most MMSY variance (SRRC ≈ 0.6), which is the parameter the data update. | `posterior_shrinkage.csv`, `global_sensitivity.csv` | ✅ |
| 4.3 | "Can the method recover known truth?" | Simulation self-test (100 replicates; truths drawn from the prior; simulate, then refit): 90% coverage 0.84–0.97; median bias within ±11% except surgeonfishes (+33%), squirrelfishes (−23%) and goatfishes (−18%). A unit test recovers known recruitment deviations from a trend index (correlation > 0.6). | `self_test_summary.csv`; `tests/testthat/test-recruitment.R` | ✅ |
| 4.4 | "Everything is calibrated, so nothing is validated." | Data are split by role. NCRMP 2013–2019 anchor biomass, and they condition the recruitment deviations together with the QT visual-survey index (2002–2019). NCRMP 2021 and both fishery-dependent CPUE series are held out. The lobster MSY proxy is calibrated but tested by leave-one-benchmark-out. A retrospective peel (`retrospective_peel()`) is available. | `R/validation.R` | ✅ |

## 5. Out-of-sample validation

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 5.1 | "Does the model predict data it didn't see?" | NCRMP 2021 biomass: 12 of 13 groups inside the 90% interval; boxfishes are far outside. Leave-one-benchmark-out: lobster proxy predicted 219k lb (90% 104–640k) vs 130k: **inside**. Queen triggerfish has no equilibrium proxy; its model MMSY (209k) lies between the 2025 and 2024 OFLs (193k and 284k). An independent catch-only analysis gives queen triggerfish 114k and lobster 191k lb. | `validation_*.csv`, `method_comparison_catch_only.csv`, `fig12`, `fig13`, `fig16` | ◐ |
| 5.2 | "Why are boxfishes outside the 2021 survey interval?" | Boxfish landings (about 7,500 lb yr⁻¹ expanded) are large for their NCRMP biomass. The catch-feasibility constraint raises modelled biomass well above the survey. Either the landings include species or areas the survey misses, or NCRMP under-detects boxfishes. Species-level landings and a detectability calibration would resolve it. | `validation_out_of_sample.csv`, `data_influence.csv` | ⬜ |
| 5.3 | "Held-out index skill? Is the model dynamic between years?" | Before the recruitment component, the model damped inter-annual change: capacity varied, but biomass relaxed toward it slowly. AR(1) recruitment deviations scaled by M, conditioned on survey trends, For St. Thomas/St. John, held-out lobster CPUE (1990–2023) is well predicted (anomaly correlation 0.77, MASE 0.67). Held-out queen triggerfish CPUE is reproduced in level but not in its year-to-year changes (correlation −0.43, MASE 2.0); nominal CPUE is probably hyperstable. | `validation_out_of_sample.csv`, `fig12` | ◐ |

## 6. Sensitivity and robustness

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 6.1 | "Which inputs matter?" | Formal Sobol' analysis by data source (19 factors, 8,400 evaluations, bootstrap intervals). Total-order indices for total trap MMSY: life history (M, x, B_MSY/K) 0.51, recruitment variability in the survey years 0.36, survey biomass and detectability 0.26, every other source ≤ 0.014. Per-unit indices and posterior leave-one-source-out influence are in Data Requirements. | `sobol_indices.csv`, `data_influence.csv`, `fig19`; [Data Requirements](data_requirements.md) | ✅ |
| 6.2 | "Thermal response is speculative." | AquaMaps realized-niche curves from FishBase and SeaLifeBase. Removing thermal effects raises surgeonfish MMSY 87%, lobster, queen triggerfish and shallow snappers 16%, and lowers grunts 63% (total focus MMSY +14%). In the Sobol' analysis the environment factor has S_T 0.004 on total reference-year MMSY. Magnitudes remain an assumption (A18). | ensemble `no_thermal`; `sobol_indices.csv` | ◐ |
| 6.3 | "How much did the theory changes matter?" | The original SEDAR103-DW-20 form (`gulland_PB`) gives 2.2× the total focus MMSY: shallow snappers 3.1×, Parrotfish 2 2.9×, groupers 2.0×, but lobster 0.68× and queen triggerfish 1.0× (ESS 6). The theory-consistent form is used throughout. | ensemble `gulland_PB` | ✅ |

## 7. Ecosystem context and management use

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 7.1 | "Is the ecosystem overfished overall?" | Ryther index 0.18–0.19 t km⁻² yr⁻¹ (below the practical limit of ~1; Link & Watson 2019). Fogarty 0.18–0.19‰ (below the 0.22–0.92‰ caution band), 2022–2024. | `ecosystem_overfishing_indices.csv`, `fig14` | ✅ |
| 7.2 | "Which gear is limiting, and on what?" | Median ceilings: traps 2.23× and hook-and-line 2.36× current effort (choke: porgies, 69–77% of draws), dive 3.22× (lobster, 47%). P(overfishing) at current catch < 0.04 for every calibrated group. The earlier placeholder result (hogfish choking traps at current effort) does not hold with real landings. | `spf_gear_effort_ceilings.csv`, `fig07` | ◐ |
| 7.3 | "Projections under change? Do management rules work?" | By 2043–2045, SSP5-8.5 cuts MMSY by about 13–46% (lobster −23%, Parrotfish 2 −46%). Open-access effort raises P(overfishing) to 0.15 for lobster and 0.05–0.07 for queen triggerfish and shallow snappers. Closed-loop MSE: against a fixed 0.5 B_MSY, P(any focus group overfished) is 0.55 under every procedure, driven by recruitment dips of barely fished groups. Against a dynamic B₀ (same stock unfished under the same recruitment), it is 0.11 under every procedure. The ceiling rule doubles catch at no added risk; a biased assessment raises effort to 3.1×. | `spf_scenario_reference_points.csv`, `mse_performance*.csv`, `fig03`, `fig18` | ◐ |
| 7.4 | "Status labels for uncalibrated groups?" | No status is assigned to them: they are reported as *Outside focus (uncalibrated)*. | `spf_group_reference_points.csv` | ✅ |

## 8. Reproducibility

| # | Likely critique | Response | Evidence | Status |
|---|---|---|---|---|
| 8.1 | "Can results be reproduced?" | It is an R package with unit tests (0 failures). Per-draw RNG streams make parallel runs reproducible. Report tables, including the technical memorandum, are generated from outputs. | `tests/`, `docs/technical_memo/build_memo.R` | ✅ |
| 8.2 | "Data provenance?" | Every input row carries `data_status` and `reference`. API pulls are committed in `acquired/`, with source metadata. | `stthomas_input_values.md` | ✅ |

## Open items before review

1. Calibrate NCRMP detectability (diver–trap or video comparison) and survey the 30–100 m shelf. This is the largest source of MMSY variance and the likely cause of the queen triggerfish scale mismatch.
2. Obtain lobster, conch and deepwater-snapper biomass surveys.
3. Enter confidential species-level landings by gear (SEFSC CCL) to replace the pre-2012 composition reconstruction.
4. Add St. Thomas/St. John otolith ages and TIP lengths for natural mortality, growth and selectivity.
5. Adopt a status criterion for management advice that separates fishing from natural variability (dynamic B₀ or smoothed status), and investigate the operating models in which shallow snappers, angelfishes and porgies are depleted by the reconstructed historical landings.
7. Rerun the structural ensemble with the recruitment component (it predates it).
6. Replace the process-magnitude placeholders (nursery, herbivory, lionfish, *Sargassum*, ghost fishing, hurricane losses) through structured expert elicitation and fishers' knowledge.
