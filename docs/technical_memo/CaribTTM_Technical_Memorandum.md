---
title: "CaribTTM: A Habitat-Resolved Trophic Transfer Model for Multispecies Sustainable Yield in U.S. Caribbean Fisheries"
subtitle: "Model description, data, uncertainty and validation, with application to the St. Croix trap fishery"
author: "Technical Memorandum: draft for internal and Center for Independent Experts review"
date: "Draft of November 2026"
lang: en-US
---

**Suggested citation.** [Authors]. 2026. CaribTTM: a habitat-resolved trophic transfer model for multispecies sustainable yield in U.S. Caribbean fisheries. Model description, data, uncertainty and validation, with application to the St. Croix trap fishery. Draft technical memorandum, SEDAR 103 supporting document.

**Status of this document.** This is a working draft. The model structure, data pipeline, uncertainty framework and diagnostics are complete and tested. The St. Croix application now uses public fishery and survey data:

* landings, effort and the expansion factor from SEDAR documents and NOAA ACL monitoring;
* NCRMP reef-fish and benthic surveys;
* equilibrium MSY proxies from the assessments.

The remaining assumptions are flagged in the input files and listed in Section 13 and Appendix B: pre-2012 landings composition, reef-fish gear splits, survey detectability and several ecological process magnitudes. A formal sensitivity analysis ranks the data sources (Section 10; Appendix F). **The results are not management advice.**

**Revision: simpler baseline (December 2026).** Processes whose strength cannot be measured from data available for the U.S. Caribbean, or whose form lacks strong theoretical support, are now optional and off by default (`process_*` settings): depensation (queen conch Allee effect), open recruitment, nursery dependence, habitat refuge and coral-cover dynamics, the herbivory–coral feedback, ghost fishing, hurricane disturbance losses, fixed immigration, white-noise process error, and the lionfish, *Sargassum* and pelagic-NPP responses. The depensation form was also corrected: production is now multiplied by min(1, (B/K)/θ), which acts only below the critical biomass; the earlier sigmoid form cut production by about 25% at B_MSY. Where this memorandum describes these processes or reports results that include them, the descriptions apply when the process is switched on; results will be regenerated with the simpler baseline (see Model Description, Section 2).

**Reproducibility.** The tables in this memorandum are generated from the project input files and the model outputs by `docs/technical_memo/build_memo.R`. Text and numbers therefore come from the same model run. The run reported here took 193.7 min.

# Abstract {-}

Island-based fishery management in the U.S. Caribbean must set catch limits for dozens of species complexes that are rarely assessed, caught together by non-selective gears, and supported by coral reef, seagrass, mangrove and pelagic habitats that are changing quickly. CaribTTM provides one component of the SEDAR 103 integrated trophic frontier framework. It estimates the energetically supported, multispecies maximum sustainable yield (MMSY) of every functional group, guild and gear. The estimates hold under prevailing oceanographic, habitat, disturbance and fishery conditions, and the model produces the inputs a stochastic production frontier (SPF) needs to set effort ceilings.

The model works as follows:

* Habitat-specific net primary production (mapped area × production rate × water-clarity index) is routed through trophic-level energy pools with habitat-specific transfer efficiencies.
* Pool production is partitioned among consumers in proportion to biomass-weighted demand, diet and habitat preference.
* Production is converted to unfished biomass at natural mortality. Sustainable yield is capped at x·M·K, with group-specific x and production shape derived from per-recruit life-history theory.
* Annual biomass dynamics include:
  - historical landings with reporting expansion;
  - effort-driven projections;
  - open larval recruitment (spiny lobster);
  - nursery-habitat dependence;
  - herbivory feedback on coral recovery;
  - no-take areas;
  - ghost fishing by lost traps;
  - thermal performance;
  - lionfish and pelagic *Sargassum*;
  - hurricanes, bleaching and coral disease.
* Environmental and habitat data are acquired automatically from public application programming interfaces (APIs), with user override.
* Every input carries an uncertainty that is propagated by Monte Carlo.
* Draws are conditioned on assessment benchmarks and on the requirement that each stock could have supported its historical landings. Conditioning uses adaptive importance sampling with Pareto-smoothed or truncated weights.
* Robustness tools:
  - out-of-sample validation (held-out indices, leave-one-benchmark-out, retrospective peels);
  - a simulation self-test;
  - global sensitivity and value-of-information analyses;
  - a 14-variant structural ensemble;
  - an independent catch-only comparator;
  - closed-loop evaluation of SPF-style harvest rules.

The St. Croix trap fishery case study covers 1983–2045. It applies the model to 19 Fishery Management Plan complexes and 10 competitor groups across seven benthic habitats and the shelf pelagic zone. The 13 trap-relevant complexes and the two assessed stocks (spiny lobster, SEDAR 57; queen triggerfish, SEDAR 80) form the calibration focus.

# Executive summary {-}


**Purpose.** CaribTTM estimates how much yield each functional group, guild and gear in the St. Croix trap fishery can sustain, given:

* the primary production of the island's habitats;
* how efficiently that production moves up the food web;
* how it is shared among fished and unfished consumers;
* how warming, coral loss, hurricanes, invasive lionfish, *Sargassum* and fishing modify it.

Its outputs (group, guild and gear MMSY, effort ceilings and choke groups) are the biological inputs to the stochastic production frontier being developed for the SEDAR 103 trophic frontier framework.

**What was built.**

* **An R package** with:
  - a habitat-resolved energy budget;
  - theory-consistent population dynamics (natural-mortality basis, per-recruit priors for x and B_MSY/B₀, Pella–Tomlinson production);
  - ecological processes that theory and expert review require: open recruitment, nursery habitats, herbivory–coral feedback, no-take areas and ghost fishing;
  - automated acquisition of public data products, with user override.
* **Public fishery and survey data** in place of the earlier placeholders:
  - landings and effort by gear from SEDAR documents and NOAA annual-catch-limit monitoring;
  - the St. Croix reporting expansion factor (1.41 ± 32%);
  - NCRMP stratified biomass for 12 reef-fish groups, 2015–2021;
  - equilibrium MSY proxies from the lobster and queen triggerfish assessments.
* **Full uncertainty propagation.** NCRMP surveys anchor the energy partition of each surveyed group in every draw, and the survey trends condition annual recruitment deviations. Adaptive importance sampling then conditions on the assessment MSY proxies and on the feasibility of historical landings.
* **A review toolkit:**
  - a formal Sobol' sensitivity analysis by data source;
  - leave-one-source-out posterior influence;
  - out-of-sample validation against real held-out data;
  - a simulation self-test;
  - a 14-variant structural ensemble;
  - an independent catch-only comparator;
  - closed-loop management strategy evaluation.

**Main St. Croix findings.**

1. **Current catch is well below MMSY for every calibrated trap group.** Real landings are much lower than the earlier placeholders. All 13 calibrated groups are at about 1.6–3.1× B_MSY in 2022–2024, and the probability of overfishing at current catch is below 4% for all of them. Expanded catch of the 13 groups is about 91,000 lb yr⁻¹, against summed median MMSY of about 1.4 million lb.
2. **The assessed stocks are reproduced, but surveys and the queen triggerfish assessment disagree on scale.**
   * Lobster MMSY is 140,000 lb (90% 95,000–209,000) against its MSY proxy of 127,000.
   * Queen triggerfish MMSY is 28,000 lb (20,000–39,000) against 22,025.
   * Without its proxy, the survey-anchored model puts queen triggerfish at 69,000 lb, 3.1× the assessment. Survey detectability is the likely cause.
3. **The model now has realistic year-to-year dynamics.** AR(1) recruitment deviations, scaled by natural mortality, are conditioned in each draw on the NCRMP and queen triggerfish survey trends. On data the model did not see:
   * the correlation with held-out queen triggerfish CPUE rose from 0.59 to 0.80;
   * the error on the held-out 2021 NCRMP survey fell by about 8%.
4. **Effort could rise before any group binds.** The median effort ceilings are 2.2–2.4× current effort for traps and hook-and-line (choke: porgies, 69–77% of draws) and 3.2× for diving (choke: spiny lobster). Porgies are small and lightly surveyed, so this ceiling is the least certain.
5. **Climate is the largest projected stressor.** By 2043–2045 under SSP5-8.5, MMSY falls by about 46% for Parrotfish 2, 23% for spiny lobster, 21% for queen triggerfish and 13% for shallow snappers. Open-access effort raises the probability of overfishing of lobster to 0.15, and of shallow snappers and queen triggerfish to 0.05–0.07.
6. **Status must be judged against a dynamic baseline.** With realistic recruitment variability, barely fished short-lived groups dip below a fixed 0.5 B_MSY in some years even without fishing. In closed-loop simulation the static criterion flags 55% of futures under every procedure. Against a dynamic B₀ (the same stock unfished under the same recruitment and environment), the fishing-attributable risk is 11%, the same under every procedure.
7. **The ecosystem is not overfished** by Link & Watson's (2019) criteria. The Ryther index is 0.18–0.19 t km⁻² yr⁻¹ and the Fogarty ratio 0.18–0.19‰ in 2022–2024, both below their thresholds.
8. **What would most improve the estimates.** The formal Sobol' analysis ranks the data sources:
   * Fishery-independent surveys come first, through two routes: recruitment variability in the survey years (44% of the variance in total trap-fishery MMSY) and survey biomass level and detectability (36%).
   * Natural mortality (20%) and the per-recruit life history (9%) come next.
   * Benthic production and transfer efficiency matter for the units without surveys: lobster, deepwater snappers, yellowtail, jacks and pelagics.
   * In the calibrated posterior, the two assessment MSY proxies dominate their stocks.

   Sources by FMP unit, public and private, with each unit's sensitivity, are in *Data Requirements, Sources and Model Sensitivity*.

**Status.** The model, data pipeline and diagnostics are complete and tested. Every assumption is listed in a register with its basis and how it is tested. Remaining assumptions are flagged: pre-2012 landings composition, gear splits, survey detectability and expert-informed process magnitudes. The results are not yet management advice.



# Introduction

## Management context

Federal fisheries in the U.S. Caribbean are managed by the Caribbean Fishery Management Council (CFMC) under island-based Fishery Management Plans (FMPs) for Puerto Rico, St. Thomas/St. John and St. Croix. The St. Croix FMP took effect in 2022. Under these plans, annual catch limits (ACLs) are set for species complexes defined mostly by taxonomy and catch composition. Only a handful of stocks have full or data-limited assessments:

* Caribbean spiny lobster (SEDAR 57 and its update);
* queen triggerfish (SEDAR 80);
* yellowtail snapper and stoplight parrotfish in some islands.

Every other complex relies on landings-based catch limits. These limits do not account for the productive capacity of the ecosystem, for interactions among species caught together, or for changing environmental conditions.

SEDAR 103 develops an **integrated trophic frontier framework** to fill this gap (SEDAR103-DW-20). It has three linked steps:

1. A **trophic transfer model** estimates the multispecies maximum sustainable yield (MMSY) that the ecosystem's primary production can support for each functional group and guild.
2. A **stochastic production frontier** (SPF) relates landings to effort, gear and environmental inputs, and identifies the frontier of efficient production.
3. A **management framework** aligns harvest caps with ecological capacity through effort ceilings, choke-group constraints and harvest control rules.

This memorandum documents the first component, the CaribTTM package. It describes how the model was built for, and applied to, the St. Croix trap fishery. The SPF is being developed separately by collaborators, and CaribTTM provides it with tables of group, guild and gear MMSY and effort ceilings. The SPF itself is outside the scope of this memorandum.

## Why a trophic-transfer approach

Single-species assessment needs long, contrast-rich time series of catch and abundance. Most Caribbean complexes lack these. Ecosystem models such as Ecopath with Ecosim (Christensen & Walters 2004) represent food-web interactions explicitly, but they need detailed diet, consumption and biomass data for every group, and their yield estimates are sensitive to poorly known vulnerability parameters.

The trophic transfer approach sits between these extremes. It accepts that the absolute production of a reef system is bounded by:

* the primary production of its habitats;
* the efficiency with which that production is transferred up the food web.

It then asks how that bounded production is shared among exploited and unexploited consumers, and what fraction of each group's production can be harvested sustainably. Ecosystem-level fishing limits were developed on the same logic (Link & Watson 2019), and "energy-to-fish" approaches of this kind have been used to set ecosystem-level fishing caps elsewhere.

The approach is attractive for St. Croix for four reasons:

1. **Habitat data are good.** NOAA's National Centers for Coastal Ocean Science (NCCOS) benthic habitat map covers the shelf, and satellite products give the pelagic and deeper-shelf production.
2. **Two anchors exist.** The assessed lobster and queen triggerfish stocks fix the absolute scale.
3. **The gear is non-selective.** Fish and lobster traps catch dozens of species at once, so effort-based controls informed by multispecies caps fit the fishery better than species-by-species ACLs.
4. **Conditions are changing.** Coral loss, warming, hurricanes, invasive lionfish and *Sargassum* inundations are documented and can be represented as forcing on production, habitat quality and survival.

## Objectives of this work

The work had six objectives:

1. **Upgrade the model.** Extend the proof-of-concept TTM in SEDAR103-DW-20 so that it estimates group- and guild-level MMSY under prevailing perturbations and oceanographic, habitat and fisheries conditions, with defensible theory for each process.
2. **Automate data acquisition.** Acquire every input that has a public API automatically (sea-surface temperature, degree heating weeks, chlorophyll, water clarity, primary production, climate projections, habitat areas, bathymetry, hurricanes, species traits). The user must always be able to override.
3. **Propagate uncertainty.** Carry input and observation uncertainty through to outputs, and condition outputs on assessment benchmarks and on historical landings.
4. **Validate and stress-test the model** to the standard expected of a Center for Independent Experts (CIE) review: out-of-sample validation, simulation self-tests, sensitivity and structural uncertainty, independent comparators, and closed-loop management strategy evaluation.
5. **Apply the model to the St. Croix trap fishery** as a case study, from the start of the commercial landings series used in assessments (1983) to 2045, under climate, hurricane, disease, effort and management scenarios.
6. **Document everything** so that each parameter, process and assumption is traceable to data, literature or explicit expert judgement.

## Structure of this memorandum

* **Section 2** describes the study area and the fishery.
* **Sections 3–7** describe the model: overview, primary production, trophic transfer, carrying capacity and ecological modifiers, and population dynamics and reference points.
* **Section 8** describes the data and how each parameter was obtained.
* **Section 9** describes the uncertainty, calibration, validation and robustness methods.
* **Section 10** reports the St. Croix results.
* **Section 11** discusses them.
* **Sections 12 and 13** summarize the assumptions and the data needs.
* **Section 14** concludes.
* **Appendices:**
  - A: notation;
  - B: the assumptions register;
  - C: complete input tables;
  - D: the code and report review;
  - E: software and reproducibility.


# Study area and fishery

## The St. Croix insular shelf

St. Croix (17.7° N, 64.7° W) is the largest of the U.S. Virgin Islands. It sits on its own insular platform, separated from the Puerto Rico–Virgin Islands platform to the north by the Virgin Islands Basin, whose depths exceed 4,000 m. This isolation is why St. Croix is managed as a separate FMP unit. It also justifies treating the shelf as a closed energy system for resident reef species, while recognizing that larvae of many species (notably spiny lobster) arrive from upstream sources.

The model domain is the shelf bounded by 64.4–65.0° W and 17.6–17.95° N, which takes in:

* Lang Bank to the east;
* Buck Island Reef National Monument (BIRNM) to the northeast;
* the East End Marine Park (EEMP);
* the narrower north and south shelves.

**Benthic habitats** come from the NOAA NCCOS 2002 benthic habitat map of the U.S. Virgin Islands. The map is acquired through its ArcGIS REST service, and its detailed classes are aggregated into seven model habitats (Section 8):

* coral reef (≈42 km²);
* colonized pavement and other colonized hard bottom (≈192 km²);
* seagrass (≈59 km²);
* macroalgae (≈13 km²);
* sand and mud (≈13 km²);
* mangrove (≈1.3 km²);
* deeper shelf at 30–100 m (≈41 km²).

The deeper shelf is not resolved by the NCCOS map ("Unknown" class). An earlier configuration took its area as 388 km², which is mostly off-shelf water. It was re-derived from ETOPO 2022 bathymetry as the 30–100 m depth band, with light-limited production computed from satellite water clarity and surface irradiance (Section 4).

**The pelagic domain** is the shelf plus a ~10 km buffer (≈1,500 km²), the zone where trap and hook-and-line fishing takes place.

## Ecosystem change since 1983

The St. Croix reef ecosystem changed profoundly over the modelled period:

* **Coral cover** fell from roughly 20% or more in the early 1980s to about 3–5% by the 2020s. Causes include white-band disease, hurricanes (Hugo 1989, Marilyn 1995, Lenny 1999, Maria 2017), bleaching (notably 2005, 2023 and 2024, the highest degree-heating-week years in the Coral Reef Watch record) and, since 2021, stony coral tissue loss disease (SCTLD).
* **Sea-surface temperature** has risen by about 1–1.5 °C. Degree heating weeks reached record values in 2023–2024.
* **Lionfish** (*Pterois volitans/miles*) were first recorded in the U.S. Virgin Islands in 2008–2009 and were established by the early 2010s (Schofield 2010).
* **Pelagic *Sargassum*** inundations began in 2011 with the formation of the Great Atlantic *Sargassum* Belt (Gower et al. 2013; Wang et al. 2019). Record years in the satellite record are 2018 and 2021.

These changes alter primary production, habitat quality and the survival of reef-associated fishes. They are represented as model forcing (Section 6).

## The trap fishery

St. Croix's commercial fishery is small-scale and multigear. Fish traps (wire chevron and arrowhead traps) and lobster traps have historically dominated landings. Diving (free and SCUBA, spear and hand) and hook-and-line (bottom handline, rod and reel, and troll for pelagics) make up the rest.

Traps are non-selective and catch, among others:

* spiny lobster;
* queen triggerfish;
* parrotfishes;
* surgeonfishes;
* grunts;
* snappers;
* groupers;
* squirrelfishes;
* goatfishes;
* boxfishes;
* angelfishes;
* hogfish and other wrasses;
* porgies.

Hurricanes repeatedly destroyed large numbers of traps. Even in ordinary years, about 10% of traps are lost; in St. Thomas/St. John, about 650 of roughly 6,500 traps per year (Clark et al. 2012). Derelict traps continue to catch fish (Renchen et al. 2010; Arthur et al. 2014).

Management measures relevant to the trap fishery:

* complex-level ACLs;
* prohibition of harvest of the large parrotfishes (Parrotfish 1: midnight, blue and rainbow parrotfish);
* minimum sizes (e.g., spiny lobster carapace length);
* seasonal and area closures (e.g., the red hind closure on Lang Bank);
* no-take areas within BIRNM and the EEMP.

## Assessed stocks used as anchors

Two stocks have assessments whose equilibrium yield estimates anchor the model's absolute scale:

* **Caribbean spiny lobster** (*Panulirus argus*), St. Croix: MSY proxy 127,000 lb (SEDAR 57 update, SEDAR91-RD20); OFL 163,823 lb (Federal Register 2024-09227).
* **Queen triggerfish** (*Balistes vetula*), St. Croix: long-term yield at F_SPR40% of 22,025 lb (St. Croix QT SAR 2024); OFL 22,773 lb (CFMC Scientific and Statistical Committee, April 2024).

The calibration uses the equilibrium proxies; OFLs are kept for comparison. NCRMP reef-fish surveys (2015–2021) anchor the biomass of 12 further trap groups.

Published ACLs for other complexes are used only for comparison, not calibration, because ACLs include management buffers:

* Parrotfish 2;
* Snapper 1–3;
* queen conch;
* dolphinfish.

## Time frame

* **History:** 1983–2024. 1983 is the start of the commercial landings series used in SEDAR 80. Biomass is driven by reported landings expanded for under-reporting.
* **Reference years:** 2022–2024, for current reference points.
* **Projections:** 2025–2045, driven by effort under scenarios.


# Model overview

## Conceptual structure

CaribTTM is an annual, habitat-resolved, energy-budget model coupled to surplus-production dynamics for each functional group. Each year it follows a fixed sequence:

1. **Habitat state.** Mapped habitat areas and qualities are updated for the year. Coral cover is either observed or modelled (growth, bleaching, disease, hurricane loss, herbivory). Other habitats are modified by disturbance multipliers and scenario area trends.
2. **Primary production.** Each benthic habitat supplies net primary production (area × rate × annual index × quality effect), and the pelagic habitat supplies phytoplankton production. A habitat-specific food-web fraction enters the consumer food web, converted from carbon to wet weight.
3. **Trophic-level energy pools.** Production cascades through four trophic-level (TL) pools per pathway, benthic (B_TL1–4) and pelagic (P_TL1–4). Each step is multiplied by the transfer efficiency. The previous year's catch is removed from the pool at the trophic level where it was produced (fishing feedback).
4. **Partitioning.** Each pool's production is shared among the groups that feed on it. Shares are proportional to the group's demand weight, its diet fraction from that pool and its preference for that habitat.
5. **Carrying capacity.** Group production, multiplied by environmental and disturbance effects, is converted into unfished biomass (K = P/M). K is then modified by structural refuge (coral quality) and nursery habitat.
6. **Reference points.** MMSY = x·M·K, with x and the production shape from per-recruit life-history theory.
7. **Biomass dynamics.** Biomass is updated in monthly sub-steps under surplus production. Landings (historical) or effort (projections) set the catch. Other terms add open recruitment, ghost-fishing mortality and immigration, and annual process error is applied.
8. **Feedbacks.** Herbivore biomass sets coral recovery in the following year. Catch feeds back on the energy pools. Projected effort can respond to catch rate or to a management procedure.

The model is implemented as an R package (`CaribTTM`). It runs over Monte Carlo draws of every uncertain input and over a set of scenarios, and is conditioned on data by importance sampling (Section 9).

## Functional groups

The model distinguishes:

* **FMP groups:** 19 St. Croix FMP complexes or sub-complexes that are fished.
  - Parrotfish 1 is included as a harvest-prohibited group.
  - The 13 groups with at least 25% of landings from traps, plus the two assessed stocks, form the **calibration focus**.
  - The others (queen conch, yellowtail snapper, deepwater snappers, jacks and pelagics) are carried in the food web as energy competitors whose landings are removed, but they do not constrain calibration. They are reported as "Outside focus (uncalibrated)".
* **Non-fishery competitor groups:** 10 groups representing the rest of the consumer community, so that FMP groups do not receive energy that in reality supports other taxa:
  - benthic grazers;
  - benthic detritivores and filter feeders;
  - benthic predatory invertebrates;
  - small reef fishes;
  - other invertivore fishes;
  - other reef predators;
  - sharks;
  - small pelagics;
  - squids and pelagic predators;
  - zooplankton.

  Their biomasses and P/B ratios come mainly from the balanced Opitz (1996) Virgin Islands Ecopath model.

## Time structure and scenarios

The historical period (1983–2024) is driven by reported landings and the observed or acquired environmental series. The projection period (2025–2045) is driven by effort. Catchability is estimated in each draw from the last three historical years.

Scenarios modify drivers over the projection period:

* **Climate:** CMIP6 SSP2-4.5 and SSP5-8.5 SST and NPP projections with bleaching years.
* **Disturbance:** a major hurricane in 2030.
* **Effort:** trap effort +30%; trap effort −25%.
* **Disease:** continued SCTLD coral loss.
* **Combined stress.**
* **Management:** no-take area expansion; open-access effort dynamics; +50% dive effort, which tests the herbivory feedback.
* **Habitat:** loss of native seagrass to the invasive *Halophila stipulacea*.

## Outputs

For every draw, scenario, year and group, the model reports:

* biomass;
* carrying capacity (prevailing and unfished-ecosystem);
* production;
* MMSY (prevailing, and without fishing feedback);
* catch by gear;
* fishing mortality;
* the fishable fraction;
* the nursery index;
* ghost-fishing removals.

Summary tables for the SPF hand-off:

* group reference points: MMSY quantiles, OFL proxy = median, P* target = 40th percentile, B/B_MSY, P(overfishing), status;
* guild and complex aggregates;
* the gear targeting matrix;
* gear-specific MMSY;
* effort ceilings with choke groups;
* draw-level MMSY distributions;
* MMSY time series.

Ecosystem-level overfishing indices (Ryther and Fogarty; Link & Watson 2019) are also reported.


# Primary production and energy input

## Habitat-specific net primary production

For each habitat $h$ and year $t$, energy entering the consumer food web (t wet weight yr⁻¹) is

$$
P1_h(t) = A_h\,a_h(t)\;\cdot\;\text{NPP}_h\;\cdot\;I_h(t)\;\cdot\;d_h(t)\;\cdot\;Q_h(t)^{\epsilon_h}\;\cdot\;f_h\;\cdot\;c
$$

where:

* $A_h$ is the mapped area (km²) and $a_h(t)$ a scenario area multiplier (e.g., seagrass loss);
* NPP$_h$ is net primary production (t C km⁻² yr⁻¹);
* $I_h(t)$ is an annual production index relative to its historical mean (water clarity for seagrass and macroalgae, the satellite NPP index for the pelagic habitat);
* $d_h(t)$ is a disturbance multiplier (hurricane loss with exponential recovery);
* $Q_h(t)^{\epsilon_h}$ is an optional habitat-quality elasticity;
* $f_h$ is the **food-web fraction**, the share of NPP that enters the grazing and detrital food web used by the modelled consumers;
* $c$ is the carbon-to-wet-weight conversion (9 g WW per g C; Pauly & Christensen 1995).

### Unit conversion

Published benthic production rates are reported in many units: g C, g dry weight (DW) or mmol O₂, per m² per day or per year. CaribTTM converts each to t C km⁻² yr⁻¹ using:

* the photosynthetic quotient (1 mol O₂ ≈ 1 mol C fixed);
* habitat-appropriate carbon-to-dry-weight ratios (≈ 0.34 g C per g DW for seagrass tissue);
* 365 days per year.

The function `convert_productivity()` documents each conversion. Each habitat's input row records the value as published together with its unit, so conversions can be audited.

### Benthic rates used for St. Croix

The St. Croix values (Appendix C) are literature rates, each recorded with its source and uncertainty:

| Habitat | Rate and source |
|---|---|
| Coral reef | 1,500 t C km⁻² yr⁻¹. This is within the 986–4,108 t C km⁻² yr⁻¹ measured on St. Croix reefs by Adey & Steneck (1985), and bracketed by the Indian Ocean range of Nair & Pillai (1972). CV 0.5. |
| Colonized pavement | 181 mmol O₂ m⁻² d⁻¹, the lagoon-wide net production of turf- and macroalgae-dominated hard bottom (Naumann et al. 2013). |
| Seagrass | 4.2 g DW m⁻² d⁻¹, the annual mean *Thalassia testudinum* productivity in Bon Accord Lagoon, Tobago (Juman 2005a). That lagoon is nutrient-enriched, so the value is at the high end of the CARICOMP range (van Tussenbroek et al. 2014). Applying it to St. Croix is an assumption; CV 0.5. |
| Macroalgae | 582 mmol O₂ m⁻² d⁻¹ (Wanders 1976, Curaçao). |
| Sand and mud | 7 mmol O₂ m⁻² d⁻¹ of microphytobenthic production (Naumann et al. 2013). |
| Mangrove | 400 mmol O₂ m⁻² d⁻¹ (Gattuso et al. 1998). Only the exported litter fraction enters the food web ($f$ = 0.2). |

These rates are the largest single source of uncertainty in absolute scale. They are sampled with CVs of 0.3–0.6, and their contribution to MMSY variance is reported by the value-of-information analysis (Section 9).

### Water-clarity index for light-limited habitats

Seagrass and macroalgal production is light-limited. Interannual changes in water clarity are represented with a bottom-light index derived from the ESA Ocean Colour Climate Change Initiative diffuse attenuation coefficient at 490 nm (Kd490, 1998–2024), as follows:

1. The PAR attenuation coefficient is Kd(PAR) = 0.0864 + 0.884 Kd490 (Morel et al. 2007).
2. Bottom light is exp(−Kd(PAR) z), at representative depths z = 4 m (seagrass) and 8 m (macroalgae). These depths are assumptions.
3. The index is expressed relative to its 1998–2024 mean, with an assumed elasticity of production to bottom light of 1 (light limitation; Duarte 1991).

Before 1998 the index is held at 1, with an uncertainty equal to its interannual standard deviation. St. Croix waters are clear, so the index varies by only about ±2% between years. That small effect is itself informative: water-clarity variation is not a major driver of benthic production at the shelf scale.

### Deeper shelf (30–100 m)

The deeper shelf, including Lang Bank, is light-limited mesophotic habitat. Its area is the ETOPO 2022 depth band from 30 to 100 m within the domain (41.4 km², area CV 0.3).

Its production is computed by integrating a light-limited photosynthesis–irradiance (tanh) curve over the band:

* Surface PAR comes from SeaWiFS and MODIS.
* Kd(PAR) comes from OC-CCI Kd490 (Morel et al. 2007).
* The curve is scaled to the pavement production rate at a 10 m reference depth.

The result, about 170 t C km⁻² yr⁻¹, is used with CV 0.6. Composition surveys of Lang Bank would refine both the rate and the food-web fraction.

## Pelagic production

Pelagic NPP within the shelf-plus-buffer domain is set to 85 g C m⁻² yr⁻¹, the regional magnitude used in SEDAR103-DW-20 Appendix A. The value lies within the satellite NPP ensemble range of Ryan-Keogh et al. (2023).

The annual pelagic production index (1998–2024) is computed within the package. It is the mean of two algorithms, the Vertically Generalized Production Model (VGPM; Behrenfeld & Falkowski 1997) and its Eppley-temperature variant (Eppley 1972), driven by:

* OC-CCI chlorophyll;
* Coral Reef Watch SST;
* SeaWiFS/MODIS PAR;
* day length (Forsythe et al. 1995);
* euphotic depth (Morel & Berthon 1989).

Index uncertainty combines between-algorithm and spatial variability. The computed ensemble gives absolute shelf values of 130–240 g C m⁻² yr⁻¹. These are likely biased high by bottom reflectance in shallow water, which is why the regional magnitude is used for the level and the computed series only for the interannual index.

**Climate projections** of SST and the NPP index for 2025–2045 use the delta method. Changes from a 2005–2014 baseline in CMIP6 CESM2 and ACCESS-ESM1-5 (SSP2-4.5 and SSP5-8.5) are applied to the observed baseline, with between-model spread as uncertainty.

## Food-web fraction

Not all net primary production is available to the fished food web. Some is exported, buried or consumed by microbial loops that do not reach the modelled consumers. The food-web fraction (0.20–0.50 by habitat) is an expert-judgement parameter informed by detritus flows in Ecopath models. It is one of the most influential inputs on absolute MMSY (Section 10). It is sampled with CV 0.3 and tested in the structural ensemble at ×0.67 and ×1.5.


# Trophic transfer and partitioning

## Trophic-level energy pools

Within each benthic habitat and in the pelagic domain, production moves up a Lindeman (1942) chain of four trophic-level pools:

$$
E_{h,1}(t) = P1_h(t), \qquad E_{h,k+1}(t) = \tau_h\,\big[E_{h,k}(t) - R_{h,k}(t)\big], \quad k = 1,2,3
$$

where:

* $\tau_h$ is the trophic transfer efficiency (TTE) of habitat $h$;
* $R_{h,k}(t)$ is the previous year's catch of groups feeding at trophic level $k$, allocated to habitats by each group's habitat use (**fishing feedback**).

Removing catch from the pool where it was produced means heavy fishing of lower-trophic-level groups reduces the energy reaching higher levels, and the reverse.

**TTE.** TTE is 0.15 with CV 0.2 in every pathway. This is the SEDAR103-DW-20 default, slightly above the global mean of about 0.10 (Pauly & Christensen 1995) and consistent with efficient tropical reef systems. TTE is a major lever on absolute scale and is tested at 0.10 and 0.20 in the structural ensemble.

**Two pool variants** are computed every year: $E$, with fishing feedback, and $E_0$, without it. They give prevailing MMSY and unfished-ecosystem MMSY₀ respectively.

## Diet and trophic level

Each group's diet is a vector of fractions over the eight pools (B_TL1–4, P_TL1–4). Its trophic level follows as TL$_i$ = 1 + Σ$_k$ D$_{ik}$ TL$_k$. For St. Croix:

* Diets come from food-habits descriptions (Randall 1967) and the Opitz (1996) diet matrix.
* Each FMP group's pools are adjusted so that its implied trophic level matches the FishBase estimate (Froese & Pauly 2024).

Diets are sampled from a Dirichlet distribution centred on the table, with concentration 40.

## Energy partitioning

The production of pool $k$ in habitat $h$ is shared among consumers in proportion to their **demand**:

$$
s_{ihk} = \frac{w_i\,D_{ik}\,\pi_{ih}}{\sum_j w_j\,D_{jk}\,\pi_{jh}}, \qquad
P_i(t) = \sum_h \sum_k \tau_h\, s_{ihk}\, E_{h,k}(t)
$$

where:

* $w_i$ is the group's demand weight;
* $D_{ik}$ is its diet fraction from pool $k$;
* $\pi_{ih}$ is its relative preference for habitat $h$.

Pelagic pools are shared the same way, without habitat preferences. Summed over consumers, production equals TTE × pool production, so **energy is conserved by construction**. The package's unit tests check this.

**Demand weights.** These follow the partition method recorded in each group's input row. For St. Croix every group uses the `biomass` method, with demand weight $w_i$ = biomass density × P/B. This is the group's production density, as in an Ecopath mass balance:

* **Biomass densities** for FMP fish come from the Opitz (1996) Virgin Islands species biomasses, multiplied by the factor 0.239 that the balanced Table 3.22 model applied to the raw survey biomass.
* **Lobster and competitor groups** use the balanced model directly.
* **Groups with no direct data** use wide priors (CV 1.0): queen conch, pelagics, deepwater snappers, wrasses and porgies.

Because absolute scale is pinned by energy, the partition determines **how** production is shared. It is the parameter the data (benchmarks and catch feasibility) most directly update. In the global sensitivity analysis, each group's own partition is the leading driver of its MMSY.

## Habitat use

Habitat preferences $\pi_{ih}$ (0–1) are expert judgements based on species habitat descriptions (Randall 1967; FishBase and SeaLifeBase habitat fields). Each element is sampled with CV 0.2. They do three things:

1. route energy, since a group can only take energy from habitats it uses;
2. allocate catch to habitats for the fishing feedback;
3. determine the coral quality, nursery and no-take shares the group experiences.

NCRMP occupancy by habitat stratum would replace these judgements once the survey data can be ingested.

## Non-fishery competitors

Energy not claimed by modelled consumers would be credited to the fished groups. Ten non-fishery competitor groups therefore claim their shares of the pools. Their biomasses and P/B ratios come from the Opitz (1996) balanced model, aggregated by trophic role. The benthic predatory invertebrates (crabs, octopus and others) compete strongly with spiny lobster, queen triggerfish and other invertivores. Their biomass is a top driver of total focus-group MMSY (Section 10), which identifies an important data need.


# Carrying capacity and ecological modifiers

## From production to unfished biomass

Group production is converted to the biomass it can sustain, its carrying capacity:

$$
K_i(t) = \frac{P_i(t)\;\phi^P_i(t)\;m_i(t)}{M_i}\;\;\bar Q_i(t)^{\rho_i}\;\;\phi^K_i(t)\;\;N_i(t)^{\nu_i}
$$

where:

* $\phi^P_i$ and $\phi^K_i$ are environmental multipliers on production and capacity;
* $m_i$ is a disturbance multiplier on production;
* $\bar Q_i$ is the habitat quality the group experiences, with refuge exponent $\rho_i$;
* $N_i$ is the nursery-habitat index, with elasticity $\nu_i$.

**Why natural mortality.** In an unfished equilibrium, the production-to-biomass ratio equals total mortality, which then equals natural mortality (Allen 1971). Biomass that production $P$ can sustain without fishing is therefore $P/M$.

The original SEDAR103-DW-20 form divided by the Ecopath P/B instead. For a system already fished in the 1980s, that P/B estimates Z = M + F, so it understates unfished biomass and, combined with x = 0.5, overstates sustainable yield. CaribTTM keeps P/B for what it measures well (each group's production share in the partition) and uses natural mortality for K and MMSY.

Natural mortality for each group is the geometric mean, over the group's species, of the Then et al. (2015) growth-based estimator applied to FishBase growth parameters. Spiny lobster uses M = 0.34 from SEDAR 57. M is sampled with CV 0.3 (0.2 for lobster).

## Environmental responses

Covariates act on production or capacity through response functions:

| Type | Multiplier |
|---|---|
| linear | $\max(0,\,1+s\,(x-x_0))$ |
| log-linear | $\exp(s\,(x-x_0))$ |
| threshold | $\max(0,\,1 - s\,\max(0, x - x_{thr}))$ |
| thermal performance | $\exp[-\tfrac12((x-T_{opt})/\sigma_T)^2] / \exp[-\tfrac12((x_0-T_{opt})/\sigma_T)^2]$ |

$x_0$ defaults to the historical mean, so the multipliers are 1 under average historical conditions. Sensitivities carry CVs.

### Temperature

Thermal performance curves are parameterized from AquaMaps temperature preferences:

* FishBase v24.07 for the reef fishes;
* SeaLifeBase v24.07 for spiny lobster (23.7 / 26.7 / 28.0 °C, minimum / mean / maximum preference) and queen conch (25.3 / 27.0 / 28.0 °C).

The optimum is the mean preference, and the width σ is half the min–max preference range.

These curves describe the **realized niche** (where species occur), not physiological performance, so their use as performance curves is an assumption. It is tested by the `no_thermal` ensemble variant. Deepwater snappers have no curve, because the shelf-surface temperature is a poor proxy for their environment.

### Lionfish

A lionfish invasion covariate is 0 before 2009, rises through 2009–2011, and is 1 from 2012 (first USVI records 2008–2009; Schofield 2010). It reduces carrying capacity log-linearly:

* by up to 10% for small-bodied prey groups and recruits: squirrelfishes, goatfishes, wrasses, grunts, Parrotfish 2 and angelfishes (Albins & Hixon 2008; Green et al. 2012);
* by up to 5% for native mesopredators through competition: shallow groupers and snappers (Albins 2013).

The effect magnitudes are placeholders with CV 1.0. NCRMP lionfish densities (2015–2021) now set the covariate for the survey years, scaled to the 2015–2019 mean. Fishers' timelines would refine the invasion years.

### Pelagic *Sargassum*

The annual *Sargassum* index is the mean monthly fraction of cloud-free pixels with positive floating-algae signal. It uses the University of South Florida Alternative Floating Algae Index (AFAI; Hu et al. 2015), in 7-day composites distributed on the NOAA AOML ERDDAP server, within an offshore box around the shelf (2016–2024). The index is expressed relative to its 2016–2024 mean:

* **2016–2024:** from AFAI. The record years 2018 and 2021 stand out.
* **2011–2015:** relative magnitudes from Wang et al. (2019), as placeholders.
* **Before 2011:** 0 (Gower et al. 2013).

Mass strandings degrade nearshore seagrass and mangrove nurseries (van Tussenbroek et al. 2017). The index therefore reduces K of nursery-dependent groups by 3% per index unit. Floating *Sargassum* is habitat for dolphinfish and other pelagics (Casazza & Ross 2008), so it increases K of the pelagics group by 3% per unit. Both magnitudes are placeholders with CV 1.0.

## Habitat refuge and coral dynamics

Groups that depend on reef structure for shelter lose capacity as live coral and rugosity decline. This is the mechanism by which coral loss reduces fish carrying capacity. It is represented as $\bar Q_i^{\rho_i}$, where:

* $\bar Q_i$ is the habitat-use-weighted habitat quality;
* $\rho_i$, the refuge dependence, ranges from 0 (pelagics, jacks) to 0.7 (groupers). The values are expert judgement.

**Coral reef quality** is coral cover relative to a reference cover (0.08, about the 2013 NCRMP cover). In historical years with observed cover, the state is set to the observations: approximate TCRMP/NCRMP magnitudes from 2000, and a placeholder decline before that. In projections it follows:

$$
c(t+1) = \Big[c + g\,\Gamma(t)\,c\,(1 - c/c_{max})\Big]\,(1-\beta(t))\,(1-\mu_{dis}(t))\,(1-\eta(t))
$$

where:

* $g$ = 0.10 yr⁻¹ (CV 0.3) is intrinsic growth and $c_{max}$ = 0.30;
* $\beta(t)$ = 0.03 × max(0, DHW − 4) is bleaching mortality (CV 0.3);
* $\mu_{dis}$ is disease mortality, e.g., SCTLD in a scenario;
* $\eta$ is hurricane loss.

These coral parameters are literature-typical Caribbean values. They matter only in projections, because cover is observed throughout the history.

### Herbivory feedback

Parrotfish and surgeonfish grazing keeps macroalgae in check and allows coral recruitment and recovery (Mumby et al. 2006, 2007). In projections, coral growth is multiplied by

$$
\Gamma(t) = \min\!\Big(2,\; \big[G(t-1)/G_{ref}\big]^{\gamma}\Big), \qquad G = \frac{\sum_{herb} B}{\sum_{herb} K_0}
$$

where:

* $G$ is grazing intensity (herbivore biomass relative to unfished biomass) for Parrotfish 1, Parrotfish 2 and surgeonfishes;
* $G_{ref}$ is its 2022–2024 mean;
* $\gamma$ = 1 (CV 0.5) is a placeholder elasticity.

Fishing herbivores therefore slows coral recovery. That reduces the refuge capacity of reef-dependent groups, which is the main ecosystem trade-off behind the parrotfish management measures. The formulation approximates, but does not reproduce, the hysteresis of Mumby et al. (2007). Explicit alternative stable states are a recommended extension.

## Nursery habitats

Many reef fishes and invertebrates settle in, and depend on, seagrass, mangrove or macroalgal nurseries. Adult biomass on reefs scales with nursery availability (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006). The nursery index is

$$
N_i(t) = \frac{\sum_{h \in \text{nursery}(i)} A_h(t)\,Q_h(t)}{\sum_{h \in \text{nursery}(i)} A_h(1983)\,Q_h(1983)}
$$

and capacity scales as $N_i^{\nu_i}$. St. Croix uses these elasticities, all placeholders:

| Group | Nursery habitats | ν |
|---|---|---|
| Grunts | seagrass, mangrove | 0.5 |
| Queen conch | seagrass | 0.5 |
| Shallow snappers | mangrove, seagrass | 0.4 |
| Parrotfish 1 | mangrove, seagrass | 0.4 |
| Yellowtail snapper | seagrass | 0.3 |
| Spiny lobster | macroalgae, seagrass | 0.3 |
| Parrotfish 2 | seagrass | 0.2 |
| Hogfish | seagrass | 0.2 |

Nursery loss can come from area trends (e.g., the `Seagrass_loss_Halophila` scenario), hurricanes or quality declines.

## Disturbances

Hurricanes are acquired from the NOAA National Hurricane Center HURDAT2 best-track archive. Every storm passing within 200 km of the island in 1983–2024 is included. Each storm's intensity is

intensity = (max wind − 34 kt) / (137 − 34 kt) × distance decay

where distance decay = 1 within 50 km and declines with a 60 km e-folding scale beyond that. Intensity carries CV 0.3.

Each event applies the `major_hurricane` template losses, scaled by intensity and recovering exponentially:

* primary production of reef, pavement, seagrass, macroalgae and mangrove −25%, half-life 2 yr;
* coral cover −15%;
* fish- and lobster-trap effort −60%, half-life 1.5 yr;
* spiny lobster production −20%.

The companion template for other gears reduces dive and hook-and-line effort by 30% (half-life 1 yr).

A common multiplier with CV 0.5 is applied to all loss magnitudes, because the template magnitudes are placeholders.


# Population dynamics and reference points

## The sustainable-yield cap

The total annual production of a group also supplies natural mortality: it is the prey consumed by predators and the energy that sustains the stock. The total ("x = 1") is therefore an upper bound, not a sustainable yield. CaribTTM uses the data-limited form

$$
\text{MMSY}_i(t) = x_i\,M_i\,K_i(t)
$$

which is Gulland's (1971) estimator when $x = 0.5$. Because $K = P/M$, it equals $x \cdot P$: a fixed fraction of the production the energy budget supplies.

### Life-history priors for x

Age-structured theory shows that MSY/(M·B₀) depends on growth, maturity, gear selectivity and stock–recruitment steepness. For most teleosts it lies well below 0.5 (Beddington & Cooke 1983; Clark 1991; Zhou et al. 2012).

The function `per_recruit_xmsy()` computes x for a set of traits with a Beverton–Holt per-recruit equilibrium:

* von Bertalanffy length at mid-age;
* the length–weight relationship;
* logistic maturity at $L_m$ (Froese & Binohlan 2000);
* logistic gear retention at $L_c$;
* recruitment from steepness $h$ (Mace & Doonan 1988);
* MSY found by grid search followed by local optimization.

The function `life_history_xmsy()` draws, for each group:

* species in proportion to their landings weight;
* M and K with CV 0.2;
* steepness from N(0.75, 0.1).

That value is slightly below the meta-analytic centre for demersal fishes (Shertzer & Conn 2012), a precautionary choice. Trap retention is about 15 cm TL (capped at 0.6 L∞, CV 0.3), an assumption for 1.5–2 inch mesh. Hook-and-line groups are retained at maturity.

For spiny lobster, local steepness is effectively 1 because most recruits are imported. Its x is the open-recruitment-weighted blend of the open (h → 1) and local (h = 0.75) values.

The resulting priors are x = 0.17–0.31 for fishes and 0.32 for lobster, with F_MSY/M = 0.5–1.4 and B_MSY/B₀ = 0.29–0.38. The table below gives them by group.

**Table. Per-recruit life-history priors.**

| group | n_species | M | lc | x_msy | x_msy_cv | x_p05 | x_p95 | Fmsy_over_M | Bmsy_over_B0 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| angelfishes | 4.000 | 0.284 | 15.0 | 0.192 | 0.178 | 0.143 | 0.251 | 0.576 | 0.363 |
| goatfishes | 2.000 | 0.541 | 15.0 | 0.214 | 0.183 | 0.158 | 0.286 | 0.691 | 0.344 |
| groupers_shallow | 8.000 | 0.236 | 15.0 | 0.174 | 0.147 | 0.132 | 0.219 | 0.496 | 0.352 |
| grunts | 10.0 | 0.400 | 15.0 | 0.221 | 0.178 | 0.164 | 0.287 | 0.818 | 0.361 |
| jacks | 11.0 | 0.275 | 59.2 | 0.260 | 0.158 | 0.193 | 0.330 | 2.691 | 0.379 |
| parrotfish_1 | 3.000 | 0.339 | 15.0 | 0.180 | 0.145 | 0.140 | 0.228 | 0.515 | 0.346 |
| parrotfish_2 | 8.000 | 0.730 | 15.0 | 0.226 | 0.294 | 0.153 | 0.351 | 0.684 | 0.328 |
| pelagics | 2.000 | 0.438 | 111.7 | 0.309 | 0.224 | 0.213 | 0.432 | 1.242 | 0.290 |
| porgies | 4.000 | 0.334 | 15.0 | 0.203 | 0.184 | 0.147 | 0.269 | 0.631 | 0.356 |
| queen_triggerfish | 1.000 | 0.180 | 15.0 | 0.260 | 0.160 | 0.175 | 0.291 | 0.728 | 0.332 |
| snappers_deep | 6.000 | 0.374 | 39.1 | 0.269 | 0.191 | 0.196 | 0.366 | 1.395 | 0.342 |
| snappers_shallow | 7.000 | 0.206 | 15.0 | 0.177 | 0.154 | 0.137 | 0.224 | 0.508 | 0.356 |
| spiny_lobster | 1.000 | 0.340 | 8.900 | 0.323 | 0.150 | 0.220 | 0.319 | 1.243 | 0.315 |
| squirrelfishes | 4.000 | 0.973 | 15.0 | 0.249 | 0.318 | 0.162 | 0.421 | 0.752 | 0.328 |
| surgeonfishes | 4.000 | 0.780 | 15.0 | 0.214 | 0.228 | 0.137 | 0.279 | 0.776 | 0.352 |
| wrasses_hogfish | 3.000 | 0.284 | 15.0 | 0.198 | 0.177 | 0.145 | 0.256 | 0.608 | 0.356 |
| yellowtail_snapper | 1.000 | 0.268 | 47.0 | 0.255 | 0.153 | 0.192 | 0.320 | 1.161 | 0.349 |


### Production shape

Schaefer (logistic) dynamics imply B_MSY = K/2, which is inconsistent with the per-recruit B_MSY/B₀ of 0.29–0.38 that sets x. CaribTTM therefore uses **Pella–Tomlinson** production (Pella & Tomlinson 1969; Fletcher 1978). The shape $n$ solves $n^{1/(1-n)} = \beta_i$, where $\beta_i$ is the group's per-recruit B_MSY/B₀ (`bmsy_k`), and the production is scaled so that MSY = $x_i M_i K_i$.

The equation is integrated exactly. The transformed state $y = (B/K)^{1-n}$ obeys the linear equation $dy/dt = -\rho\,(y-1)$, with $\rho = n^{n/(n-1)}\,x\,M$. With $\beta$ = 0.5 ($n$ = 2) this reduces to the logistic, with $\rho = r = 4xM$. Stock status is reported as $B/(\beta K)$.

## Biomass dynamics

$$
\frac{dB_i}{dt} = (1-\phi_i)\,g_i(B_i) \;+\; \phi_i\,2x_iM_i\,\big(K_i\,s_i(t) - B_i\big) \;-\; C_i(t) \;-\; G_i(t) \;+\; I_i(t)
$$

where:

* $g_i$ is the Pella–Tomlinson production;
* $\phi_i$ is the **open-recruitment fraction**;
* $s_i(t)$ is a recruitment-supply index (a connectivity covariate if available) multiplied by the nursery index;
* $C_i$ is catch, $G_i$ ghost-fishing mortality and $I_i$ immigration.

Integration uses 12 monthly sub-steps: exact production, exact linear relaxation of the open component, then catch removal. Annual lognormal process error (σ = 0.05–0.15) is applied at the end of each year.

**Open recruitment.** *Panulirus argus* has a larval phase of 6–9 months, and most settlers on small islands originate upstream (Kough, Paris & Butler 2013). The spiny lobster open-recruitment fraction is 0.8 (CV 0.25).

The open component relaxes towards $K s$ at rate $2xM$. Its yield at F = 2xM therefore equals the same $xMK$ cap, which preserves a single reference-point definition. This understates the true MSY of a fully open population, so it is conservative. Local depletion cannot collapse the imported supply. The `closed_population` ensemble variant sets φ = 0.

**Initial conditions.** Biomass in 1983 is initial depletion × K₀. Depletion is assumed to be 0.4–0.8 by group (CV 0.2–0.3), which reflects a fishery already well developed by the early 1980s.

## Catch, fishable biomass and effort

**Historical period.** Catch equals reported landings by year, gear and group (lb → t), multiplied by the expansion factor (1.5, CV 0.25) and by a lognormal observation error for each record (CV 0.2).

Within each sub-step, catch is capped at 90% of the **fishable** biomass. The fishable fraction is $f_i = 1 - \sum_h u_{ih}\,\text{closed}_h$, where:

* $u_{ih}$ is habitat use;
* closed$_h$ is the no-take share of habitat $h$.

St. Croix derives the shares for reef and pavement from the NCRMP sample frame: Buck Island Reef NM is entirely no-take, and the East End Marine Park no-take share is assumed to be 0.3 (Appendix C). When a stock cannot supply its landings, the shortfall is recorded. The largest annual shortfall enters the calibration as a catch-feasibility likelihood (Section 9).

**Projection period.** Catch is effort-driven: $F_{gi}(t) = q_{gi}\,E_g(t)\,f_i(t)/f_i^{ref}$.

* Catchability $q_{gi}$ is estimated draw by draw from the last three historical years.
* Effort is the reference effort times scenario and disturbance multipliers.
* Changes in no-take area scale fishing mortality through $f_i(t)/f_i^{ref}$.
* With `effort_response` ε > 0, effort follows profitability (open-access dynamics; Smith 1969): it is multiplied each year by (CPUE$_{t-1}$/CPUE$_{ref}$)^ε, bounded to 0.2–3× the reference.
* A management procedure can reset effort each year (Section 9).

**Ghost fishing.** Derelict traps come from two sources:

* chronic loss of 10% of traps per year (Clark et al. 2012), which gives a steady-state derelict-to-active ratio d = λ·t½/ln 2;
* storm losses from the hurricane templates.

They fish at 20% of an active trap's efficiency (CV 0.5) and decay with a 1.5-year half-life. The resulting mortality, $G_i = e \cdot (\text{derelict}/\text{active}) \cdot F^{trap}_{i}(t-1)$, is unaccounted mortality. It is not part of landings and is reported separately.

## Reference points and management outputs

| Output | Definition |
|---|---|
| OFL proxy | median MMSY over 2022–2024 |
| P* target | 40th percentile of MMSY (SEDAR103-DW-20 example) |
| P(overfishing) | probability over draws that catch exceeds MMSY |
| B/B_MSY | $B/(\beta K)$; "Overfished" if below 0.5 (MSST proxy) |
| Status | Prohibited / Outside focus (uncalibrated) / Overfished / Overfishing / Caution (catch above the P* target) / Below target |
| Guild MMSY | sums of draw-level group MMSY, which preserves covariance |
| Gear MMSY | MMSY × the gear's share of the group's catch |
| Effort ceiling | $m_g = \min_i\, \text{MMSY}_{gi}/C_{gi}$ over SIR-calibrated groups caught by gear $g$; the minimizing group is the **choke group** |
| Ecosystem indices | Ryther index (catch per km²) and Fogarty ratio (catch / primary production, per mil), against Link & Watson (2019) thresholds |


# Data and parameterization

## Principles

Inputs follow four rules:

1. **Real data first.** Where a public data product exists, it is acquired automatically through its API, processed reproducibly and stored with its provenance.
2. **The user overrides.** Values entered by the user always take precedence:
   * acquired data fill only blank cells, or rows the user marked `PLACEHOLDER`;
   * acquired disturbances are added only for years the user did not list;
   * `use_acquired = FALSE` ignores acquired data entirely.
3. **Every value has a status and a source.** Every row of every input table carries:
   * a `data_status`: API, derived, published, ASSUMPTION or PLACEHOLDER;
   * a `reference`: a citation, data product or explicit statement of expert judgement.
4. **Every uncertain value has an uncertainty.** A CV, standard deviation or distribution is attached and propagated (Section 9).

## Automated data acquisition

`acquire_project_data()` reads the project's `data_sources.csv` and runs each enabled acquisition method.

| Method | What it acquires |
|---|---|
| `erddap` | Gridded time series from any ERDDAP server (spatial mean and SD over the domain, aggregated to annual values). For St. Croix: Coral Reef Watch CoralTemp monthly SST (1985–), AVHRR Pathfinder 5.3 SST (1983–84 fill), Coral Reef Watch degree heating weeks (annual maximum), and ESA OC-CCI v6 chlorophyll and Kd490 (1998–), all from the NOAA PIFSC OceanWatch server. |
| `vgpm_ensemble` | Pelagic NPP index computed from chlorophyll, SST and PAR with VGPM and Eppley-VGPM (Section 4). |
| `cmip6_delta` | CMIP6 CESM2 and ACCESS-ESM1-5 SST and integrated NPP for SSP2-4.5 and SSP5-8.5, as delta-method projections. |
| `nccos_habitat` | NOAA NCCOS 2002 USVI benthic habitat polygons (ArcGIS REST). Areas are summed into model habitats by `nccos_class_map()`, with class-mapping CVs of 0.15–0.5. |
| `deep_shelf_light` | ETOPO 2022 bathymetry (30–100 m band) and light-limited production. |
| `hurdat2` | NHC HURDAT2 Atlantic best tracks, converted to disturbance events (Section 6). |
| `sargassum_afai` | USF AFAI floating-algae index, 7-day composites on the AOML ERDDAP server (Section 6). |
| `ncrmp_fish` | NCRMP reef visual census, stratified biomass by group (Cochran 1977 stratified estimator). Implemented and tested; NCEI downloads were unavailable during development. |
| Optional | `opendap` (MOM6-NWA12 via NOAA CEFI) and `copernicus` (GLORYS12 bottom temperature), for other regions or deeper habitats. |

Species traits were acquired with a separate data-raw script. It uses the FishBase and SeaLifeBase v24.07 tables (Froese & Pauly 2024; Palomares & Bailly 2024), distributed as Parquet files, to obtain for every FMP species:

* growth (K, L∞);
* length–weight;
* trophic level;
* the Then et al. (2015) M estimator;
* AquaMaps temperature preferences.

**Table. Automated data-acquisition configuration.**

| target | method | enabled | args | notes |
| --- | --- | --- | --- | --- |
| sst | erddap | TRUE | key=crw_sst_monthly;fill_key=pathfinder_sst_monthly;stride_space=2 | Coral Reef Watch CoralTemp monthly SST 1985- (PIFSC OceanWatch ERDDAP); AVHRR Pathfinder 5.3 fills 1983-1984 |
| dhw | erddap | TRUE | key=crw_dhw_max_pifsc;stride_time=7;stride_space=3 | Coral Reef Watch Degree Heating Weeks annual maximum 1985- (PIFSC OceanWatch ERDDAP) |
| kd490 | erddap | TRUE | key=occci_kd490_monthly;years=1998:2024 | ESA OC-CCI v6 Kd490 water clarity 1998- (optional covariate) |
| chla | erddap | TRUE | key=occci_chla_monthly;years=1998:2024;bbox=-65.2;17.4;-64.2;18.1 | ESA OC-CCI v6 chlorophyll-a over shelf + buffer (optional covariate) |
| npp_pelagic_index | vgpm_ensemble | TRUE | bbox=-65.2;17.4;-64.2;18.1;years=1998:2024;habitat=pelagic | Pelagic NPP computed with VGPM + Eppley-VGPM from OC-CCI chl + CRW SST + SeaWiFS/MODIS PAR (PIFSC OceanWatch) |
| npp_pelagic_index_pfeg | npp_ensemble | TRUE | bbox=-65.2;17.4;-64.2;18.1;stride_space=2;habitat=pelagic;fallback_key=viirs_chla | Alternative: pre-computed MODIS/VIIRS NPP ensemble (PFEG ERDDAP) |
| habitat_areas | nccos_habitat | TRUE | layer=6;group_field=DESCRIPTOR | NCCOS USVI 2002 benthic habitat map (ArcGIS REST) |
| hurricanes | hurdat2 | TRUE | template=major_hurricane;template_other=major_hurricane_other_gears;radius_km=200;core_km=50;decay_km=60;intensity_cv=0.3 | NHC HURDAT2 Atlantic best tracks |
| sst_cmip6 | cmip6_delta | TRUE | obs_variable=sst;cmip_var=tos;type=additive;experiments=ssp245/ssp585;models=cesm2/access-esm1-5;baseline=2005:2014 | CMIP6 SST projections (delta method) -> variables sst_ssp245 / sst_ssp585 (PIFSC OceanWatch) |
| npp_cmip6 | cmip6_delta | TRUE | obs_variable=npp_pelagic_index;cmip_var=intpp;type=ratio;experiments=ssp245/ssp585;models=cesm2/access-esm1-5;baseline=2005:2014 | CMIP6 integrated NPP projections (delta method) -> npp_pelagic_index_ssp245 / _ssp585 |
| bottom_temp | copernicus | FALSE | dataset_id=cmems_mod_glo_phy_my_0.083deg_P1M-m;variable=bottomT;units=degC | GLORYS12 bottom temperature (needs copernicusmarine CLI + free account) |
| sst_mom6_hindcast | opendap | FALSE | url=REPLACE_WITH_CEFI_OPENDAP_URL;variable=tos;lon_name=lon;lat_name=lat;units=degC | MOM6-NWA12 (NOAA CEFI; PSL THREDDS rate-limited from the development container) |
| deep_shelf | deep_shelf_light | TRUE | depth_min=30;depth_max=100;npp_ref=793;z_ref=10;ik=4;area_cv=0.3;habitat=deep_hardbottom | Deeper-shelf area from ETOPO 2022 bathymetry (PIFSC) and light-limited NPP from OC-CCI Kd490 + PAR (run after kd490 and npp_pelagic_index) |
| sargassum | sargassum_afai | TRUE | bbox=-65.4;17.3;-64.0;18.3;threshold=0.0005;stride_space=3 | Pelagic Sargassum index: fraction of AFAI-positive pixels (USF AFAI 7-day composites |
|  NOAA AOML ERDDAP) 2016-; 2011-2015 relative magnitudes from Wang et al. 2019 (placeholder); 0 before 2011 |  |  |  |  |


![Figure (fig09). Environmental drivers acquired from public APIs, 1983–2024.](../../Projects/StThomas_Trap/output/figures/fig09_environment.png){width=100%}


![Figure (fig10). Hurricane intensity at St. Croix (HURDAT2).](../../Projects/StThomas_Trap/output/figures/fig10_hurricanes.png){width=100%}


## Habitats

**Table. Habitat inputs (St. Croix; areas merged from API acquisition).**

| Habitat | Type | Area (km²) | Area CV | NPP as entered | NPP (t C km⁻² yr⁻¹) | NPP CV | Food-web fraction | TTE | No-take share |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| coral_reef | benthic | 41.7 | 0.150 | 1500 t C km2 yr | 1,500 | 0.500 | 0.350 | 0.150 | 0.249 |
| colonized_pavement | benthic | 192.0 | 0.150 | 181 mmol O2 m2 d | 792.8 | 0.400 | 0.350 | 0.150 | 0.171 |
| seagrass | benthic | 59.4 | 0.150 | 4.2 g DW m2 d | 521.2 | 0.500 | 0.350 | 0.150 | 0.100 |
| macroalgae | benthic | 13.1 | 0.250 | 582 mmol O2 m2 d | 2,549 | 0.500 | 0.250 | 0.150 | 0.150 |
| sand | benthic | 12.7 | 0.251 | 7 mmol O2 m2 d | 30.7 | 0.600 | 0.500 | 0.150 | 0.200 |
| mangrove | benthic | 1.333 | 0.200 | 400 mmol O2 m2 d | 1,752 | 0.300 | 0.200 | 0.150 | 0.000 |
| deep_hardbottom | benthic | 41.4 | 0.300 | 170.4 t C km2 yr | 170.4 | 0.672 | 0.350 | 0.150 | 0.100 |
| pelagic | pelagic | 1,500 | 0.200 | 102.31 g C m2 yr | 102.3 | 0.214 | 0.400 | 0.150 | 0.000 |


Sources and status by habitat:

| Habitat | Status | Source |
| --- | --- | --- |
| coral_reef | area from NCCOS API; NPP published range; closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION) | NPP: Caribbean reef net production 986-4108 t C (Adey & Steneck 1985 St. Croix); 1200-3000 for Indian Ocean reefs (Nair & Pillai 1972) |
| colonized_pavement | area from NCCOS API; NPP published; closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION) | Turf/macroalgae-dominated hardbottom; lagoon-wide Pn 181 +/- 28 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| seagrass | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Thalassia production 4.2 g DW m-2 d-1, annual mean of 3.9-4.9 (Juman 2005a, Tobago; nutrient-enriched lagoon, so the high end of the CARICOMP range - ASSUMPTION that it applies to St. Croix; CV 0.5); CARICOMP <200->2000 g DW m-2 yr-1 (van Tussenbroek et al. 2014); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| macroalgae | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Caribbean macroalgal beds Pn 582 mmol O2 m-2 d-1 (Wanders 1976 via Naumann et al. 2013); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| sand | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Microphytobenthos Pn 7 +/- 4 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| mangrove | area from NCCOS API; NPP published | Caribbean mangrove Pn 400 +/- 83 mmol O2 m-2 d-1 (Gattuso et al. 1998); food_web_fraction = litter export |
| deep_hardbottom | API: area from ETOPO 30-100 m; NPP light-limited from Kd490 + PAR; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Mesophotic hardbottom 30-100 m (incl. Lang Bank). NPP = colonized pavement NPP scaled by light at depth (Morel et al. 2007 KdPAR; tanh P-I curve) |
| pelagic | area PLACEHOLDER (shelf + 10 km buffer); NPP API: satellite NPP ensemble (MODIS VGPM + VIIRS SNPP/NOAA-20, PFEG ERDDAP) | Domain mean of the pre-computed satellite NPP ensemble (102 g C m-2 yr-1, CV 0.21); SEDAR103-DW-20 regional value 85 lies within the range; annual index from VGPM/Eppley-VGPM |


## Functional groups

**Table. FMP functional-group parameters (St. Croix).**

| Group | Complex | Guild | Tier | Trap | Harvest | P/B | M | x | B_MSY/K | Partition (t km⁻²) | Partition CV | Init. depletion | Refuge | Open rec. | Nursery |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Spiny lobster | Invertivores | 1.000 | yes | yes | 1.000 | 0.340 | 0.323 | 0.315 | 3.270 | 0.500 | 0.500 | 0.500 | 0.800 | 0.300 |
| queen_conch | Queen conch | Herbivores | 2.000 |  | yes | 0.600 |  | 0.400 | 0.500 | 3.000 | 1.000 | 0.400 | 0.000 | 0.000 | 0.500 |
| parrotfish_1 | Parrotfish 1 (blue midnight rainbow) | Herbivores | 3.000 | yes | no | 0.360 | 0.339 | 0.180 | 0.346 | 18.0 | 0.500 | 0.800 | 0.500 | 0.000 | 0.400 |
| parrotfish_2 | Parrotfish 2 | Herbivores | 2.000 | yes | yes | 0.926 | 0.730 | 0.226 | 0.328 | 7.620 | 0.500 | 0.600 | 0.500 | 0.000 | 0.200 |
| surgeonfishes | Surgeonfish | Herbivores | 3.000 | yes | yes | 0.790 | 0.780 | 0.214 | 0.352 | 2.940 | 0.500 | 0.700 | 0.400 | 0.000 | 0.000 |
| queen_triggerfish | Triggerfish (queen triggerfish) | Invertivores | 1.000 | yes | yes | 0.442 | 0.180 | 0.260 | 0.332 | 0.219 | 0.500 | 0.600 | 0.300 | 0.500 | 0.000 |
| grunts | Grunts | Invertivores | 3.000 | yes | yes | 0.677 | 0.400 | 0.221 | 0.361 | 6.400 | 0.500 | 0.600 | 0.600 | 0.000 | 0.500 |
| snappers_shallow | Snapper 3 (lane gray mutton schoolmaster) | Mesopredators | 3.000 | yes | yes | 0.378 | 0.206 | 0.177 | 0.356 | 6.040 | 0.500 | 0.500 | 0.500 | 0.000 | 0.400 |
| yellowtail_snapper | Snapper 4 (yellowtail) | Mesopredators | 2.000 |  | yes | 0.414 | 0.268 | 0.255 | 0.349 | 6.040 | 0.500 | 0.600 | 0.300 | 0.000 | 0.300 |
| snappers_deep | Snapper 1 & 2 (deepwater) | Piscivores | 3.000 |  | yes | 0.402 | 0.374 | 0.269 | 0.342 | 2.000 | 1.000 | 0.500 | 0.100 | 0.000 | 0.000 |
| groupers_shallow | Groupers (red hind coney graysby) | Piscivores | 2.000 | yes | yes | 0.314 | 0.236 | 0.174 | 0.352 | 2.080 | 0.500 | 0.400 | 0.700 | 0.000 | 0.000 |
| squirrelfishes | Squirrelfish | Invertivores | 3.000 | yes | yes | 1.030 | 0.973 | 0.249 | 0.328 | 0.666 | 0.500 | 0.700 | 0.600 | 0.000 | 0.000 |
| goatfishes | Goatfish | Invertivores | 3.000 | yes | yes | 0.699 | 0.541 | 0.214 | 0.344 | 0.528 | 0.500 | 0.700 | 0.200 | 0.000 | 0.000 |
| boxfishes | Boxfish | Invertivores | 3.000 | yes | yes | 0.800 |  | 0.221 | 0.349 | 0.708 | 0.500 | 0.700 | 0.200 | 0.000 | 0.000 |
| angelfishes | Angelfish | Invertivores | 3.000 | yes | yes | 0.411 | 0.284 | 0.192 | 0.363 | 3.540 | 0.500 | 0.700 | 0.500 | 0.000 | 0.000 |
| wrasses_hogfish | Wrasses (hogfish) | Invertivores | 3.000 | yes | yes | 0.515 | 0.284 | 0.198 | 0.356 | 0.048 | 1.000 | 0.500 | 0.300 | 0.000 | 0.200 |
| jacks | Jacks | Piscivores | 3.000 |  | yes | 0.481 | 0.275 | 0.260 | 0.379 | 7.890 | 0.500 | 0.600 | 0.000 | 0.000 | 0.000 |
| porgies | Porgies | Invertivores | 3.000 | yes | yes | 0.527 | 0.334 | 0.203 | 0.356 | 0.061 | 1.000 | 0.700 | 0.100 | 0.000 | 0.000 |
| pelagics | Pelagics (dolphinfish wahoo) | Pelagic piscivores | 3.000 |  | yes | 0.841 | 0.438 | 0.309 | 0.290 | 0.300 | 1.000 | 0.700 | 0.000 | 0.000 | 0.000 |


Biomass densities (partition values) and P/B ratios were derived from the Opitz (1996) Virgin Islands Ecopath model:

* **Biomass.** For FMP fishes, the species biomasses in Opitz Table 3.6 were summed into FMP complexes and multiplied by 0.239. That factor is the ratio the balanced 50-box model (Table 3.22) applied to the raw survey biomass.
* **P/B.** The geometric mean of the Opitz P/B and the FishBase M estimate. Its CV is the larger of 0.25 and half the absolute log ratio, so disagreement between sources widens the prior.
* **Groups with no direct data.** Queen conch, pelagics, deepwater snappers, wrasses and porgies have partition CV 1.0.

Natural mortality, x and B_MSY/K come from the life-history analysis (Section 7). Nursery and open-recruitment parameters are placeholders (Section 6). The source and status of every group are listed below.

| Group | Status | Source |
| --- | --- | --- |
| spiny_lobster | derived: Opitz (1996) balanced model; nursery_dependence PLACEHOLDER; open_recruitment PLACEHOLDER magnitude; x_msy/M derived (life-history) | Opitz 1996 Table 3.22 Lobsters (B 3.27 g/m2, P/B 1.0); SEDAR 57 M ~0.34; x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); open recruitment 0.8 (larval supply largely from upstream; Kough, Paris & Butler 2013); x blends per-recruit h=0.99 (open) and h=0.75 (local); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| queen_conch | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER | Low x_msy reflects depensation/Allee effects; nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude |
| parrotfish_1 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 75.31 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.38, FishBase M_Then 0.34); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| parrotfish_2 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 31.93 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.05, FishBase M_Then 0.82); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| surgeonfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 12.30 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.71, FishBase M_Then 0.88); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| queen_triggerfish | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history); open_recruitment PLACEHOLDER magnitude | Opitz 1996 Table 3.6 (raw 0.92 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.60, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; M, growth, maturity from the St. Croix QT SAR (SEFSC 2024); open recruitment 0.5 (regional connectivity, Antoni 2017; SAR steepness 0.99) |
| grunts | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 26.80 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.46); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| snappers_shallow | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.32 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.22); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| yellowtail_snapper | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.33 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.27); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| snappers_deep | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Hook-and-line fishery; minor trap bycatch; P/B = geomean(Opitz 0.40, FishBase M_Then 0.40); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| groupers_shallow | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 8.72 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.46, FishBase M_Then 0.21); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| squirrelfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.79 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.90, FishBase M_Then 1.19); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| goatfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.21 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.49); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| boxfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/bmsy_k ASSUMPTION (median of other groups) | Opitz 1996 Table 3.6 (raw 2.97 g/m2) x 0.239 (Table 3.22 balance); x_msy: median per-recruit prior of other groups (no FishBase growth data) |
| angelfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 14.85 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.70, FishBase M_Then 0.24); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| wrasses_hogfish | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.20 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| jacks | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 33.05 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.23); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| porgies | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.26 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.35); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| pelagics | PLACEHOLDER; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Highly migratory; immigration term represents regional supply (Greater Caribbean model); P/B = geomean(Opitz 1.50, FishBase M_Then 0.47); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| zooplankton | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_grazers | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_detritivores_filter | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| small_reef_fish | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| small_pelagics | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| other_reef_predators | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| sharks_apex | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_predatory_inverts | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| other_invertivore_fishes | ASSUMPTION (no matched Opitz group; wide prior) | Pufferfishes, mojarras, small wrasses, flounders (non-FMP). B = 8 t/km2 and P/B = 1.2 are assumed values within the range of Opitz (1996) small invertivore fish groups; partition CV 0.5 |
| squids_pelagic_predators | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |


**Table. Non-fishery competitor groups.**

| Group | Guild | P/B | Partition (t km⁻²) | Partition CV | Status |
| --- | --- | --- | --- | --- | --- |
| zooplankton | Non-fishery | 40.0 | 32.0 | 0.500 | derived: Opitz (1996) balanced model |
| benthic_grazers | Non-fishery | 1.260 | 209.0 | 0.500 | derived: Opitz (1996) balanced model |
| benthic_detritivores_filter | Non-fishery | 1.740 | 1,160 | 0.500 | derived: Opitz (1996) balanced model |
| small_reef_fish | Non-fishery | 2.020 | 12.0 | 0.500 | derived: Opitz (1996) balanced model |
| small_pelagics | Non-fishery | 3.200 | 14.6 | 0.500 | derived: Opitz (1996) balanced model |
| other_reef_predators | Non-fishery | 0.380 | 2.520 | 0.500 | derived: Opitz (1996) balanced model |
| sharks_apex | Non-fishery | 0.298 | 0.714 | 0.500 | derived: Opitz (1996) balanced model |
| benthic_predatory_inverts | Non-fishery | 1.390 | 62.4 | 0.500 | derived: Opitz (1996) balanced model |
| other_invertivore_fishes | Non-fishery | 1.200 | 8.000 | 0.500 | ASSUMPTION (no matched Opitz group; wide prior) |
| squids_pelagic_predators | Non-fishery | 1.300 | 1.500 | 0.500 | derived: Opitz (1996) balanced model |


## Diets and habitat preferences

**Table. Diet composition by trophic-level pool (B = benthic, P = pelagic pathway).**

| group | B_TL1 | B_TL2 | B_TL3 | B_TL4 | P_TL1 | P_TL2 | P_TL3 | P_TL4 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 0.100 | 0.700 | 0.200 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| queen_conch | 1.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| parrotfish_1 | 1.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| parrotfish_2 | 1.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| surgeonfishes | 0.832 | 0.168 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| queen_triggerfish | 0.000 | 0.281 | 0.619 | 0.100 | 0.000 | 0.000 | 0.000 | 0.000 |
| grunts | 0.000 | 0.494 | 0.367 | 0.038 | 0.000 | 0.062 | 0.038 | 0.000 |
| snappers_shallow | 0.000 | 0.137 | 0.391 | 0.272 | 0.000 | 0.000 | 0.091 | 0.109 |
| yellowtail_snapper | 0.000 | 0.094 | 0.247 | 0.159 | 0.000 | 0.141 | 0.253 | 0.106 |
| snappers_deep | 0.000 | 0.000 | 0.352 | 0.048 | 0.000 | 0.176 | 0.376 | 0.048 |
| groupers_shallow | 0.000 | 0.151 | 0.451 | 0.298 | 0.000 | 0.000 | 0.050 | 0.050 |
| squirrelfishes | 0.000 | 0.349 | 0.351 | 0.000 | 0.000 | 0.150 | 0.150 | 0.000 |
| goatfishes | 0.000 | 0.690 | 0.310 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| boxfishes | 0.114 | 0.542 | 0.344 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| angelfishes | 0.080 | 0.744 | 0.176 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| wrasses_hogfish | 0.000 | 0.349 | 0.651 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| jacks | 0.000 | 0.000 | 0.358 | 0.142 | 0.000 | 0.000 | 0.358 | 0.142 |
| porgies | 0.000 | 0.564 | 0.436 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| pelagics | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.600 | 0.400 |
| zooplankton | 0.100 | 0.000 | 0.000 | 0.000 | 0.900 | 0.000 | 0.000 | 0.000 |
| benthic_grazers | 1.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| benthic_detritivores_filter | 0.700 | 0.000 | 0.000 | 0.000 | 0.300 | 0.000 | 0.000 | 0.000 |
| small_reef_fish | 0.300 | 0.400 | 0.000 | 0.000 | 0.000 | 0.300 | 0.000 | 0.000 |
| small_pelagics | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 1.000 | 0.000 | 0.000 |
| other_reef_predators | 0.000 | 0.200 | 0.600 | 0.000 | 0.000 | 0.000 | 0.200 | 0.000 |
| sharks_apex | 0.000 | 0.000 | 0.300 | 0.300 | 0.000 | 0.000 | 0.200 | 0.200 |
| benthic_predatory_inverts | 0.200 | 0.600 | 0.200 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| other_invertivore_fishes | 0.000 | 0.900 | 0.000 | 0.000 | 0.000 | 0.100 | 0.000 | 0.000 |
| squids_pelagic_predators | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.500 | 0.500 | 0.000 |


**Table. Habitat preferences (expert judgement; CV 0.2).**

| group | coral_reef | colonized_pavement | seagrass | macroalgae | sand | mangrove | deep_hardbottom |
| --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 1.000 | 0.800 | 0.600 | 0.400 | 0.200 | 0.300 | 0.500 |
| queen_conch | 0.000 | 0.300 | 1.000 | 0.500 | 0.800 | 0.000 | 0.000 |
| parrotfish_1 | 1.000 | 0.700 | 0.300 | 0.300 | 0.000 | 0.500 | 0.200 |
| parrotfish_2 | 1.000 | 0.800 | 0.500 | 0.500 | 0.000 | 0.200 | 0.300 |
| surgeonfishes | 1.000 | 1.000 | 0.300 | 0.400 | 0.000 | 0.000 | 0.300 |
| queen_triggerfish | 0.800 | 1.000 | 0.500 | 0.300 | 0.600 | 0.000 | 0.600 |
| grunts | 1.000 | 0.600 | 1.000 | 0.300 | 0.700 | 0.600 | 0.200 |
| snappers_shallow | 1.000 | 0.700 | 0.600 | 0.300 | 0.400 | 0.700 | 0.300 |
| yellowtail_snapper | 1.000 | 0.800 | 0.500 | 0.300 | 0.200 | 0.200 | 0.600 |
| snappers_deep | 0.000 | 0.300 | 0.000 | 0.000 | 0.000 | 0.000 | 1.000 |
| groupers_shallow | 1.000 | 0.800 | 0.100 | 0.200 | 0.000 | 0.000 | 0.700 |
| squirrelfishes | 1.000 | 0.600 | 0.000 | 0.000 | 0.000 | 0.000 | 0.500 |
| goatfishes | 0.200 | 0.400 | 0.800 | 0.300 | 1.000 | 0.000 | 0.200 |
| boxfishes | 0.700 | 0.500 | 0.800 | 0.300 | 0.600 | 0.000 | 0.000 |
| angelfishes | 1.000 | 0.800 | 0.000 | 0.200 | 0.000 | 0.000 | 0.500 |
| wrasses_hogfish | 0.800 | 1.000 | 0.500 | 0.300 | 0.300 | 0.000 | 0.300 |
| jacks | 0.600 | 0.500 | 0.200 | 0.100 | 0.300 | 0.200 | 0.500 |
| porgies | 0.300 | 0.500 | 0.800 | 0.300 | 1.000 | 0.000 | 0.200 |
| pelagics | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| zooplankton | 1.000 | 1.000 | 1.000 | 1.000 | 1.000 | 1.000 | 1.000 |
| benthic_grazers | 1.000 | 1.000 | 1.000 | 1.000 | 0.500 | 0.500 | 0.600 |
| benthic_detritivores_filter | 0.600 | 0.800 | 1.000 | 0.800 | 1.000 | 1.000 | 0.800 |
| small_reef_fish | 1.000 | 0.800 | 0.500 | 0.500 | 0.200 | 0.500 | 0.600 |
| small_pelagics | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |
| other_reef_predators | 1.000 | 0.800 | 0.500 | 0.400 | 0.400 | 0.500 | 0.600 |
| sharks_apex | 0.800 | 0.600 | 0.400 | 0.200 | 0.300 | 0.300 | 0.800 |
| benthic_predatory_inverts | 1.000 | 1.000 | 1.000 | 0.800 | 0.800 | 0.800 | 0.800 |
| other_invertivore_fishes | 0.600 | 0.600 | 1.000 | 0.500 | 1.000 | 0.600 | 0.300 |
| squids_pelagic_predators | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 | 0.000 |


## Environmental covariates and responses

**Table. Environmental covariates (summary).**

| Variable | Years | Mean | Min | Max | Units | Status |
| --- | --- | --- | --- | --- | --- | --- |
| chla | 1998–2024 | 0.146 | 0.109 | 0.213 | mg m-3 | API |
| coral_cover | 1983–2024 | 0.111 | 0.045 | 0.220 | proportion | PLACEHOLDER; approximate; published (NCRMP); ASSUMPTION (extrapolation) |
| dhw | 1985–2024 | 2.347 | 0.000 | 21.3 | degC-weeks | API |
| kd490 | 1998–2024 | 0.043 | 0.038 | 0.049 | m-1 | API |
| light_macroalgae | 1983–2024 | 1.000 | 0.960 | 1.038 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION; derived |
| light_seagrass | 1983–2024 | 1.000 | 0.980 | 1.019 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION; derived |
| lionfish | 1983–2024 | 0.271 | 0.000 | 1.195 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010); published (NCRMP); derived (interpolation); ASSUMPTION |
| npp_pelagic_index | 1998–2024 | 1.000 | 0.776 | 1.388 | relative | API (computed) |
| npp_pelagic_index_abs | 1998–2024 | 207.2 | 161.6 | 290.8 | g C m-2 yr-1 | API (computed) |
| npp_pelagic_index_pfeg | 2003–2024 | 1.000 | 0.814 | 1.218 | relative | API |
| npp_pelagic_index_pfeg_abs | 2003–2024 | 102.3 | 83.3 | 124.6 | g C m-2 yr-1 | API |
| npp_pelagic_index_ssp245 | 1998–2045 | 1.003 | 0.776 | 1.388 |  | API; API (CMIP6) |
| npp_pelagic_index_ssp585 | 1998–2045 | 1.018 | 0.776 | 1.388 |  | API; API (CMIP6) |
| sargassum | 1983–2024 | 0.274 | 0.000 | 1.938 | relative (fraction of AFAI-positive pixels / product-period mean) | literature: no basin-scale blooms before 2011; PLACEHOLDER; API |
| sst | 1983–2024 | 27.6 | 26.7 | 28.9 | degC | API |
| sst_ssp245 | 1983–2045 | 27.9 | 26.7 | 28.9 |  | API; API (CMIP6) |
| sst_ssp585 | 1983–2045 | 28.0 | 26.7 | 28.9 |  | API; API (CMIP6) |


**Table. Environmental responses.**

| Group | Variable | Type | Target | Sensitivity | Sens. CV | T_opt | T width | Status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| pelagics | npp_pelagic_index | loglinear | K | 0.500 | 0.500 |  |  | PLACEHOLDER |
| angelfishes | sst | thermal_performance | production |  | 0.000 | 27.0 | 2.040 | derived: FishBase/AquaMaps temperature preference |
| boxfishes | sst | thermal_performance | production |  | 0.000 | 25.7 | 2.530 | derived: FishBase/AquaMaps temperature preference |
| goatfishes | sst | thermal_performance | production |  | 0.000 | 26.6 | 2.370 | derived: FishBase/AquaMaps temperature preference |
| groupers_shallow | sst | thermal_performance | production |  | 0.000 | 27.0 | 1.760 | derived: FishBase/AquaMaps temperature preference |
| grunts | sst | thermal_performance | production |  | 0.000 | 26.9 | 1.550 | derived: FishBase/AquaMaps temperature preference |
| jacks | sst | thermal_performance | production |  | 0.000 | 26.8 | 2.440 | derived: FishBase/AquaMaps temperature preference |
| parrotfish_1 | sst | thermal_performance | production |  | 0.000 | 27.3 | 2.200 | derived: FishBase/AquaMaps temperature preference |
| parrotfish_2 | sst | thermal_performance | production |  | 0.000 | 27.4 | 1.030 | derived: FishBase/AquaMaps temperature preference |
| pelagics | sst | thermal_performance | production |  | 0.000 | 26.1 | 5.100 | derived: FishBase/AquaMaps temperature preference |
| porgies | sst | thermal_performance | production |  | 0.000 | 26.4 | 2.470 | derived: FishBase/AquaMaps temperature preference |
| queen_triggerfish | sst | thermal_performance | production |  | 0.000 | 25.9 | 2.750 | derived: FishBase/AquaMaps temperature preference |
| snappers_shallow | sst | thermal_performance | production |  | 0.000 | 25.9 | 2.720 | derived: FishBase/AquaMaps temperature preference |
| squirrelfishes | sst | thermal_performance | production |  | 0.000 | 27.3 | 2.110 | derived: FishBase/AquaMaps temperature preference |
| surgeonfishes | sst | thermal_performance | production |  | 0.000 | 27.2 | 1.960 | derived: FishBase/AquaMaps temperature preference |
| wrasses_hogfish | sst | thermal_performance | production |  | 0.000 | 26.8 | 2.160 | derived: FishBase/AquaMaps temperature preference |
| yellowtail_snapper | sst | thermal_performance | production |  | 0.000 | 25.9 | 3.100 | derived: FishBase/AquaMaps temperature preference |
| squirrelfishes | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| goatfishes | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| wrasses_hogfish | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| grunts | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| parrotfish_2 | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| angelfishes | lionfish | loglinear | K | -0.100 | 1.000 |  |  | PLACEHOLDER magnitude |
| groupers_shallow | lionfish | loglinear | K | -0.050 | 1.000 |  |  | PLACEHOLDER magnitude |
| snappers_shallow | lionfish | loglinear | K | -0.050 | 1.000 |  |  | PLACEHOLDER magnitude |
| grunts | sargassum | loglinear | K | -0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| snappers_shallow | sargassum | loglinear | K | -0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| queen_conch | sargassum | loglinear | K | -0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| parrotfish_1 | sargassum | loglinear | K | -0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| spiny_lobster | sargassum | loglinear | K | -0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| pelagics | sargassum | loglinear | K | 0.030 | 1.000 |  |  | PLACEHOLDER magnitude |
| spiny_lobster | sst | thermal_performance | production |  | 0.000 | 26.7 | 2.150 | derived: SeaLifeBase/AquaMaps temperature preference |
| queen_conch | sst | thermal_performance | production |  | 0.000 | 27.0 | 1.350 | derived: SeaLifeBase/AquaMaps temperature preference |


## Fishery data

**Landings and effort** by year, gear and complex for 1983–2024 come from published sources:

* spiny lobster landings by gear, 1975–2023 (SEDAR91-DW-09);
* queen triggerfish landings and trips by gear, and all-species landings and trips by gear, 1998–2019 (SEDAR80-WP-10, Martinez-Rivera et al. 2022);
* landings by FMP unit, 2012–2024 (NOAA ACL monitoring under the historical Reef Fish and Queen Conch FMPs and the St. Croix FMP);
* all-species totals for 1983–1997 (SEDAR80-RD17).

The gear classes are those of the USVI logbooks: trap, dive, hook and line, other. Three steps are assumptions, flagged row by row in `data_status`:

* unit composition before 2012 is set to the 2012–2016 shares;
* the gear split of reef-fish units other than lobster and queen triggerfish uses expert shares;
* effort outside 1998–2019 is derived from landings per trip.

The reporting expansion factor is 1.41 ± 32%, the mean of the St. Croix factors for 1974–2002 (SEDAR80-RD17). Species-level confidential landings (SEFSC Caribbean Commercial Landings) would replace the composition assumption (Section 13; Appendix F).

**Table. Mean annual landings 2022–2024 by group and gear (lb; sources and assumptions in data_status).**

| group | gear | landings_lb |
| --- | --- | --- |
| angelfishes | dive | 64.0 |
| angelfishes | trap | 564.0 |
| boxfishes | trap | 856.0 |
| goatfishes | dive | 238.0 |
| goatfishes | trap | 991.0 |
| groupers_shallow | dive | 1,384 |
| groupers_shallow | hook_line | 1,980 |
| groupers_shallow | trap | 3,197 |
| grunts | dive | 224.0 |
| grunts | hook_line | 456.0 |
| grunts | trap | 1,582 |
| jacks | dive | 292.0 |
| jacks | hook_line | 2,018 |
| jacks | trap | 567.0 |
| parrotfish_2 | dive | 11,942 |
| parrotfish_2 | trap | 14,797 |
| pelagics | hook_line | 41,712 |
| porgies | hook_line | 72.0 |
| porgies | trap | 168.0 |
| queen_conch | dive | 31,532 |
| queen_triggerfish | dive | 3,955 |
| queen_triggerfish | hook_line | 265.0 |
| queen_triggerfish | other | 627.0 |
| queen_triggerfish | trap | 923.0 |
| snappers_deep | hook_line | 10,021 |
| snappers_shallow | dive | 1,238 |
| snappers_shallow | hook_line | 2,524 |
| snappers_shallow | trap | 2,491 |
| spiny_lobster | dive | 32,573 |
| spiny_lobster | trap | 2,758 |
| squirrelfishes | hook_line | 207.0 |
| squirrelfishes | trap | 482.0 |
| surgeonfishes | dive | 1,373 |
| surgeonfishes | trap | 2,106 |
| wrasses_hogfish | dive | 65.0 |
| wrasses_hogfish | trap | 28.0 |
| yellowtail_snapper | dive | 194.0 |
| yellowtail_snapper | hook_line | 2,773 |
| yellowtail_snapper | trap | 769.0 |


**Abundance indices.** NCRMP stratified biomass for 12 reef-fish groups (2015, 2017, 2019) anchors the energy partition of each surveyed group (role = anchor). The 2021 survey is held out for validation. The standardized queen triggerfish visual survey (SEDAR80-WP-08, 2001–2019) and the NCRMP 2015–2019 anomalies condition the annual recruitment deviations (role = trend or anchor). Two fishery-dependent series are held out: queen triggerfish nominal CPUE and lobster nominal CPUE.

**Table. Abundance indices (role: anchor = calibrates the energy partition; validate = held out).**

| index | group | role | data_status | year |
| --- | --- | --- | --- | --- |
| RVC_QT_standardized | queen_triggerfish | trend | published | 2001–2019 |
| CPUE_QT_nominal | queen_triggerfish | validate | published (nominal, unstandardized) | 1998–2019 |
| CPUE_lobster_nominal | spiny_lobster | validate | published (nominal, unstandardized) | 1990–2023 |
| NCRMP_abs_angelfishes | angelfishes | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_boxfishes | boxfishes | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_goatfishes | goatfishes | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_groupers_shallow | groupers_shallow | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_grunts | grunts | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_porgies | porgies | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2017–2019 |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_snappers_shallow | snappers_shallow | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_squirrelfishes | squirrelfishes | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_surgeonfishes | surgeonfishes | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | anchor | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2015–2019 |
| NCRMP_abs_angelfishes | angelfishes | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_boxfishes | boxfishes | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_goatfishes | goatfishes | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_groupers_shallow | groupers_shallow | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_grunts | grunts | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_porgies | porgies | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_snappers_shallow | snappers_shallow | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_squirrelfishes | squirrelfishes | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_surgeonfishes | surgeonfishes | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | validate | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |


**Management benchmarks.**

**Table. Management benchmarks.**

| group | metric | value_lb | use_in_sir | sir_cv | year | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | OFL | 163,823 | FALSE | 0.400 | 2,024 | published | SEDAR 57 Update; Federal Register 2024-09227 (St. Croix FMP) |
| spiny_lobster | ABC | 144,478 | FALSE |  | 2,024 | published | SEDAR 57 Update; Federal Register 2024-09227 |
| spiny_lobster | ACL | 137,254 | FALSE |  | 2,024 | published | Framework action (2024-2026) St. Croix spiny lobster ACL |
| queen_triggerfish | OFL | 22,773 | FALSE | 0.400 | 2,025 | published | SEDAR 80; CFMC SSC April 2024 meeting summary |
| queen_triggerfish | ABC | 18,808 | FALSE |  | 2,025 | published | SEDAR 80; CFMC SSC April 2024 (Tier 3b) |
| queen_triggerfish | ACL | 18,808 | FALSE |  | 2,026 | published | Framework Action 3 final rule (Federal Register 2026-05251) |
| parrotfish_2 | ACL | 72,365 | FALSE |  | 2,022 | published | St. Croix FMP final rule (Federal Register 2022-19409) |
| snappers_shallow | ACL | 14,156 | FALSE |  | 2,022 | published | St. Croix FMP final rule (Snapper 3) |
| snappers_deep | ACL | 69,366 | FALSE |  | 2,022 | published | St. Croix FMP: Snapper 1 (61455) + Snapper 2 (7911) |
| queen_conch | ACL | 50,000 | FALSE |  | 2,021 | published | NOAA ACL monitoring page (St. Croix FMP) |
| pelagics | ACL | 86,633 | FALSE |  | 2,021 | published | NOAA ACL monitoring page (dolphinfish only) |
| spiny_lobster | MSY_proxy | 127,000 | TRUE | 0.250 | 2,021 | published | SEDAR 57 St. Croix update (SEDAR91-RD20) Table 4.2: equilibrium retained yield at SPR30% proxy, SD 14,900 lb |
| queen_triggerfish | MSY_proxy | 22,025 | TRUE | 0.250 | 2,027 | published | St. Croix queen triggerfish SAR (SEFSC 2024) Table 10: long-term yield at F_SPR40% (reference model) |


## Disturbances and scenarios

**Table. Hurricanes affecting St. Croix (NHC HURDAT2, 1983–2024).**

| year | event | intensity | intensity_cv | notes |
| --- | --- | --- | --- | --- |
| 1,996 | Hurricane Bertha (AL021996) | 0.191 | 0.300 | closest approach 94 km; max wind 75 kt |
| 2,001 | Hurricane Dean (AL052001) | 0.107 | 0.300 | closest approach 45 km; max wind 45 kt |
| 2,015 | Hurricane Erika (AL052015) | 0.068 | 0.300 | closest approach 77 km; max wind 45 kt |
| 2,019 | Hurricane Dorian (AL052019) | 0.301 | 0.300 | closest approach 11 km; max wind 65 kt |
| 2,024 | Hurricane Ernesto (AL052024) | 0.177 | 0.300 | closest approach 58 km; max wind 55 kt |
| 1,998 | Hurricane Georges (AL071998) | 0.544 | 0.300 | closest approach 32 km; max wind 90 kt |
| 2,000 | Hurricane Debby (AL072000) | 0.163 | 0.300 | closest approach 87 km; max wind 65 kt |
| 2,010 | Hurricane Earl (AL072010) | 0.159 | 0.300 | closest approach 146 km; max wind 115 kt |
| 2,022 | Hurricane Fiona (AL072022) | 0.055 | 0.300 | closest approach 129 km; max wind 55 kt |
| 1,996 | Hurricane Hortense (AL081996) | 0.054 | 0.300 | closest approach 162 km; max wind 70 kt |
| 2,014 | Hurricane Gonzalo (AL082014) | 0.080 | 0.300 | closest approach 165 km; max wind 90 kt |
| 2,011 | Hurricane Irene (AL092011) | 0.252 | 0.300 | closest approach 11 km; max wind 60 kt |
| 1,989 | Hurricane Hugo (AL111989) | 0.835 | 0.300 | closest approach 13 km; max wind 120 kt |
| 2,004 | Hurricane Jeanne (AL112004) | 0.197 | 0.300 | closest approach 65 km; max wind 60 kt |
| 2,017 | Hurricane Irma (AL112017) | 0.543 | 0.300 | closest approach 87 km; max wind 155 kt |
| 1,995 | Hurricane Luis (AL131995) | 0.112 | 0.300 | closest approach 171 km; max wind 120 kt |
| 2,020 | Hurricane Laura (AL132020) | 0.056 | 0.300 | closest approach 52 km; max wind 40 kt |
| 1,999 | Hurricane Jose (AL141999) | 0.180 | 0.300 | closest approach 70 km; max wind 60 kt |
| 1,995 | Hurricane Marilyn (AL151995) | 0.544 | 0.300 | closest approach 14 km; max wind 90 kt |
| 2,008 | Hurricane Omar (AL152008) | 0.360 | 0.300 | closest approach 97 km; max wind 115 kt |
| 2,017 | Hurricane Maria (AL152017) | 1.000 | 0.300 | closest approach 47 km; max wind 150 kt |
| 1,999 | Hurricane Lenny (AL161999) | 0.981 | 0.300 | closest approach 43 km; max wind 135 kt |
| 1,984 | Hurricane Klaus (AL181984) | 0.072 | 0.300 | closest approach 96 km; max wind 50 kt |
| 1,996 | Hurricane Bertha (AL021996) (other gears) | 0.191 | 0.300 | closest approach 94 km; max wind 75 kt |
| 2,001 | Hurricane Dean (AL052001) (other gears) | 0.107 | 0.300 | closest approach 45 km; max wind 45 kt |
| 2,015 | Hurricane Erika (AL052015) (other gears) | 0.068 | 0.300 | closest approach 77 km; max wind 45 kt |
| 2,019 | Hurricane Dorian (AL052019) (other gears) | 0.301 | 0.300 | closest approach 11 km; max wind 65 kt |
| 2,024 | Hurricane Ernesto (AL052024) (other gears) | 0.177 | 0.300 | closest approach 58 km; max wind 55 kt |
| 1,998 | Hurricane Georges (AL071998) (other gears) | 0.544 | 0.300 | closest approach 32 km; max wind 90 kt |
| 2,000 | Hurricane Debby (AL072000) (other gears) | 0.163 | 0.300 | closest approach 87 km; max wind 65 kt |
| 2,010 | Hurricane Earl (AL072010) (other gears) | 0.159 | 0.300 | closest approach 146 km; max wind 115 kt |
| 2,022 | Hurricane Fiona (AL072022) (other gears) | 0.055 | 0.300 | closest approach 129 km; max wind 55 kt |
| 1,996 | Hurricane Hortense (AL081996) (other gears) | 0.054 | 0.300 | closest approach 162 km; max wind 70 kt |
| 2,014 | Hurricane Gonzalo (AL082014) (other gears) | 0.080 | 0.300 | closest approach 165 km; max wind 90 kt |
| 2,011 | Hurricane Irene (AL092011) (other gears) | 0.252 | 0.300 | closest approach 11 km; max wind 60 kt |
| 1,989 | Hurricane Hugo (AL111989) (other gears) | 0.835 | 0.300 | closest approach 13 km; max wind 120 kt |
| 2,004 | Hurricane Jeanne (AL112004) (other gears) | 0.197 | 0.300 | closest approach 65 km; max wind 60 kt |
| 2,017 | Hurricane Irma (AL112017) (other gears) | 0.543 | 0.300 | closest approach 87 km; max wind 155 kt |
| 1,995 | Hurricane Luis (AL131995) (other gears) | 0.112 | 0.300 | closest approach 171 km; max wind 120 kt |
| 2,020 | Hurricane Laura (AL132020) (other gears) | 0.056 | 0.300 | closest approach 52 km; max wind 40 kt |
| 1,999 | Hurricane Jose (AL141999) (other gears) | 0.180 | 0.300 | closest approach 70 km; max wind 60 kt |
| 1,995 | Hurricane Marilyn (AL151995) (other gears) | 0.544 | 0.300 | closest approach 14 km; max wind 90 kt |
| 2,008 | Hurricane Omar (AL152008) (other gears) | 0.360 | 0.300 | closest approach 97 km; max wind 115 kt |
| 2,017 | Hurricane Maria (AL152017) (other gears) | 1.000 | 0.300 | closest approach 47 km; max wind 150 kt |
| 1,999 | Hurricane Lenny (AL161999) (other gears) | 0.981 | 0.300 | closest approach 43 km; max wind 135 kt |
| 1,984 | Hurricane Klaus (AL181984) (other gears) | 0.072 | 0.300 | closest approach 96 km; max wind 50 kt |


**Table. Disturbance templates (hurricanes).**

| year | event | intensity | habitat | p1_loss | quality_loss | half_life_yr | gear | effort_loss | effort_half_life_yr | group | production_loss |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
|  | major_hurricane | 1.000 | coral_reef;colonized_pavement;seagrass;macroalgae;mangrove | 0.250 | 0.150 | 2.000 | trap | 0.600 | 1.500 | spiny_lobster | 0.200 |
|  | major_hurricane_other_gears | 1.000 | none | 0.000 | 0.000 | 1.000 | dive;hook_line;other | 0.300 | 1.000 |  | 0.000 |


**Table. Scenario definitions.**

| scenario | driver | target | start_year | end_year | value | notes |
| --- | --- | --- | --- | --- | --- | --- |
| Climate_SSP245 | cov_from | sst=sst_ssp245 | 2,025 | 2,045 |  | CMIP6 (CESM2 + ACCESS-ESM1-5) SST delta projection |
| Climate_SSP245 | cov_from | npp_pelagic_index=npp_pelagic_index_ssp245 | 2,025 | 2,045 |  | CMIP6 integrated NPP delta projection |
| Climate_SSP245 | cov_set | dhw | 2,032 | 2,032 | 10.0 | Bleaching year (PLACEHOLDER frequency/magnitude) |
| Climate_SSP245 | cov_set | dhw | 2,041 | 2,041 | 10.0 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_from | sst=sst_ssp585 | 2,025 | 2,045 |  | CMIP6 SST delta projection |
| Climate_SSP585 | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2,025 | 2,045 |  | CMIP6 integrated NPP delta projection |
| Climate_SSP585 | cov_set | dhw | 2,028 | 2,028 | 12.0 | Bleaching year (PLACEHOLDER frequency/magnitude) |
| Climate_SSP585 | cov_set | dhw | 2,033 | 2,033 | 14.0 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_set | dhw | 2,038 | 2,038 | 14.0 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_set | dhw | 2,043 | 2,043 | 16.0 | Bleaching year (PLACEHOLDER) |
| Major_hurricane_2030 | disturbance | major_hurricane | 2,030 | 2,030 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Major_hurricane_2030 | disturbance | major_hurricane_other_gears | 2,030 | 2,030 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Trap_effort_plus30 | effort_mult | trap | 2,025 | 2,045 | 1.300 | Unmanaged trap effort surge |
| Trap_reduction_minus25 | effort_mult | trap | 2,025 | 2,045 | 0.750 | Trap reduction program (cf. St. Thomas) |
| Coral_disease_SCTLD | coral_disease | coral_reef | 2,025 | 2,032 | 0.080 | Continued SCTLD-driven coral loss (PLACEHOLDER rate) |
| Combined_stress | cov_from | sst=sst_ssp585 | 2,025 | 2,045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2,025 | 2,045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_set | dhw | 2,030 | 2,030 | 12.0 | Bleaching year (PLACEHOLDER magnitude) |
| Combined_stress | disturbance | major_hurricane | 2,033 | 2,033 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | disturbance | major_hurricane_other_gears | 2,033 | 2,033 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | effort_mult | trap | 2,025 | 2,045 | 1.300 | Trap effort x1.3 (hypothetical) |
| MPA_expansion | closed_fraction | coral_reef | 2,026 | 2,045 | 0.400 | No-take reef area raised to 40% (from 25%) |
| MPA_expansion | closed_fraction | colonized_pavement | 2,026 | 2,045 | 0.300 | No-take pavement raised to 30% (from 15%) |
| Open_access_effort | effort_response | all | 2,025 | 2,045 | 0.500 | Effort follows catch rate (elasticity 0.5; Smith 1969 open-access dynamics) |
| Parrotfish_harvest_plus50 | effort_mult | dive | 2,025 | 2,045 | 1.500 | Dive effort (main parrotfish gear) +50%: tests herbivory-coral feedback |
| Seagrass_loss_Halophila | area_trend | seagrass | 2,025 | 2,045 | -0.020 | Native seagrass loss 2%/yr (invasive Halophila stipulacea displacement; PLACEHOLDER rate) |


## Settings

**Table. Model settings (St. Croix).**

| key | value | notes |
| --- | --- | --- |
| project_name | St. Croix trap fishery case study | Shown in outputs |
| hist_start | 1983 | First historical year: start of the commercial landings series used in SEDAR 80 (1983-2019); public satellite SST from 1981 (Pathfinder) / 1985 (CRW) |
| hist_end | 2024 | Last historical year; reference points use the final ref_years |
| proj_end | 2045 | Final projection year (effort-driven) |
| ref_years | 3 | Years averaged for reference points (2022-2024) |
| substeps | 12 | Monthly Euler steps for biomass dynamics |
| c_to_ww | 9 | g wet weight per g C (Pauly & Christensen 1995) |
| c_to_ww_cv | 0.1 | ASSUMPTION: 10% uncertainty on the C:WW conversion |
| n_draws | 6000 | Monte Carlo draws per sampling round (prior + adaptive rounds) |
| seed | 103 | Random seed (SEDAR 103) |
| diet_concentration | 40 | Dirichlet concentration for diet uncertainty |
| catch_expansion | 1.41 | Mean St. Croix expansion factor EF1 1983-2002 = 1.41 (SEDAR80-RD17 Table 21; EF1 understates non-reporting) |
| catch_expansion_cv | 0.32 | CV of annual EF1 1983-2002 (SEDAR80-RD17) |
| fishing_feedback | TRUE | Remove previous-year catch from TL pools |
| pstar | 0.40 | Percentile of MMSY used as management target (SEDAR103-DW-20 example) |
| gear_alloc_method | catch_share | catch_share or slide |
| q_years | 3 | Years used to estimate projection catchability |
| coral_growth | 0.10 | Coral cover intrinsic growth (yr-1) |
| coral_max_cover | 0.30 | Coral cover carrying capacity (proportion) |
| bleach_dhw_threshold | 4 | DHW (degC-weeks) where bleaching mortality starts |
| bleach_mort_per_dhw | 0.03 | Proportional coral loss per DHW above threshold |
| bleach_mort_cv | 0.3 | ASSUMPTION: 30% uncertainty on bleaching mortality per DHW |
| dhw_variable | dhw | Covariate name holding annual max DHW |
| sir_resample | 2000 | Number of SIR resamples (0 = off) |
| index_min_cv | 0.2 | Minimum CV applied to index observations |
| sir_catch_feasibility | TRUE | Stock-reduction-analysis penalty when simulated stock cannot support observed landings |
| catch_feasibility_cv | 0.25 | Tolerance of the catch-feasibility penalty (self-reported landings with ~20% error) |
| bbmsy_overfished | 0.5 | B/BMSY threshold for Overfished status (MSST proxy) |
| domain_lon_min | -65.0 | St. Croix shelf bounding box (data acquisition) |
| domain_lon_max | -64.4 | St. Croix shelf bounding box (east) |
| domain_lat_min | 17.6 | St. Croix shelf bounding box (south) |
| domain_lat_max | 17.95 | St. Croix shelf bounding box (north) |
| use_acquired | TRUE | Merge API-acquired data in data/acquired/ (user values take precedence) |
| landings_cv | 0.2 | Observation CV of each landings record (self-reported trip tickets) |
| effort_cv | 0.1 | Observation CV of each effort record |
| pref_cv | 0.2 | CV on habitat preferences |
| coral_growth_cv | 0.3 | ASSUMPTION: 30% uncertainty on intrinsic coral growth |
| disturbance_loss_cv | 0.5 | Uncertainty (CV) of a common multiplier on hurricane loss magnitudes (placeholder losses) |
| holdout_from_year |  | Set (e.g. 2015) to hold later index observations out of calibration; validation designs are also evaluated by re-weighting |
| ryther_low | 1 | Practical not-to-exceed Ryther index ~1 t/km2/yr (range 0.3-1.1; Link & Watson 2019) |
| ryther_high | 3 | Extreme Ryther threshold (3 t/km2/yr; Link & Watson 2019) |
| fogarty_low | 0.22 | Fogarty ratio thresholds (per mil; Link & Watson 2019) |
| fogarty_high | 0.92 | Upper Fogarty threshold (0.92 per mil; Link & Watson 2019) |
| sir_adaptive_rounds | 2 | Adaptive importance-sampling rounds (proposal refit on partition priors; exact mixture correction) |
| sir_feasibility_groups | trap | Calibration focuses on the trap fishery: only trap-relevant groups (and assessed stocks) constrain the posterior |
| cores | 4 | Parallel cores for Stage-1 draws |
| effort_creep | 0.02 | Annual catchability creep applied to fishery-dependent CPUE indices (~2%/yr; Palomares & Pauly 2019) |
| effort_response | 0 | Elasticity of projected effort to catch rate; 0 = scenario-driven effort (see Open_access_effort scenario) |
| ghost_efficiency | 0.2 | PLACEHOLDER: lost-trap catch rate relative to active traps (derelict traps in USVI kept fishing: Renchen et al. 2010; Clark et al. 2012; Arthur et al. 2014) |
| ghost_efficiency_cv | 0.5 | ASSUMPTION: wide (50%) uncertainty on ghost-trap efficiency |
| ghost_half_life | 1.5 | ASSUMPTION: years for half of lost traps to stop fishing (trap degradation; replace with USVI decay data) |
| ghost_gears | trap | Gears whose lost traps keep fishing |
| herbivore_groups | parrotfish_1;parrotfish_2;surgeonfishes | Grazers controlling coral recovery (Mumby et al. 2006) |
| herbivory_elasticity | 1 | Coral growth x (grazing/reference)^gamma in projections (PLACEHOLDER magnitude) |
| herbivory_elasticity_cv | 0.5 | ASSUMPTION: wide (50%) uncertainty on herbivory elasticity |
| psis | TRUE | Pareto-smoothed importance weights |
| ghost_background_loss | 0.10 | Annual trap loss outside storms ~10% (about 650 of 6,500 traps per year in St. Thomas/St. John; Clark et al. 2012) |
| anchor_misfit_sd | 0.1 | SD (log scale) of the residual survey misfit left after survey-anchored partitioning; penalized in the SIR weights |
| rec_sd | 0.6 | SD of AR(1) log recruitment deviations (Thorson et al. 2014 meta-analysis: sigma_R ~ 0.6); group column rec_sd overrides |
| rec_ar1 | 0.4 | Autocorrelation of recruitment deviations (Thorson et al. 2014: ~0.4) |
| rec_condition | TRUE | Condition recruitment deviations on survey trends (indices with role anchor or trend) in each draw |
| index_avail_sd | 0.2 | Inter-annual availability SD (log scale) added to survey observation error when conditioning recruitment |



# Uncertainty, calibration, validation and robustness

## Monte Carlo propagation of input and observation uncertainty

Each Monte Carlo draw samples one complete parameter set. The sampled quantities are:

* **Habitats.** Area (lognormal, by CV), NPP (lognormal), food-web fraction and TTE (beta), and the carbon-to-wet-weight conversion.
* **Groups.** P/B, natural mortality, x, partition values, initial depletion and immigration (lognormal or beta), and open-recruitment fraction (beta).
* **Diets.** A Dirichlet draw (concentration 40).
* **Habitat preferences.** Each element is perturbed with a lognormal error (CV 0.2).
* **Environmental responses.** Sensitivities are sampled by their CVs: lionfish, *Sargassum* and the other coefficients.
* **Coral.** Bleaching mortality per DHW, coral growth and herbivory elasticity.
* **Ghost fishing.** Ghost-trap efficiency.
* **Observation errors.** Each covariate value is perturbed by its acquired standard deviation (spatial SD, between-model SD or between-algorithm spread). Each landings record and each effort record gets its own lognormal error (CV 0.2 and 0.1). The catch expansion factor is sampled (CV 0.25), and so is each hurricane's intensity (CV 0.3), plus a common multiplier on all disturbance-loss magnitudes (CV 0.5).
* **Process error.** A seed for annual process deviations.

Drivers are rebuilt for every draw, so the observation errors propagate. The draws use reproducible per-draw random-number streams (L'Ecuyer-CMRG), so results do not depend on the number of processor cores.

## Calibration by importance sampling

### Likelihood components

Draws are weighted by the likelihood of the data that inform the calibration.

1. **Assessment benchmarks.** The model's 2022–2024 MMSY for spiny lobster and queen triggerfish is compared with each stock's equilibrium MSY proxy under lognormal error with CV 0.25:
   * spiny lobster: 127,000 lb, the SEDAR 57 St. Croix update (SEDAR91-RD20);
   * queen triggerfish: 22,025 lb, the long-term yield at F_SPR40% (St. Croix QT SAR 2024).

   Equilibrium proxies replace the OFLs used in earlier versions. An OFL is the catch at F_MSY given *current* biomass, so it equals MSY only near B_MSY. OFLs are kept for comparison only (Appendix B).
2. **Catch feasibility.** This is stock-reduction-analysis logic (Kimura & Tagart 1982; Walters et al. 2006; Martell & Froese 2013). For each focus group, the largest annual shortfall between expanded landings and the catch the simulated stock could supply is penalized as 0.5·(log(1 − shortfall)/0.25)². This bounds productivity from below: a draw whose stock collapses under the observed landings is implausible.
3. **Indices.** These are fitted with the observation model $I_t = q\,(1+c)^{t-t_0}\,B_t^{\beta}$:
   * catchability creep $c$ is 2% per year for fishery-dependent CPUE (Palomares & Pauly 2019);
   * $\beta$ allows hyperstability (Harley et al. 2001);
   * $q$ is profiled analytically for relative indices;
   * absolute survey indices (density × area) use a lognormal detectability prior on $q$.

   In the St. Croix configuration the fishery-dependent CPUE series and the standardized QT survey index (SEDAR80-WP-10) are held out for validation.

### Survey-anchored partitioning

The St. Croix run uses 12 NCRMP absolute biomass series (2015, 2017, 2019; 2021 held out). Weighting the joint prior by all of them at once is degenerate: the effective sample size is 1–2, because almost no prior draw matches 12 independent surveys at the same time. CaribTTM therefore treats absolute surveys as **anchors** for the energy partition of the surveyed groups, not as likelihood terms.

For each draw and each anchored group:

1. **Draw the survey's detectability and sampling error.** Detectability is $q \sim \text{lognormal}(q_{prior}, 0.5)$, where $q_{prior}$ is the group's habitat-use share on the hard-bottom survey frame. Survey error is drawn from the index's CV.
2. **Compute the biomass target.** The target is $B^* = \text{geomean}(I)/q$.
3. **Solve for the partition value.** The group's log partition value is solved so that the model's mean biomass over the survey years equals $B^*$. Each iteration takes a secant step, safeguarded by a bracket that narrows every iteration, with bisection whenever a step leaves the bracket. Steps are capped at ×10, and the solver runs up to 12 iterations. The bracket is needed because survey-year biomass responds very non-linearly to the partition near the collapse threshold set by the observed landings. A plain fixed-point update oscillated between a collapsed stock and an overshoot. The best iterate is kept, with its own misfit.

Every draw therefore carries survey uncertainty, both sampling error and detectability, into the group's productivity. The anchored groups' partition values are not adapted. The remaining likelihood (the MSY proxies and catch feasibility) then weights the draws as usual.

Some draws cannot reach the survey target at all: under the observed landings, the stock is already collapsed by the survey years whatever its partition. For these, the residual misfit $r$ is penalized as survey misfit, $0.5\,(r/0.1)^2$ (`settings$anchor_misfit_sd`). Without this penalty, about 5% of retained draws were collapsed stocks that still supplied every year's landings, and those draws produced spurious collapses in the management strategy evaluation.

Calibration is restricted to the trap fishery: the 13 trap groups and the two assessed stocks.

### Recruitment variability conditioned on survey trends

The biomass-dynamic core damps inter-annual change. Environmental effects act on carrying capacity, and biomass relaxes toward it at the population growth rate (about 4xM). Recruitment variability is therefore added explicitly. Annual log recruitment deviations follow an AR(1) process: SD 0.6, autocorrelation 0.4 (Thorson et al. 2014). Each year's deviation scales the recruitment that replaces natural deaths, so biomass is multiplied by $1 + \min(1, M_i)\,(e^{d_{i,t}-\sigma^2/2}-1)$, and short-lived groups fluctuate more.

In every draw, the deviations of each surveyed group are conditioned on its survey trends:

* the NCRMP 2015–2019 anomalies;
* for queen triggerfish, also the standardized visual-survey index of 2001–2019.

The log residuals relative to the deterministic path are linearized in the deviations through numerically computed impulse responses. The survey level is removed by within-series contrasts. Observation error is the survey CV plus an availability SD of 0.2. The deviations are sampled from their Gaussian conditional distribution, and the marginal likelihood enters the importance weights. The 2021 NCRMP survey and the two fishery-dependent CPUE series remain held out to test whether the conditioned dynamics predict data they have not seen.

### Adaptive importance sampling

Plain sampling-importance-resampling (SIR) from wide priors fails when many groups must be feasible at once. A draw must satisfy all 15 focus groups simultaneously, so the joint acceptance probability is the product of the per-group probabilities. CaribTTM therefore uses **adaptive factorized importance sampling**:

1. The first round samples the prior.
2. After each round, every group whose own likelihood components conflict with its prior gets a new lognormal proposal for its partition value. The new proposal is fitted to that group's importance-weighted posterior, with the variance inflated by 1.5.
3. Each group's adaptation uses its own **marginal** prior-to-proposal ratio, so noise from other groups' corrections does not enter.
4. The final weights use the joint likelihood and the exact deterministic-mixture correction for all proposals used (Owen & Zhou 2000). The posterior is therefore the same as plain SIR; only the efficiency differs.

The number of rounds and draws per round for the St. Croix main run is given in the results chapter.

### Weight stabilization and diagnostics

The final log weights go through **Pareto-smoothed importance sampling** (Vehtari et al. 2024). A generalized Pareto distribution is fitted to the upper tail of the weights (Zhang & Stephens 2009), and the largest weights are replaced by its expected order statistics.

The fitted shape $\hat k$ is the reliability diagnostic:

* below 0.5: good;
* 0.5–0.7: acceptable;
* 0.7 or above: unreliable. Smoothing is then not trusted, and the weights are instead **truncated** at mean(w)·√S (Ionides 2008). The method used is reported.

The report also gives:

* effective sample size, before and after stabilization;
* the number of unique resampled draws;
* the largest weight;
* the top-10 weight share;
* posterior shrinkage of every sampled input, against prior moments corrected for the adaptive proposal.

### Three-stage execution

1. **Stage 1.** Simulates the Baseline history for every draw, in parallel, with a memory-light store: biomass, reference-year means, parameter summaries and importance corrections.
2. **Stage 2.** Computes the weights and resamples.
3. **Stage 3.** Simulates every scenario for the retained draws only. Parameters are regenerated from their stored random-number streams, in parallel.

## Validation

* **Held-out indices.** Indices with role = validate are predicted from the posterior fitted without them. Coverage of the 50% and 90% predictive intervals, log RMSE, MASE against a naive forecast and anomaly correlation are reported.
* **Leave-one-benchmark-out.** Each calibration benchmark (MSY proxy) is dropped in turn. The posterior is refitted without it, and the held-out benchmark is located in its predictive distribution (PIT value, inside the 90% interval or not).
* **Retrospective peel.** Refits with the final 1–n years of data removed measure how far estimates move as data accumulate (`retrospective_peel()`).
* **Simulation self-test.**
  1. A "true" state is drawn from the prior, using the importance ratio to undo the adaptive proposal.
  2. Pseudo-data are simulated with the same observation errors: indices, and benchmarks with CV 0.4.
  3. The SIR is refitted with the true draw excluded.
  4. Over 100 replicates, the median relative error (bias) and the coverage of the 50% and 90% intervals are reported for each focus group.

## Formal global sensitivity analysis (Sobol' indices by data source)

The question a data-collection program needs answered is which *data source* drives the uncertainty in MMSY, not which individual parameter does. CaribTTM therefore computes **variance-based (Sobol') sensitivity indices for groups of inputs**, one group per data source (Jacques et al. 2006; Saltelli et al. 2010). There are 21 factors:

| Factor | Inputs varied together |
|---|---|
| benthic NPP | habitat NPP for all benthic habitats |
| pelagic NPP | pelagic NPP |
| transfer efficiency | trophic transfer efficiency of all habitats |
| food-web fraction | share of NPP entering the grazing and detrital food web |
| carbon conversion | carbon-to-wet-weight ratio |
| habitat areas | areas of all habitats |
| biomass surveys | NCRMP sampling error and detectability; energy-partition priors of FMP groups |
| biomass competitors | energy-partition priors of non-fishery groups |
| production biomass | P/B ratios |
| natural mortality | M |
| life history x | per-recruit MSY fraction x (growth, maturity, selectivity) |
| diet | diet compositions |
| habitat preference | habitat-use matrix |
| landings | landings and effort observation errors; reporting expansion factor |
| environment | covariate observation errors; environmental response coefficients |
| disturbance | hurricane intensity and loss magnitudes; ghost-fishing efficiency |
| coral herbivory | bleaching mortality, coral growth, herbivory elasticity |
| recruitment supply | open-recruitment fraction; immigration |
| initial depletion | 1983 depletion |
| recruitment variability | AR(1) recruitment deviations (prior; in calibration they are conditioned on survey trends) |
| process error | residual annual process deviations |

**Design.** Two independent prior sample matrices A and B, each with N rows, are drawn. For each factor k, a third matrix $AB_k$ is A with factor k's inputs taken from B. The model is evaluated on A, B and every $AB_k$: N(k + 2) runs. Survey anchoring is applied inside every evaluation, so the analysis describes the calibrated model structure.

**Indices.**

* The **first-order index** $S_k = 1 − E[(f(B) − f(AB_k))^2]/(2V)$ (Saltelli et al. 2010, Table 2) is the share of output variance that factor k explains on its own. It is the expected variance reduction if that data source were known exactly.

  This difference form is used because it does not depend on the output mean. The product form $E[f(B)(f(AB_k) − f(A))]$ was unusable here: log MMSY has mean ≈ 7 and SD ≈ 0.3, which inflated its variance by roughly (mean/SD)² ≈ 500.
* The **total-order index** $ST_k = E[(f(A) − f(AB_k))^2]/(2V)$ (Jansen 1999) adds all interactions. It is the expected variance remaining if everything *except* factor k were known; $ST_k \approx 0$ means the data source can be fixed at any plausible value without changing the answer.

The outputs are log reference-year (2022–2024) MMSY of every harvested FMP group and of the trap-focus total, so the indices describe relative uncertainty. Intervals (90%) come from bootstrapping the base samples.

**Posterior data influence.** The complementary question is how strongly each data source currently constrains the *calibrated* answer. `data_influence()` removes each likelihood component in turn (each NCRMP index, each MSY proxy, the catch-feasibility constraint), re-weights the posterior, and reports the shift in median MMSY and the change in interval width.

## Robustness and decision support

* **Global sensitivity analysis.** A rank regression of MMSY on every sampled input over the prior draws (resampled to the prior), giving standardized rank regression coefficients, partial rank correlations and the rank-model R².
* **Structural ensemble.** Fourteen variants of the model structure, each calibrated separately, with group MMSY pooled at equal weight:
  - `base`;
  - `gulland_PB`: the original x = 0.5 on P/B with Schaefer dynamics;
  - `schaefer_shape`;
  - `x_msy_low` (−25%);
  - `closed_population`;
  - `no_nursery`;
  - `no_herbivory_feedback`;
  - `no_ghost_fishing`;
  - `no_lionfish_sargassum`;
  - `tte_0.10` and `tte_0.20`;
  - `no_thermal`;
  - `fwf_low` and `fwf_high`.
* **Independent comparator.** A CMSY-style catch-only stock-reduction analysis (Martell & Froese 2013; Froese et al. 2017). It uses Schaefer dynamics, the same expanded landings, log-uniform priors on r (resilience class from M) and K, start depletion 0.5–0.9 and end depletion 0.2–0.8. It shares no energy-budget assumption with the TTM.
* **Value of information.** The first-order variance share (Sobol' main effect) of log MMSY for every input, estimated by quantile binning over the prior draws and corrected for binning noise (Saltelli et al. 2008; Oakley & O'Hagan 2004). Inputs are mapped to the data stream that would inform them.
* **Closed-loop management strategy evaluation.** 150 operating models are drawn from the SIR posterior and projected under five management procedures:
  1. status-quo effort;
  2. a fixed 25% trap reduction;
  3. the SPF effort-ceiling rule. Every three years, an assessment estimates each focus group's MMSY with CV 0.3, and each gear's effort is reset so that no focus group's catch by that gear exceeds its share of the P* target, with changes capped at ±25%;
  4. the same rule with a 50% optimistic assessment bias;
  5. an empirical catch-rate rule.

  Performance over 2036–2045 is summarized as:
  - the probability that any focus group falls below 0.5 B_MSY in any year;
  - the annual rate of such years;
  - median minimum B/B_MSY;
  - focus-group catch;
  - catch variability;
  - effort.


# Results: St. Croix trap fishery

All values are in lb yr⁻¹ unless stated, for the Baseline scenario and the 2022–2024 reference years. Landings are expanded by 1.41. Absolute values for surveyed groups depend on the survey detectability prior; those for unsurveyed groups depend on the energy-budget priors (Section 13; Appendix F).


## Summary of results

**Data.** This run uses public St. Croix data in place of the earlier placeholders:

* landings and trips by gear (SEDAR80-WP-10, SEDAR91-DW-09, NOAA ACL monitoring 2012–2024);
* the RD17 expansion factor (1.41 ± 32%);
* NCRMP stratified biomass for 12 reef-fish groups (2015–2019 anchor the energy partition; 2021 is held out);
* equilibrium MSY proxies for lobster (127,000 lb) and queen triggerfish (22,025 lb).

Real landings are far below the earlier placeholders. The earlier conclusion that hogfish and porgies were choke groups at current effort was an artefact of those placeholders: real wrasse landings are about 100 lb yr⁻¹.

**Calibration.** The run used 18,000 prior draws in three adaptive rounds of 6,000 and took 194 minutes on four cores. Survey anchoring and recruitment conditioning make each draw about eight times as costly as plain sampling.

* Survey-anchored partitioning raised the effective sample size (ESS) from 1–2, when all 12 surveys were likelihood terms, to a usable level.
* With recruitment conditioning, the raw ESS is 98. The Pareto shape is k̂ = 0.94, too heavy a tail for smoothing, so the weights are truncated (Ionides 2008). This gives ESS 178 and 416 unique draws among 2,000 resamples, with a largest weight of 1.0%.
* The residual survey misfit after anchoring is penalized (SD 0.1). Before this penalty, 4.7% of retained draws had stocks that were already collapsed before the survey years.

**Recruitment variability.** Recruitment deviations, conditioned on the NCRMP 2015–2019 anomalies and the queen triggerfish visual survey (2001–2019), raise year-to-year variability most for short-lived groups. In one illustrative draw, the SD of annual log-biomass change rose from 0.09 to 0.36 for surgeonfishes and from 0.08 to 0.19 for lobster, against 0.07 to 0.09 for long-lived queen triggerfish.

**Assessed stocks.**

* **Spiny lobster:** median MMSY 139,959 lb (90% interval 94,688–209,247), 1.10× the MSY proxy and 0.85× the OFL. Expanded catch is 35,337 lb, B/B_MSY 2.37, P(overfishing) < 0.001.
* **Queen triggerfish:** median MMSY 28,283 lb (19,674–39,304), 1.28× the MSY proxy. Catch is 5,861 lb, B/B_MSY 3.08, P(overfishing) < 0.001.

**Trap groups.** All 13 calibrated groups are lightly exploited in 2022–2024. B/B_MSY is 1.65 (angelfishes) to 3.08 (queen triggerfish), and P(overfishing) is zero except for porgies (0.03). The lowest ratios of MMSY to catch are:

* porgies: 591 lb against 253 lb;
* shallow snappers: 30,159 against 6,461;
* groupers: 52,346 against 6,673;
* queen triggerfish: 28,283 against 5,861.

The herbivore complexes are far from their limits: Parrotfish 2 MMSY is 452,000 lb against catch of 26,932 and an ACL of 72,365. Uncalibrated groups (conch, yellowtail, deepwater snappers, jacks, pelagics) are reported without a status. Pelagic catch exceeds the local-shelf MMSY because dolphinfish and wahoo are regional stocks, which the island energy budget is not designed to represent.

**Gears.** Effort ceilings, as multipliers of 2022–2024 effort:

| Gear | Ceiling at median MMSY (90%) | Ceiling at P* target | Choke group |
|---|---|---|---|
| Traps | 2.23 (1.04–4.24) | 1.97 | porgies (69% of draws) |
| Dive | 3.22 (1.87–5.87) | 3.02 | spiny lobster (47%) |
| Hook and line | 2.36 (1.04–4.47) | 2.06 | porgies (77%) |
| Other | 4.63 (2.80–8.66) | 4.27 | queen triggerfish (100%) |

Porgies bind first for traps and hook-and-line. They are a small group with sparse survey data (porgies were absent from the 2015 NCRMP survey), so this ceiling is the least certain.

**Processes.**

* No-take areas leave 82–87% of each focus group's biomass fishable.
* Ghost fishing removed the equivalent of about 1% (lobster) to 10% (boxfishes) of landings over 1983–2024.
* Nursery indices changed by less than 3% over the history.

**Scenarios** (2043–2045, against Baseline):

* **SSP5-8.5** lowers MMSY by 23% for lobster, 46% for Parrotfish 2, 21% for queen triggerfish and 13% for shallow snappers. SSP2-4.5 roughly halves these losses.
* **Combined stress** has about the same effect as SSP5-8.5.
* **Open-access effort dynamics** raise P(overfishing) to 0.15 for lobster, 0.07 for shallow snappers and 0.05 for queen triggerfish. All other scenarios leave the calibrated groups at or below 3%.
* **Native seagrass loss** (2% per year) lowers lobster MMSY by 14% and shallow snappers by 18% through the nursery pathway.

**Validation** (compared with the same model without recruitment conditioning):

* **Held-out NCRMP 2021 biomass:** 11 of 12 groups lie inside the 90% predictive interval. The mean absolute log error falls from 0.74 to 0.68. Queen triggerfish is still outside: its 2021 survey biomass (892 t) lies above the prediction, but the log error falls from 1.60 to 1.23.
* **Held-out fishery-dependent CPUE:**
  - Queen triggerfish: the anomaly correlation rises from 0.59 to 0.80. The model now swings more than the nominal CPUE does, so MASE rises from 0.92 to 1.5. Nominal CPUE under hyperstability damps true changes.
  - Lobster: correlation −0.28 to −0.12, MASE 1.85 to 1.6. Lobster has no survey, so its deviations are unconditioned.
* **Leave-one-benchmark-out:**
  - Without its proxy, lobster is predicted at 242,000 lb (90% 82,000–920,000), which contains the proxy.
  - Queen triggerfish is predicted at 69,000 lb (28,000–166,000), 3.1× the assessment, outside the interval. The survey-anchored model sees more queen triggerfish biomass than the assessment implies. Either NCRMP detectability for this species is higher than the habitat-use prior assumes, or its yield fraction is lower.
* **Simulation self-test:** 90% interval coverage 0.83–0.93 across the 13 groups. Median bias is within ±4%, except squirrelfishes (+31%), whose high M makes them the most variable group.

**Formal sensitivity (Sobol').** 6,900 model evaluations (N = 300, 21 data-source factors), each with survey anchoring and prior recruitment deviations. For total trap-focus MMSY, the total-order indices are:

* recruitment variability: 0.44;
* survey biomass (sampling error and detectability): 0.36;
* natural mortality: 0.20;
* per-recruit life history x: 0.09;
* P/B, transfer efficiency and benthic NPP: 0.04 each;
* landings: 0.04.

Recruitment variability ranks first because surveys anchor productivity. An unknown recruitment pulse in the survey years changes the productivity the model infers from the survey biomass. It is large for every surveyed unit (ST 0.30–0.51) and near zero for units without surveys. In the calibration, the survey trends condition these deviations, which is where the improvement in held-out prediction comes from. Longer and more frequent surveys would shrink this factor further.

By unit:

* Survey biomass or recruitment variability is the top source for 16 of 18 units.
* Landings matter for angelfishes (0.24), shallow snappers (0.20) and queen triggerfish (0.14).
* For lobster and the unsurveyed units (yellowtail, deepwater snappers, jacks, pelagics), the energy budget matters: transfer efficiency 0.12–0.32, benthic NPP up to 0.13.

The earlier quantile-binning value-of-information analysis gives the same ordering.

**Posterior data influence.**

* The assessment MSY proxies dominate their own stocks. Removing the queen triggerfish proxy raises its median 2.5-fold and widens its interval 7×. Removing the lobster proxy raises lobster's median by 74% and widens it 7×.
* The new survey-trend terms shift each group's median by at most 10% (surgeonfishes).
* Each catch-feasibility constraint shifts its group's median by less than 8%.

**Structural uncertainty.** The ensemble was run before the recruitment component was added. Each of the 14 structural variants was calibrated separately (1,500 draws in three rounds; 131 minutes on four cores). ESS was 25–42 for every variant except `gulland_PB` (3). The anchored stocks are robust:

* lobster: pooled MMSY 139,000 lb (90% 92,000–209,000), between-variant CV 0.11;
* queen triggerfish: 31,000 lb (22,000–62,000), CV 0.27.

The surveyed reef-fish complexes vary more: Parrotfish 2 CV 0.24, shallow snappers 0.39, grunts 0.45. Most of that spread comes from two variants (variant medians against base):

* **Original form** (`gulland_PB`: x = 0.5 on P/B, Schaefer shape). MMSY rises 1.2× for lobster, 1.7× for Parrotfish 2, 2.1× for queen triggerfish, 2.5–3.4× for snappers, angelfishes, porgies and grunts, and 7× for groupers. This variant has ESS 3, so its medians are imprecise, but the direction is the effect of the theory correction.
* **No thermal effects.** Parrotfish 2 +74%, shallow snappers +35%, grunts +29%, lobster +11%.

Other variants:

* x −25% lowers MMSY by 8–25%.
* A closed lobster population leaves lobster unchanged, because its MSY proxy re-scales it.
* TTE 0.20 raises lobster MMSY by 35%; transfer efficiency matters most for unsurveyed stocks.
* Nursery, herbivory, ghost fishing, lionfish/*Sargassum*, Schaefer shape and food-web fraction each change trap-group MMSY by less than 25%. The herbivory feedback acts only in projections.

**Independent comparator.** The catch-only (CMSY-style) analysis agrees with the TTM for the assessed stocks:

* queen triggerfish: 28,300 lb (TTM 28,300; OFL 22,800);
* lobster: 117,000 lb (TTM 140,000; OFL 164,000).

It also agrees for angelfishes, grunts, porgies, groupers and shallow snappers (TTM/CMSY 0.7–1.3). It is far lower for squirrelfishes, wrasses and goatfishes. Their landings are tiny, and a catch-only method cannot see production that is not being harvested.

**Management strategy evaluation** (150 operating models, 2036–2045). Two status criteria are reported:

| Procedure | P(any focus group < 0.5 B_MSY), static | P(…), dynamic B₀ | Median focus catch (lb) | Effort multiplier |
|---|---|---|---|---|
| Status quo | 0.55 | 0.11 | 122,000 | 1.03 |
| 25% trap reduction | 0.55 | 0.11 | 111,000 | 0.96 |
| SPF effort-ceiling rule | 0.56 | 0.11 | 233,000 | 2.50 |
| SPF rule, +50% biased assessment | 0.57 | 0.11 | 298,000 | 3.14 |
| Catch-rate rule | 0.55 | 0.11 | 183,000 | 1.42 |

* **Static B_MSY.** With recruitment variability, short-lived and barely fished groups dip below a fixed 0.5 B_MSY in some years even with no fishing: boxfishes in 20% of operating models, squirrelfishes and surgeonfishes in 15%. The static criterion therefore counts natural fluctuation as overfishing.
* **Dynamic B₀.** The same operating model is simulated with no fishing at any time, under the same recruitment and environment, and status is judged against B_MSY relative to that path. The fishing-attributable risk is 0.11 under every procedure. It comes from shallow snappers, angelfishes and porgies (about 3% each), in operating models whose stocks are depleted by the reconstructed historical landings.
* **Procedures.** The procedures differ little in risk. The ceiling rule roughly doubles focus-group catch, and a 50% optimistic assessment raises effort to 3.1×. In closed-loop simulation, interannual variability, not the harvest rule, is now the dominant reason a stock falls below a fixed threshold.

**Ecosystem overfishing.** The Ryther index (0.18–0.19 t km⁻² yr⁻¹ in 2022–2024) is below the practical limit of 1. The Fogarty ratio (0.18–0.19‰) is below the 0.22–0.92‰ caution band.


## Calibration diagnostics

**Table. Importance-sampling diagnostics.**

| n_prior | ESS | ESS_raw | unique_resampled | max_weight | top10_weight_share | pareto_k_hat | weight_method |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 18,000 | 178.3 | 98.4 | 416.0 | 9.83e-03 | 0.098 | 0.938 | truncated |


![Figure (fig08). MMSY prior and SIR-conditioned posterior for calibrated stocks.](../../Projects/StThomas_Trap/output/figures/fig08_sir.png){width=100%}


## Energy budget

![Figure (fig01). Primary production entering the food web by habitat (median and 90% interval).](../../Projects/StThomas_Trap/output/figures/fig01_energy_budget.png){width=100%}


## Group reference points

**Table. Group reference points, Baseline, 2022–2024 (lb yr⁻¹).**

| Group | Status | MMSY p05 | MMSY p50 | MMSY p95 | P* target | Catch | B/B_MSY | P(overfishing) | P(overfished) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Below target | 94,688 | 139,959 | 209,247 | 132,244 | 35,337 | 2.37 | 0.000 | 0.000 |
| queen_conch | Outside focus (uncalibrated) | 2,306 | 16,025 | 64,816 | 12,453 | 0.697 | 0.00 | 0.000 | 0.943 |
| parrotfish_1 | Prohibited | 21,427 | 94,794 | 341,174 | 73,595 | 0.000 | 2.52 | 0.000 | 0.000 |
| parrotfish_2 | Below target | 193,742 | 452,390 | 2,497,695 | 382,447 | 26,932 | 2.63 | 0.000 | 0.004 |
| surgeonfishes | Below target | 95,371 | 391,960 | 1,762,377 | 325,192 | 3,582 | 2.63 | 0.000 | 0.004 |
| queen_triggerfish | Below target | 19,674 | 28,283 | 39,304 | 26,591 | 5,861 | 3.08 | 0.000 | 0.000 |
| grunts | Below target | 18,740 | 44,494 | 124,906 | 40,142 | 2,293 | 2.41 | 0.000 | 0.000 |
| snappers_shallow | Below target | 14,029 | 30,159 | 72,028 | 26,104 | 6,461 | 1.79 | 0.000 | 0.029 |
| yellowtail_snapper | Outside focus (uncalibrated) | 50,588 | 201,387 | 913,565 | 172,610 | 3,829 | 2.72 | 0.000 | 0.000 |
| snappers_deep | Outside focus (uncalibrated) | 7,274 | 53,864 | 540,210 | 41,696 | 5,765 | 1.08 | 0.000 | 0.480 |
| groupers_shallow | Below target | 23,849 | 52,346 | 128,255 | 46,834 | 6,673 | 2.54 | 0.000 | 0.000 |
| squirrelfishes | Below target | 28,795 | 165,156 | 705,853 | 133,497 | 711.3 | 2.90 | 0.000 | 0.010 |
| goatfishes | Below target | 6,354 | 30,174 | 90,322 | 24,303 | 1,281 | 2.38 | 0.000 | 0.002 |
| boxfishes | Below target | 4,075 | 12,345 | 43,231 | 11,085 | 872.2 | 2.18 | 0.000 | 0.037 |
| angelfishes | Below target | 8,630 | 17,576 | 43,220 | 15,440 | 639.2 | 1.65 | 0.000 | 0.026 |
| wrasses_hogfish | Below target | 1,178 | 3,675 | 10,780 | 2,984 | 93.8 | 2.75 | 0.000 | 0.000 |
| jacks | Outside focus (uncalibrated) | 54,981 | 248,692 | 1,477,761 | 200,503 | 2,996 | 2.66 | 0.000 | 0.007 |
| porgies | Below target | 260.1 | 591.2 | 1,832 | 518.5 | 252.7 | 2.18 | 0.033 | 0.000 |
| pelagics | Outside focus (uncalibrated) | 2,735 | 31,101 | 272,143 | 19,138 | 42,364 | 4.02 | 0.618 | 0.018 |


![Figure (fig02). Group MMSY intervals with current catch and management benchmarks.](../../Projects/StThomas_Trap/output/figures/fig02_group_mmsy.png){width=100%}


**Table. Comparison with management benchmarks.**

| group | metric | value_lb | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | ratio_MMSYp50_to_benchmark |
| --- | --- | --- | --- | --- | --- | --- |
| parrotfish_2 | ACL | 72,365 | 193,742 | 452,390 | 2,497,695 | 6.25 |
| pelagics | ACL | 86,633 | 2,735 | 31,101 | 272,143 | 0.36 |
| queen_conch | ACL | 50,000 | 2,306 | 16,025 | 64,816 | 0.32 |
| queen_triggerfish | ABC | 18,808 | 19,674 | 28,283 | 39,304 | 1.50 |
| queen_triggerfish | ACL | 18,808 | 19,674 | 28,283 | 39,304 | 1.50 |
| queen_triggerfish | OFL | 22,773 | 19,674 | 28,283 | 39,304 | 1.24 |
| queen_triggerfish | MSY_proxy | 22,025 | 19,674 | 28,283 | 39,304 | 1.28 |
| snappers_deep | ACL | 69,366 | 7,274 | 53,864 | 540,210 | 0.78 |
| snappers_shallow | ACL | 14,156 | 14,029 | 30,159 | 72,028 | 2.13 |
| spiny_lobster | OFL | 163,823 | 94,688 | 139,959 | 209,247 | 0.85 |
| spiny_lobster | ABC | 144,478 | 94,688 | 139,959 | 209,247 | 0.97 |
| spiny_lobster | ACL | 137,254 | 94,688 | 139,959 | 209,247 | 1.02 |
| spiny_lobster | MSY_proxy | 127,000 | 94,688 | 139,959 | 209,247 | 1.10 |


## Guild MMSY

**Table. Guild MMSY (lb yr⁻¹; draw-level sums).**

| name | MMSY_p50_lb | catch_lb | P_overfishing |
| --- | --- | --- | --- |
| Invertivores | 472,306 | 47,328 | 0.000 |
| Herbivores | 1,149,690 | 31,625 | 0.000 |
| Mesopredators | 237,432 | 10,130 | 0.000 |
| Piscivores | 400,410 | 13,892 | 0.000 |
| Pelagic piscivores | 31,101 | 42,364 | 0.618 |


## Gear effort ceilings and choke groups

**Table. Gear effort ceilings and choke groups.**

| gear | effort_ref | effort_multiplier_p05 | effort_multiplier_p50 | effort_multiplier_p95 | effort_multiplier_target | choke_group | P_choke | choke_alternatives |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| trap | 149.9 | 1.04 | 2.23 | 4.24 | 1.97 | porgies | 0.69 | porgies (69%); spiny_lobster (14%); snappers_shallow (11%); queen_triggerfish (3%); groupers_shallow (1%); goatfishes (1%); boxfishes (1%); parrotfish_2 (0%) |
| dive | 507.2 | 1.87 | 3.22 | 5.87 | 3.02 | spiny_lobster | 0.47 | spiny_lobster (47%); snappers_shallow (30%); queen_triggerfish (16%); groupers_shallow (4%); goatfishes (3%); parrotfish_2 (0%) |
| hook_line | 343.6 | 1.04 | 2.36 | 4.47 | 2.06 | porgies | 0.77 | porgies (77%); snappers_shallow (14%); queen_triggerfish (8%); groupers_shallow (2%) |
| other | 216.6 | 2.80 | 4.63 | 8.66 | 4.27 | queen_triggerfish | 1.00 | queen_triggerfish (100%) |


![Figure (fig07). Gear effort ceilings and choke groups.](../../Projects/StThomas_Trap/output/figures/fig07_effort_ceilings.png){width=100%}


## Ecological process diagnostics

**Table. Ecological process diagnostics (Baseline medians).**

| group | fishable_fraction | nursery_index_hist_end | nursery_index_proj_end | ghost_removals_hist_lb | landings_hist_lb | ghost_share_of_catch |
| --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 0.832 | 0.984 | 1.000 | 18,626 | 2,473,507 | 0.008 |
| parrotfish_2 | 0.829 | 0.990 | 1.000 | 364,823 | 5,924,259 | 0.062 |
| surgeonfishes | 0.825 | 1.000 | 1.000 | 58,426 | 843,656 | 0.069 |
| queen_triggerfish | 0.833 | 1.000 | 1.000 | 25,116 | 815,605 | 0.031 |
| grunts | 0.851 | 0.974 | 1.000 | 70,163 | 924,652 | 0.076 |
| snappers_shallow | 0.862 | 0.979 | 1.000 | 47,592 | 1,138,865 | 0.042 |
| groupers_shallow | 0.841 | 1.000 | 1.000 | 63,715 | 1,221,220 | 0.052 |
| squirrelfishes | 0.873 | 1.000 | 1.000 | 2,692 | 33,822 | 0.080 |
| goatfishes | 0.848 | 1.000 | 1.000 | 4,027 | 42,090 | 0.096 |
| boxfishes | 0.834 | 1.000 | 1.000 | 10,195 | 90,968 | 0.112 |
| angelfishes | 0.821 | 1.000 | 1.000 | 47,555 | 493,471 | 0.096 |
| wrasses_hogfish | 0.830 | 0.990 | 1.000 | 139.4 | 3,670 | 0.038 |
| porgies | 0.843 | 1.000 | 1.000 | 858.3 | 10,786 | 0.080 |


![Figure (fig06). Coral habitat quality.](../../Projects/StThomas_Trap/output/figures/fig06_coral_quality.png){width=100%}


## Scenarios

**Table. Scenario results for calibrated trap groups, 2043–2045.**

| Scenario | Group | MMSY p50 | Catch | B/B_MSY | P(overfishing) | Status |
| --- | --- | --- | --- | --- | --- | --- |
| Baseline | spiny_lobster | 172,818 | 44,978 | 2.37 | 0.009 | Below target |
| Baseline | parrotfish_2 | 560,435 | 31,901 | 2.38 | 0.000 | Below target |
| Baseline | surgeonfishes | 447,401 | 3,249 | 2.07 | 0.000 | Below target |
| Baseline | queen_triggerfish | 32,125 | 5,177 | 2.47 | 0.001 | Below target |
| Baseline | grunts | 50,537 | 2,520 | 2.28 | 0.000 | Below target |
| Baseline | snappers_shallow | 32,420 | 8,014 | 1.94 | 0.012 | Below target |
| Baseline | groupers_shallow | 58,047 | 7,329 | 2.37 | 0.000 | Below target |
| Baseline | squirrelfishes | 168,142 | 610.2 | 2.29 | 0.000 | Below target |
| Baseline | goatfishes | 34,333 | 1,425 | 2.24 | 0.000 | Below target |
| Baseline | boxfishes | 13,892 | 1,024 | 1.87 | 0.015 | Below target |
| Baseline | angelfishes | 19,133 | 930.2 | 2.30 | 0.000 | Below target |
| Baseline | wrasses_hogfish | 4,118 | 105.2 | 2.50 | 0.000 | Below target |
| Baseline | porgies | 687.5 | 257.9 | 1.94 | 0.104 | Below target |
| Climate_SSP245 | spiny_lobster | 153,488 | 40,450 | 2.38 | 0.018 | Below target |
| Climate_SSP245 | parrotfish_2 | 420,444 | 23,389 | 2.48 | 0.000 | Below target |
| Climate_SSP245 | surgeonfishes | 404,209 | 2,915 | 2.07 | 0.000 | Below target |
| Climate_SSP245 | queen_triggerfish | 28,815 | 4,808 | 2.56 | 0.001 | Below target |
| Climate_SSP245 | grunts | 43,071 | 2,197 | 2.34 | 0.000 | Below target |
| Climate_SSP245 | snappers_shallow | 29,881 | 7,611 | 2.05 | 0.012 | Below target |
| Climate_SSP245 | groupers_shallow | 51,680 | 6,904 | 2.52 | 0.000 | Below target |
| Climate_SSP245 | squirrelfishes | 162,020 | 588.5 | 2.32 | 0.000 | Below target |
| Climate_SSP245 | goatfishes | 30,496 | 1,294 | 2.25 | 0.000 | Below target |
| Climate_SSP245 | boxfishes | 12,157 | 890.0 | 1.86 | 0.015 | Below target |
| Climate_SSP245 | angelfishes | 17,389 | 837.5 | 2.39 | 0.000 | Below target |
| Climate_SSP245 | wrasses_hogfish | 3,708 | 95.3 | 2.54 | 0.000 | Below target |
| Climate_SSP245 | porgies | 617.5 | 233.1 | 1.90 | 0.104 | Below target |
| Climate_SSP585 | spiny_lobster | 133,453 | 36,714 | 2.43 | 0.019 | Below target |
| Climate_SSP585 | parrotfish_2 | 300,146 | 16,311 | 2.26 | 0.001 | Below target |
| Climate_SSP585 | surgeonfishes | 344,192 | 2,568 | 2.10 | 0.000 | Below target |
| Climate_SSP585 | queen_triggerfish | 25,443 | 4,372 | 2.69 | 0.001 | Below target |
| Climate_SSP585 | grunts | 35,052 | 1,836 | 2.42 | 0.000 | Below target |
| Climate_SSP585 | snappers_shallow | 28,165 | 7,007 | 2.10 | 0.017 | Below target |
| Climate_SSP585 | groupers_shallow | 43,629 | 6,074 | 2.62 | 0.000 | Below target |
| Climate_SSP585 | squirrelfishes | 148,427 | 546.0 | 2.38 | 0.000 | Below target |
| Climate_SSP585 | goatfishes | 26,876 | 1,110 | 2.23 | 0.000 | Below target |
| Climate_SSP585 | boxfishes | 10,624 | 802.2 | 1.85 | 0.015 | Below target |
| Climate_SSP585 | angelfishes | 15,257 | 757.9 | 2.40 | 0.000 | Below target |
| Climate_SSP585 | wrasses_hogfish | 3,442 | 85.7 | 2.60 | 0.000 | Below target |
| Climate_SSP585 | porgies | 531.7 | 212.6 | 1.97 | 0.104 | Below target |
| Major_hurricane_2030 | spiny_lobster | 171,222 | 44,281 | 2.30 | 0.009 | Below target |
| Major_hurricane_2030 | parrotfish_2 | 557,219 | 31,439 | 2.35 | 0.000 | Below target |
| Major_hurricane_2030 | surgeonfishes | 446,044 | 3,229 | 2.04 | 0.000 | Below target |
| Major_hurricane_2030 | queen_triggerfish | 32,053 | 5,044 | 2.42 | 0.001 | Below target |
| Major_hurricane_2030 | grunts | 50,475 | 2,493 | 2.20 | 0.000 | Below target |
| Major_hurricane_2030 | snappers_shallow | 32,255 | 7,731 | 1.91 | 0.012 | Below target |
| Major_hurricane_2030 | groupers_shallow | 57,796 | 7,084 | 2.33 | 0.000 | Below target |
| Major_hurricane_2030 | squirrelfishes | 167,754 | 607.4 | 2.28 | 0.000 | Below target |
| Major_hurricane_2030 | goatfishes | 34,242 | 1,391 | 2.20 | 0.000 | Below target |
| Major_hurricane_2030 | boxfishes | 13,864 | 1,011 | 1.86 | 0.015 | Below target |
| Major_hurricane_2030 | angelfishes | 19,094 | 888.7 | 2.24 | 0.000 | Below target |
| Major_hurricane_2030 | wrasses_hogfish | 4,115 | 101.0 | 2.42 | 0.000 | Below target |
| Major_hurricane_2030 | porgies | 685.6 | 255.3 | 1.91 | 0.104 | Below target |
| Trap_effort_plus30 | spiny_lobster | 172,792 | 45,983 | 2.36 | 0.019 | Below target |
| Trap_effort_plus30 | parrotfish_2 | 560,413 | 37,237 | 2.36 | 0.000 | Below target |
| Trap_effort_plus30 | surgeonfishes | 447,398 | 3,900 | 2.07 | 0.000 | Below target |
| Trap_effort_plus30 | queen_triggerfish | 32,124 | 5,388 | 2.46 | 0.001 | Below target |
| Trap_effort_plus30 | grunts | 50,537 | 3,054 | 2.26 | 0.000 | Below target |
| Trap_effort_plus30 | snappers_shallow | 32,415 | 8,791 | 1.92 | 0.012 | Below target |
| Trap_effort_plus30 | groupers_shallow | 58,030 | 8,323 | 2.36 | 0.000 | Below target |
| Trap_effort_plus30 | squirrelfishes | 168,141 | 734.6 | 2.29 | 0.000 | Below target |
| Trap_effort_plus30 | goatfishes | 34,333 | 1,780 | 2.22 | 0.000 | Below target |
| Trap_effort_plus30 | boxfishes | 13,892 | 1,310 | 1.85 | 0.029 | Below target |
| Trap_effort_plus30 | angelfishes | 19,133 | 1,181 | 2.30 | 0.000 | Below target |
| Trap_effort_plus30 | wrasses_hogfish | 4,118 | 113.7 | 2.49 | 0.000 | Below target |
| Trap_effort_plus30 | porgies | 687.5 | 299.9 | 1.88 | 0.117 | Below target |
| Trap_reduction_minus25 | spiny_lobster | 172,840 | 44,335 | 2.38 | 0.009 | Below target |
| Trap_reduction_minus25 | parrotfish_2 | 560,454 | 27,590 | 2.39 | 0.000 | Below target |
| Trap_reduction_minus25 | surgeonfishes | 447,403 | 2,721 | 2.07 | 0.000 | Below target |
| Trap_reduction_minus25 | queen_triggerfish | 32,125 | 5,000 | 2.47 | 0.001 | Below target |
| Trap_reduction_minus25 | grunts | 50,538 | 2,102 | 2.29 | 0.000 | Below target |
| Trap_reduction_minus25 | snappers_shallow | 32,424 | 7,323 | 1.96 | 0.008 | Below target |
| Trap_reduction_minus25 | groupers_shallow | 58,062 | 6,541 | 2.39 | 0.000 | Below target |
| Trap_reduction_minus25 | squirrelfishes | 168,143 | 506.5 | 2.29 | 0.000 | Below target |
| Trap_reduction_minus25 | goatfishes | 34,334 | 1,127 | 2.25 | 0.000 | Below target |
| Trap_reduction_minus25 | boxfishes | 13,892 | 780.6 | 1.90 | 0.002 | Below target |
| Trap_reduction_minus25 | angelfishes | 19,134 | 720.0 | 2.31 | 0.000 | Below target |
| Trap_reduction_minus25 | wrasses_hogfish | 4,118 | 96.9 | 2.50 | 0.000 | Below target |
| Trap_reduction_minus25 | porgies | 687.5 | 220.2 | 1.99 | 0.088 | Below target |
| Coral_disease_SCTLD | spiny_lobster | 170,752 | 44,639 | 2.37 | 0.009 | Below target |
| Coral_disease_SCTLD | parrotfish_2 | 556,536 | 31,390 | 2.38 | 0.000 | Below target |
| Coral_disease_SCTLD | surgeonfishes | 445,893 | 3,244 | 2.06 | 0.000 | Below target |
| Coral_disease_SCTLD | queen_triggerfish | 32,103 | 5,174 | 2.47 | 0.001 | Below target |
| Coral_disease_SCTLD | grunts | 50,485 | 2,504 | 2.27 | 0.000 | Below target |
| Coral_disease_SCTLD | snappers_shallow | 31,750 | 7,932 | 1.93 | 0.012 | Below target |
| Coral_disease_SCTLD | groupers_shallow | 57,319 | 7,229 | 2.36 | 0.000 | Below target |
| Coral_disease_SCTLD | squirrelfishes | 167,814 | 604.1 | 2.29 | 0.000 | Below target |
| Coral_disease_SCTLD | goatfishes | 34,275 | 1,423 | 2.24 | 0.000 | Below target |
| Coral_disease_SCTLD | boxfishes | 13,866 | 1,015 | 1.87 | 0.015 | Below target |
| Coral_disease_SCTLD | angelfishes | 18,827 | 918.5 | 2.29 | 0.000 | Below target |
| Coral_disease_SCTLD | wrasses_hogfish | 4,116 | 104.9 | 2.50 | 0.000 | Below target |
| Coral_disease_SCTLD | porgies | 687.3 | 257.6 | 1.94 | 0.104 | Below target |
| Combined_stress | spiny_lobster | 132,854 | 35,948 | 2.31 | 0.019 | Below target |
| Combined_stress | parrotfish_2 | 299,611 | 18,564 | 2.20 | 0.002 | Below target |
| Combined_stress | surgeonfishes | 341,682 | 2,968 | 2.07 | 0.000 | Below target |
| Combined_stress | queen_triggerfish | 25,327 | 4,438 | 2.62 | 0.001 | Below target |
| Combined_stress | grunts | 34,995 | 2,120 | 2.34 | 0.000 | Below target |
| Combined_stress | snappers_shallow | 28,096 | 7,414 | 2.00 | 0.018 | Below target |
| Combined_stress | groupers_shallow | 43,281 | 6,585 | 2.54 | 0.000 | Below target |
| Combined_stress | squirrelfishes | 149,514 | 654.6 | 2.34 | 0.000 | Below target |
| Combined_stress | goatfishes | 26,744 | 1,352 | 2.16 | 0.000 | Below target |
| Combined_stress | boxfishes | 10,576 | 1,004 | 1.77 | 0.032 | Below target |
| Combined_stress | angelfishes | 15,104 | 935.4 | 2.27 | 0.000 | Below target |
| Combined_stress | wrasses_hogfish | 3,433 | 91.8 | 2.53 | 0.000 | Below target |
| Combined_stress | porgies | 528.5 | 241.8 | 1.86 | 0.117 | Below target |
| MPA_expansion | spiny_lobster | 172,838 | 40,372 | 2.42 | 0.009 | Below target |
| MPA_expansion | parrotfish_2 | 560,453 | 28,032 | 2.39 | 0.000 | Below target |
| MPA_expansion | surgeonfishes | 447,403 | 2,797 | 2.07 | 0.000 | Below target |
| MPA_expansion | queen_triggerfish | 32,125 | 4,564 | 2.49 | 0.000 | Below target |
| MPA_expansion | grunts | 50,538 | 2,312 | 2.28 | 0.000 | Below target |
| MPA_expansion | snappers_shallow | 32,425 | 7,269 | 1.96 | 0.008 | Below target |
| MPA_expansion | groupers_shallow | 58,061 | 6,437 | 2.39 | 0.000 | Below target |
| MPA_expansion | squirrelfishes | 168,143 | 549.1 | 2.29 | 0.000 | Below target |
| MPA_expansion | goatfishes | 34,334 | 1,329 | 2.25 | 0.000 | Below target |
| MPA_expansion | boxfishes | 13,892 | 909.7 | 1.88 | 0.015 | Below target |
| MPA_expansion | angelfishes | 19,134 | 805.7 | 2.31 | 0.000 | Below target |
| MPA_expansion | wrasses_hogfish | 4,118 | 91.4 | 2.50 | 0.000 | Below target |
| MPA_expansion | porgies | 687.5 | 238.1 | 1.97 | 0.097 | Below target |
| Open_access_effort | spiny_lobster | 172,596 | 96,208 | 2.07 | 0.146 | Below target |
| Open_access_effort | parrotfish_2 | 560,280 | 77,018 | 2.24 | 0.013 | Below target |
| Open_access_effort | surgeonfishes | 447,376 | 7,724 | 2.06 | 0.000 | Below target |
| Open_access_effort | queen_triggerfish | 32,113 | 10,454 | 2.28 | 0.049 | Below target |
| Open_access_effort | grunts | 50,529 | 4,960 | 2.21 | 0.002 | Below target |
| Open_access_effort | snappers_shallow | 32,371 | 12,948 | 1.80 | 0.069 | Below target |
| Open_access_effort | groupers_shallow | 57,911 | 14,001 | 2.33 | 0.021 | Below target |
| Open_access_effort | squirrelfishes | 168,135 | 1,291 | 2.28 | 0.000 | Below target |
| Open_access_effort | goatfishes | 34,330 | 2,934 | 2.18 | 0.019 | Below target |
| Open_access_effort | boxfishes | 13,891 | 2,235 | 1.75 | 0.029 | Below target |
| Open_access_effort | angelfishes | 19,130 | 2,237 | 2.24 | 0.013 | Below target |
| Open_access_effort | wrasses_hogfish | 4,118 | 222.6 | 2.48 | 0.000 | Below target |
| Open_access_effort | porgies | 687.4 | 411.3 | 1.63 | 0.186 | Below target |
| Parrotfish_harvest_plus50 | spiny_lobster | 172,785 | 62,027 | 2.22 | 0.029 | Below target |
| Parrotfish_harvest_plus50 | parrotfish_2 | 560,407 | 38,531 | 2.35 | 0.001 | Below target |
| Parrotfish_harvest_plus50 | surgeonfishes | 447,397 | 3,851 | 2.07 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | queen_triggerfish | 32,121 | 6,717 | 2.41 | 0.007 | Below target |
| Parrotfish_harvest_plus50 | grunts | 50,535 | 2,641 | 2.27 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | snappers_shallow | 32,407 | 8,754 | 1.92 | 0.012 | Below target |
| Parrotfish_harvest_plus50 | groupers_shallow | 58,020 | 7,984 | 2.36 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | squirrelfishes | 168,140 | 610.2 | 2.29 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | goatfishes | 34,333 | 1,532 | 2.24 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | boxfishes | 13,892 | 1,024 | 1.87 | 0.015 | Below target |
| Parrotfish_harvest_plus50 | angelfishes | 19,133 | 971.2 | 2.30 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | wrasses_hogfish | 4,118 | 140.9 | 2.49 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | porgies | 687.5 | 257.9 | 1.94 | 0.104 | Below target |
| Seagrass_loss_Halophila | spiny_lobster | 148,535 | 38,746 | 2.27 | 0.009 | Below target |
| Seagrass_loss_Halophila | parrotfish_2 | 504,527 | 29,039 | 2.42 | 0.000 | Below target |
| Seagrass_loss_Halophila | surgeonfishes | 428,508 | 3,168 | 2.07 | 0.000 | Below target |
| Seagrass_loss_Halophila | queen_triggerfish | 30,476 | 5,117 | 2.56 | 0.001 | Below target |
| Seagrass_loss_Halophila | grunts | 39,783 | 2,049 | 2.40 | 0.000 | Below target |
| Seagrass_loss_Halophila | snappers_shallow | 26,492 | 7,162 | 2.13 | 0.015 | Below target |
| Seagrass_loss_Halophila | groupers_shallow | 57,470 | 7,223 | 2.38 | 0.000 | Below target |
| Seagrass_loss_Halophila | squirrelfishes | 168,160 | 610.4 | 2.29 | 0.000 | Below target |
| Seagrass_loss_Halophila | goatfishes | 31,492 | 1,325 | 2.28 | 0.000 | Below target |
| Seagrass_loss_Halophila | boxfishes | 12,959 | 934.9 | 1.88 | 0.015 | Below target |
| Seagrass_loss_Halophila | angelfishes | 19,135 | 930.3 | 2.30 | 0.000 | Below target |
| Seagrass_loss_Halophila | wrasses_hogfish | 3,682 | 98.2 | 2.61 | 0.000 | Below target |
| Seagrass_loss_Halophila | porgies | 630.7 | 243.1 | 1.97 | 0.104 | Below target |


![Figure (fig03). Scenario status matrix, 2043–2045.](../../Projects/StThomas_Trap/output/figures/fig03_scenario_status.png){width=100%}


![Figure (fig04). B/B_MSY trajectories by scenario.](../../Projects/StThomas_Trap/output/figures/fig04_bbmsy_trajectories.png){width=100%}


![Figure (fig05). MMSY trajectories by scenario.](../../Projects/StThomas_Trap/output/figures/fig05_mmsy_trajectories.png){width=100%}


## Validation

**Table. Leave-one-benchmark-out validation.**

| held_out | benchmark_lb | pred_p05 | pred_p50 | pred_p95 | PIT | inside90 | ratio_pred_to_benchmark | ess |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster MSY_proxy | 127,000 | 81,852 | 241,867 | 920,070 | 0.129 | TRUE | 1.904 | 220.9 |
| queen_triggerfish MSY_proxy | 22,025 | 28,199 | 68,688 | 166,221 | 0.010 | FALSE | 3.119 | 745.8 |


![Figure (fig13). Leave-one-benchmark-out predictions.](../../Projects/StThomas_Trap/output/figures/fig13_loo_benchmarks.png){width=100%}


**Table. Held-out index validation.**

| index | group | mode | n_obs | coverage50 | coverage90 | rmse_log | MASE_vs_naive | cor_anomaly |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| CPUE_QT_nominal | queen_triggerfish | scale-free anomalies (whole series held out) | 22.0 | 0.955 | 1.000 | 0.162 | 1.547 | 0.801 |
| CPUE_lobster_nominal | spiny_lobster | scale-free anomalies (whole series held out) | 34.0 | 0.853 | 1.000 | 0.244 | 1.641 | -0.122 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.342 |  |  |
| NCRMP_abs_surgeonfishes | surgeonfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.158 |  |  |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | absolute survey biomass (held-out year) | 1.000 | 0.000 | 0.000 | 1.229 |  |  |
| NCRMP_abs_grunts | grunts | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 1.012 |  |  |
| NCRMP_abs_snappers_shallow | snappers_shallow | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 0.917 |  |  |
| NCRMP_abs_groupers_shallow | groupers_shallow | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.096 |  |  |
| NCRMP_abs_squirrelfishes | squirrelfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.069 |  |  |
| NCRMP_abs_goatfishes | goatfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.495 |  |  |
| NCRMP_abs_boxfishes | boxfishes | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 1.160 |  |  |
| NCRMP_abs_angelfishes | angelfishes | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 0.971 |  |  |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.223 |  |  |
| NCRMP_abs_porgies | porgies | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 1.460 |  |  |


![Figure (fig12). Held-out index validation.](../../Projects/StThomas_Trap/output/figures/fig12_validation.png){width=100%}


**Table. Simulation self-test (100 replicates).**

| group | median_rel_error | MARE | coverage50 | coverage90 | median_ess |
| --- | --- | --- | --- | --- | --- |
| angelfishes | 0.026 | 0.301 | 0.52 | 0.83 | 1,090 |
| boxfishes | 0.029 | 0.487 | 0.48 | 0.88 | 1,090 |
| goatfishes | -0.032 | 0.549 | 0.43 | 0.86 | 1,090 |
| groupers_shallow | 0.011 | 0.362 | 0.50 | 0.88 | 1,090 |
| grunts | 0.042 | 0.401 | 0.48 | 0.87 | 1,090 |
| parrotfish_2 | 0.005 | 0.508 | 0.45 | 0.88 | 1,090 |
| porgies | -0.029 | 0.402 | 0.48 | 0.93 | 1,090 |
| queen_triggerfish | 0.011 | 0.137 | 0.53 | 0.91 | 1,090 |
| snappers_shallow | -0.022 | 0.312 | 0.51 | 0.83 | 1,090 |
| spiny_lobster | -0.042 | 0.161 | 0.49 | 0.93 | 1,090 |
| squirrelfishes | 0.307 | 0.649 | 0.47 | 0.87 | 1,090 |
| surgeonfishes | -0.014 | 0.525 | 0.46 | 0.90 | 1,090 |
| wrasses_hogfish | -0.030 | 0.531 | 0.45 | 0.85 | 1,090 |


## Formal sensitivity analysis by data source

Sobol' first-order (S1) and total-order (ST) indices of log reference-year MMSY, from 6,900 model evaluations (N = 300 base samples × 23 runs) with survey anchoring applied in every evaluation. The methods are described in the chapter on uncertainty, calibration, validation and robustness. The full per-unit tables, with public and private data sources for every FMP unit, are in Appendix F.

**Table. Sobol' first-order (S1) and total-order (ST) indices for log total trap-focus MMSY, by data source.**

| Rank | Data source (factor) | S1 | S1 90% CI | ST | ST 90% CI |
| --- | --- | --- | --- | --- | --- |
| 1 | recruitment variability | 0.338 | 0.26–0.42 | 0.437 | 0.37–0.52 |
| 2 | biomass surveys | 0.314 | 0.24–0.38 | 0.356 | 0.29–0.43 |
| 3 | natural mortality | 0.172 | 0.10–0.25 | 0.204 | 0.16–0.25 |
| 4 | life history x | 0.042 | 0.00–0.10 | 0.087 | 0.06–0.11 |
| 5 | production biomass | 0.032 | 0.00–0.07 | 0.044 | 0.02–0.08 |
| 6 | transfer efficiency | 0.057 | 0.02–0.10 | 0.040 | 0.02–0.07 |
| 7 | benthic npp | 0.033 | 0.00–0.09 | 0.038 | 0.02–0.07 |
| 8 | landings | 0.036 | 0.00–0.09 | 0.036 | 0.02–0.06 |
| 9 | biomass competitors | 0.019 | 0.00–0.04 | 0.035 | 0.02–0.05 |
| 10 | food web fraction | 0.000 | 0.00–0.04 | 0.033 | 0.01–0.06 |
| 11 | disturbance | 0.019 | 0.00–0.06 | 0.022 | 0.00–0.04 |
| 12 | environment | 0.005 | 0.00–0.03 | 0.021 | 0.01–0.04 |
| 13 | carbon conversion | 0.018 | 0.00–0.06 | 0.019 | 0.00–0.05 |
| 14 | pelagic npp | 0.023 | 0.00–0.06 | 0.015 | 0.00–0.04 |
| 15 | habitat areas | 0.000 | 0.00–0.02 | 0.009 | 0.00–0.01 |
| 16 | habitat preference | 0.006 | 0.00–0.02 | 0.009 | 0.01–0.01 |
| 17 | process error | 0.000 | 0.00–0.02 | 0.008 | 0.00–0.01 |
| 18 | diet | 0.000 | 0.00–0.01 | 0.006 | 0.00–0.01 |
| 19 | initial depletion | 0.000 | 0.00–0.00 | 0.003 | 0.00–0.01 |
| 20 | recruitment supply | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |
| 21 | coral herbivory | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |


![Figure (fig19). Sobol' first-order (S1) and total-order (ST) sensitivity indices by data source, with 90% bootstrap intervals.](../../Projects/StThomas_Trap/output/figures/fig19_sobol.png){width=100%}


**Table. The three most influential data sources for each harvested FMP group (Sobol' ST of log group MMSY).**

| Group | Top data source | ST1 | Second | ST2 | Third | ST3 |
| --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | biomass surveys | 0.28 | biomass competitors | 0.16 | benthic npp | 0.13 |
| queen_conch | biomass surveys | 0.55 | biomass competitors | 0.10 | production biomass | 0.07 |
| parrotfish_2 | recruitment variability | 0.48 | biomass surveys | 0.38 | natural mortality | 0.26 |
| surgeonfishes | recruitment variability | 0.51 | biomass surveys | 0.29 | natural mortality | 0.16 |
| queen_triggerfish | biomass surveys | 0.56 | recruitment variability | 0.32 | life history x | 0.19 |
| grunts | recruitment variability | 0.36 | biomass surveys | 0.31 | natural mortality | 0.19 |
| snappers_shallow | recruitment variability | 0.30 | natural mortality | 0.22 | landings | 0.20 |
| yellowtail_snapper | transfer efficiency | 0.28 | biomass surveys | 0.21 | production biomass | 0.18 |
| snappers_deep | biomass surveys | 0.37 | transfer efficiency | 0.25 | food web fraction | 0.08 |
| groupers_shallow | recruitment variability | 0.43 | biomass surveys | 0.40 | natural mortality | 0.21 |
| squirrelfishes | recruitment variability | 0.49 | biomass surveys | 0.28 | life history x | 0.13 |
| goatfishes | recruitment variability | 0.43 | biomass surveys | 0.40 | natural mortality | 0.22 |
| boxfishes | recruitment variability | 0.51 | biomass surveys | 0.29 | life history x | 0.15 |
| angelfishes | recruitment variability | 0.40 | natural mortality | 0.26 | landings | 0.24 |
| wrasses_hogfish | biomass surveys | 0.39 | recruitment variability | 0.37 | natural mortality | 0.22 |
| jacks | transfer efficiency | 0.32 | production biomass | 0.20 | biomass surveys | 0.13 |
| porgies | biomass surveys | 0.44 | recruitment variability | 0.38 | natural mortality | 0.21 |
| pelagics | biomass surveys | 0.35 | transfer efficiency | 0.31 | production biomass | 0.18 |


**Table. Posterior data influence: effect of removing each data source from the calibration (largest effect per source).**

| Data source removed | Most-affected group | Median MMSY shift | Interval width ratio | ESS without |
| --- | --- | --- | --- | --- |
| Assessment benchmark: queen_triggerfish | queen_triggerfish | +146% | 7.00 | 746.7 |
| Assessment benchmark: spiny_lobster | spiny_lobster | +74% | 7.18 | 204.4 |
| Landings (catch feasibility): all groups | wrasses_hogfish | +11% | 1.09 | 210.4 |
| Survey trends (recruitment deviations): surgeonfishes | surgeonfishes | +10% | 1.06 | 190.3 |
| Landings (catch feasibility): porgies | porgies | -7% | 0.98 | 181.3 |
| Landings (catch feasibility): boxfishes | boxfishes | -5% | 0.94 | 182.1 |
| NCRMP survey (anchoring residual): boxfishes | boxfishes | -5% | 0.94 | 179.9 |
| Survey trends (recruitment deviations): goatfishes | goatfishes | +5% | 1.04 | 180.7 |
| Survey trends (recruitment deviations): snappers_shallow | wrasses_hogfish | -3% | 1.02 | 184.6 |
| Landings (catch feasibility): spiny_lobster | boxfishes | -3% | 0.97 | 180.6 |
| Survey trends (recruitment deviations): grunts | grunts | +3% | 1.05 | 181.3 |
| Landings (catch feasibility): angelfishes | parrotfish_2 | +3% | 1.01 | 182.4 |
| Survey trends (recruitment deviations): parrotfish_2 | parrotfish_2 | +3% | 1.01 | 183.5 |
| Survey trends (recruitment deviations): queen_triggerfish | queen_triggerfish | -3% | 1.02 | 200.7 |
| NCRMP survey (anchoring residual): angelfishes | parrotfish_2 | +2% | 1.00 | 180.4 |


## Rank-regression sensitivity and structural uncertainty

**Table. Global sensitivity: six most influential inputs per output.**

| output | input | SRRC | PRCC | R2_rank_model |
| --- | --- | --- | --- | --- |
| MMSY_groupers_shallow | partition:groupers_shallow | 1.187 | 0.788 | 0.734 |
| MMSY_groupers_shallow | pb:groupers_shallow | 0.389 | 0.546 | 0.734 |
| MMSY_groupers_shallow | x_msy:groupers_shallow | 0.311 | 0.507 | 0.734 |
| MMSY_groupers_shallow | partition:snappers_shallow | -0.256 | -0.231 | 0.734 |
| MMSY_groupers_shallow | tte:colonized_pavement | 0.222 | 0.314 | 0.734 |
| MMSY_groupers_shallow | catch_expansion | 0.184 | 0.288 | 0.734 |
| MMSY_grunts | partition:grunts | 1.168 | 0.818 | 0.766 |
| MMSY_grunts | pb:grunts | 0.456 | 0.617 | 0.766 |
| MMSY_grunts | x_msy:grunts | 0.297 | 0.515 | 0.766 |
| MMSY_grunts | catch_expansion | 0.166 | 0.278 | 0.766 |
| MMSY_grunts | partition:angelfishes | -0.152 | -0.148 | 0.766 |
| MMSY_grunts | partition:snappers_shallow | -0.127 | -0.125 | 0.766 |
| MMSY_parrotfish_2 | partition:parrotfish_2 | 0.995 | 0.821 | 0.764 |
| MMSY_parrotfish_2 | x_msy:parrotfish_2 | 0.366 | 0.589 | 0.764 |
| MMSY_parrotfish_2 | partition:benthic_detritivores_filter | -0.301 | -0.484 | 0.764 |
| MMSY_parrotfish_2 | pb:parrotfish_2 | 0.250 | 0.432 | 0.764 |
| MMSY_parrotfish_2 | npp:colonized_pavement | 0.154 | 0.255 | 0.764 |
| MMSY_parrotfish_2 | npp:coral_reef | 0.132 | 0.240 | 0.764 |
| MMSY_queen_triggerfish | partition:queen_triggerfish | 1.230 | 0.818 | 0.743 |
| MMSY_queen_triggerfish | pb:queen_triggerfish | 0.356 | 0.529 | 0.743 |
| MMSY_queen_triggerfish | x_msy:queen_triggerfish | 0.334 | 0.546 | 0.743 |
| MMSY_queen_triggerfish | tte:colonized_pavement | 0.214 | 0.308 | 0.743 |
| MMSY_queen_triggerfish | partition:angelfishes | -0.182 | -0.168 | 0.743 |
| MMSY_queen_triggerfish | partition:groupers_shallow | -0.157 | -0.170 | 0.743 |
| MMSY_snappers_shallow | partition:snappers_shallow | 1.006 | 0.663 | 0.705 |
| MMSY_snappers_shallow | pb:snappers_shallow | 0.472 | 0.524 | 0.705 |
| MMSY_snappers_shallow | catch_expansion | 0.302 | 0.425 | 0.705 |
| MMSY_snappers_shallow | x_msy:snappers_shallow | 0.299 | 0.471 | 0.705 |
| MMSY_snappers_shallow | partition:groupers_shallow | -0.219 | -0.219 | 0.705 |
| MMSY_snappers_shallow | M:snappers_shallow | 0.214 | 0.340 | 0.705 |
| MMSY_spiny_lobster | partition:spiny_lobster | 0.536 | 0.837 | 0.879 |
| MMSY_spiny_lobster | x_msy:spiny_lobster | 0.236 | 0.556 | 0.879 |
| MMSY_spiny_lobster | pb:spiny_lobster | 0.216 | 0.525 | 0.879 |
| MMSY_spiny_lobster | partition:angelfishes | -0.200 | -0.265 | 0.879 |
| MMSY_spiny_lobster | partition:benthic_predatory_inverts | -0.144 | -0.302 | 0.879 |
| MMSY_spiny_lobster | partition:porgies | -0.099 | -0.164 | 0.879 |
| total_focus_MMSY | partition:surgeonfishes | 0.523 | 0.541 | 0.610 |
| total_focus_MMSY | partition:parrotfish_2 | 0.475 | 0.472 | 0.610 |
| total_focus_MMSY | partition:benthic_detritivores_filter | -0.246 | -0.332 | 0.610 |
| total_focus_MMSY | partition:squirrelfishes | 0.239 | 0.285 | 0.610 |
| total_focus_MMSY | npp:colonized_pavement | 0.233 | 0.296 | 0.610 |
| total_focus_MMSY | x_msy:parrotfish_2 | 0.191 | 0.284 | 0.610 |


![Figure (fig11). Global sensitivity of total focus-group MMSY.](../../Projects/StThomas_Trap/output/figures/fig11_sensitivity_total_focus_MMSY.png){width=100%}


**Table. Structural ensemble, pooled.**

| group | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | between_variant_cv |
| --- | --- | --- | --- | --- |
| spiny_lobster | 91,772 | 138,899 | 208,858 | 0.11 |
| queen_conch | 2,488 | 14,154 | 94,347 | 0.84 |
| parrotfish_1 | 28,791 | 96,477 | 308,019 | 0.18 |
| parrotfish_2 | 150,886 | 432,688 | 1,161,466 | 0.24 |
| surgeonfishes | 145,429 | 370,225 | 877,678 | 0.24 |
| queen_triggerfish | 21,620 | 31,319 | 62,031 | 0.27 |
| grunts | 18,884 | 41,492 | 112,571 | 0.45 |
| snappers_shallow | 16,590 | 30,877 | 70,392 | 0.39 |
| yellowtail_snapper | 46,958 | 187,130 | 685,213 | 0.59 |
| snappers_deep | 5,822 | 48,304 | 349,091 | 0.79 |
| groupers_shallow | 26,588 | 64,396 | 396,158 | 1.19 |
| squirrelfishes | 44,270 | 159,815 | 489,098 | 0.32 |
| goatfishes | 7,492 | 21,949 | 65,513 | 0.31 |
| boxfishes | 4,395 | 11,366 | 32,359 | 0.40 |
| angelfishes | 8,843 | 16,244 | 37,561 | 0.37 |
| wrasses_hogfish | 1,463 | 3,755 | 14,553 | 0.73 |
| jacks | 42,614 | 293,942 | 1,381,332 | 0.51 |
| porgies | 221.3 | 534.9 | 1,689 | 0.54 |
| pelagics | 1,465 | 25,504 | 252,561 | 0.95 |
| zooplankton | 22,229,625 | 57,952,138 | 164,282,198 | 0.21 |
| benthic_grazers | 4,454,670 | 16,123,197 | 61,165,916 | 0.23 |
| benthic_detritivores_filter | 46,158,523 | 86,447,066 | 159,721,228 | 0.20 |
| small_reef_fish | 1,036,080 | 3,171,857 | 9,877,910 | 0.26 |
| small_pelagics | 2,198,113 | 7,700,477 | 21,742,177 | 0.34 |
| other_reef_predators | 37,122 | 124,669 | 430,194 | 0.31 |
| sharks_apex | 7,355 | 37,845 | 175,017 | 0.71 |
| benthic_predatory_inverts | 5,557,625 | 14,516,502 | 35,958,910 | 0.30 |
| other_invertivore_fishes | 410,876 | 1,359,276 | 4,274,085 | 0.20 |
| squids_pelagic_predators | 112,771 | 496,276 | 1,901,192 | 0.45 |


**Table. Structural ensemble by variant (selected groups).**

| Variant | Group | MMSY p50 (lb) | ESS |
| --- | --- | --- | --- |
| base | spiny_lobster | 132,673 | 32.6 |
| base | parrotfish_2 | 391,671 | 32.6 |
| base | queen_triggerfish | 30,136 | 32.6 |
| base | wrasses_hogfish | 3,341 | 32.6 |
| base | porgies | 510.7 | 32.6 |
| gulland_PB | spiny_lobster | 155,103 | 3.2 |
| gulland_PB | parrotfish_2 | 647,420 | 3.2 |
| gulland_PB | queen_triggerfish | 63,153 | 3.2 |
| gulland_PB | wrasses_hogfish | 15,792 | 3.2 |
| gulland_PB | porgies | 1,715 | 3.2 |
| schaefer_shape | spiny_lobster | 140,184 | 27.3 |
| schaefer_shape | parrotfish_2 | 364,189 | 27.3 |
| schaefer_shape | queen_triggerfish | 29,646 | 27.3 |
| schaefer_shape | wrasses_hogfish | 3,144 | 27.3 |
| schaefer_shape | porgies | 599.4 | 27.3 |
| x_msy_low | spiny_lobster | 121,491 | 42.4 |
| x_msy_low | parrotfish_2 | 307,250 | 42.4 |
| x_msy_low | queen_triggerfish | 27,351 | 42.4 |
| x_msy_low | wrasses_hogfish | 2,848 | 42.4 |
| x_msy_low | porgies | 435.1 | 42.4 |
| closed_population | spiny_lobster | 133,329 | 25.6 |
| closed_population | parrotfish_2 | 488,068 | 25.6 |
| closed_population | queen_triggerfish | 29,786 | 25.6 |
| closed_population | wrasses_hogfish | 3,734 | 25.6 |
| closed_population | porgies | 418.5 | 25.6 |
| no_nursery | spiny_lobster | 138,149 | 32.9 |
| no_nursery | parrotfish_2 | 390,805 | 32.9 |
| no_nursery | queen_triggerfish | 30,014 | 32.9 |
| no_nursery | wrasses_hogfish | 3,064 | 32.9 |
| no_nursery | porgies | 507.5 | 32.9 |
| no_herbivory_feedback | spiny_lobster | 132,673 | 32.6 |
| no_herbivory_feedback | parrotfish_2 | 391,671 | 32.6 |
| no_herbivory_feedback | queen_triggerfish | 30,136 | 32.6 |
| no_herbivory_feedback | wrasses_hogfish | 3,341 | 32.6 |
| no_herbivory_feedback | porgies | 510.7 | 32.6 |
| no_ghost_fishing | spiny_lobster | 140,485 | 34.4 |
| no_ghost_fishing | parrotfish_2 | 396,485 | 34.4 |
| no_ghost_fishing | queen_triggerfish | 30,229 | 34.4 |
| no_ghost_fishing | wrasses_hogfish | 4,198 | 34.4 |
| no_ghost_fishing | porgies | 635.9 | 34.4 |
| no_lionfish_sargassum | spiny_lobster | 153,207 | 27.8 |
| no_lionfish_sargassum | parrotfish_2 | 360,823 | 27.8 |
| no_lionfish_sargassum | queen_triggerfish | 32,656 | 27.8 |
| no_lionfish_sargassum | wrasses_hogfish | 4,594 | 27.8 |
| no_lionfish_sargassum | porgies | 444.5 | 27.8 |
| tte_0.10 | spiny_lobster | 125,978 | 32.7 |
| tte_0.10 | parrotfish_2 | 462,141 | 32.7 |
| tte_0.10 | queen_triggerfish | 30,103 | 32.7 |
| tte_0.10 | wrasses_hogfish | 3,126 | 32.7 |
| tte_0.10 | porgies | 506.7 | 32.7 |
| tte_0.20 | spiny_lobster | 178,579 | 28.1 |
| tte_0.20 | parrotfish_2 | 404,072 | 28.1 |
| tte_0.20 | queen_triggerfish | 33,097 | 28.1 |
| tte_0.20 | wrasses_hogfish | 4,498 | 28.1 |
| tte_0.20 | porgies | 510.2 | 28.1 |
| no_thermal | spiny_lobster | 147,462 | 25.5 |
| no_thermal | parrotfish_2 | 681,059 | 25.5 |
| no_thermal | queen_triggerfish | 35,625 | 25.5 |
| no_thermal | wrasses_hogfish | 3,640 | 25.5 |
| no_thermal | porgies | 584.1 | 25.5 |
| fwf_low | spiny_lobster | 118,222 | 36.1 |
| fwf_low | parrotfish_2 | 429,650 | 36.1 |
| fwf_low | queen_triggerfish | 30,085 | 36.1 |
| fwf_low | wrasses_hogfish | 3,815 | 36.1 |
| fwf_low | porgies | 524.4 | 36.1 |
| fwf_high | spiny_lobster | 133,757 | 27.7 |
| fwf_high | parrotfish_2 | 404,745 | 27.7 |
| fwf_high | queen_triggerfish | 30,765 | 27.7 |
| fwf_high | wrasses_hogfish | 3,915 | 27.7 |
| fwf_high | porgies | 515.7 | 27.7 |


![Figure (fig15). Structural ensemble.](../../Projects/StThomas_Trap/output/figures/fig15_structural_ensemble.png){width=100%}


## Independent comparator

**Table. TTM MMSY vs catch-only MSY.**

| group | CMSY_p05_lb | CMSY_p50_lb | CMSY_p95_lb | r_p50 | n_viable | resilience | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | OFL_lb | ratio_TTM_to_catch_only |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| angelfishes | 11,379 | 17,598 | 25,836 | 0.08 | 3,329 | low | 8,630 | 17,576 | 43,220 |  | 1.00 |
| boxfishes |  |  |  |  | 1.000 | high | 4,075 | 12,345 | 43,231 |  |  |
| goatfishes | 1,422 | 1,909 | 2,488 | 0.38 | 6,245 | medium | 6,354 | 30,174 | 90,322 |  | 15.80 |
| groupers_shallow | 27,350 | 42,814 | 63,614 | 0.08 | 3,354 | low | 23,849 | 52,346 | 128,255 |  | 1.22 |
| grunts | 32,564 | 35,156 | 39,219 | 0.23 | 243.0 | medium | 18,740 | 44,494 | 124,906 |  | 1.27 |
| parrotfish_2 |  |  |  |  | 2.000 | high | 193,742 | 452,390 | 2,497,695 |  |  |
| porgies | 366.2 | 445.6 | 504.9 | 0.33 | 2,941 | medium | 260.1 | 591.2 | 1,832 |  | 1.33 |
| queen_triggerfish | 18,226 | 28,317 | 41,431 | 0.08 | 3,385 | low | 19,674 | 28,283 | 39,304 | 22,773 | 1.00 |
| snappers_shallow | 25,951 | 40,576 | 60,102 | 0.08 | 3,452 | low | 14,029 | 30,159 | 72,028 |  | 0.74 |
| spiny_lobster | 101,536 | 117,477 | 131,970 | 0.25 | 798.0 | medium | 94,688 | 139,959 | 209,247 | 163,823 | 1.19 |
| squirrelfishes | 1,392 | 1,620 | 1,826 | 0.86 | 3,187 | high | 28,795 | 165,156 | 705,853 |  | 101.94 |
| surgeonfishes |  |  |  |  | 3.000 | high | 95,371 | 391,960 | 1,762,377 |  |  |
| wrasses_hogfish | 86.2 | 139.1 | 191.6 | 0.11 | 5,735 | low | 1,178 | 3,675 | 10,780 |  | 26.42 |


![Figure (fig16). TTM MMSY vs catch-only MSY and OFLs.](../../Projects/StThomas_Trap/output/figures/fig16_method_comparison.png){width=100%}


## Value of information

**Table. Value of information by data stream (total focus MMSY).**

| output | data_stream | S1_max | S1_sum | top_input |
| --- | --- | --- | --- | --- |
| total_focus_MMSY | Biomass surveys (NCRMP / assessment B0) | 0.152 | 0.415 | partition:surgeonfishes |
| total_focus_MMSY | Natural mortality (life history / tagging) | 0.060 | 0.130 | M:parrotfish_2 |
| total_focus_MMSY | Life history (growth, maturity, selectivity) | 0.013 | 0.038 | x_msy:parrotfish_2 |
| total_focus_MMSY | Catch monitoring (landings, expansion) | 0.014 | 0.014 | catch_expansion |
| total_focus_MMSY | Trophic transfer efficiency | 0.009 | 0.013 | tte:colonized_pavement |
| total_focus_MMSY | Primary-production measurements | 0.007 | 0.010 | npp:colonized_pavement |
| total_focus_MMSY | Food-web / detritus flows | 0.005 | 0.007 | fwf:colonized_pavement |
| total_focus_MMSY | Production/biomass (Ecopath) | 0.004 | 0.006 | pb:spiny_lobster |
| total_focus_MMSY | Habitat mapping | 0.002 | 0.004 | area:colonized_pavement |
| total_focus_MMSY | Historical CPUE (1980s depletion) | 0.001 | 0.003 | init_dep:jacks |
| total_focus_MMSY | Hurricane and trap-loss impacts | 0.002 | 0.002 | dist_loss_mult |
| total_focus_MMSY | Lionfish / Sargassum effects | 0.001 | 0.001 | env:lionfish:parrotfish_2 |
| total_focus_MMSY | Other | 0.001 | 0.001 | c_to_ww |
| total_focus_MMSY | Larval connectivity / settlement | 0.000 | 0.000 | open_rec:spiny_lobster |
| total_focus_MMSY | Coral and herbivory dynamics | 0.000 | 0.000 | bleach_mort |


![Figure (fig17). Value of information by data stream.](../../Projects/StThomas_Trap/output/figures/fig17_value_of_information.png){width=100%}


## Management strategy evaluation

**Table. Closed-loop MSE performance (2036–2045).**

| procedure | P_any_focus_overfished | annual_P_any_focus_overfished | min_BBmsy_p05 | min_BBmsy_p50 | focus_catch_lb_p50 | catch_AAV_p50 | effort_mult_p50 | P_any_focus_overfished_dynB0 | min_BBmsy_dynB0_p50 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Status_quo | 0.553 | 0.243 | 0.00 | 0.48 | 121,778 | 0.099 | 1.03 | 0.107 | 1.948 |
| Trap_minus25 | 0.547 | 0.242 | 0.00 | 0.48 | 110,654 | 0.097 | 0.96 | 0.107 | 1.975 |
| SPF_ceiling | 0.560 | 0.249 | 0.00 | 0.48 | 232,567 | 0.133 | 2.50 | 0.107 | 1.760 |
| SPF_ceiling_biased | 0.573 | 0.265 | 0.00 | 0.47 | 297,859 | 0.128 | 3.14 | 0.113 | 1.517 |
| CPUE_HCR | 0.553 | 0.245 | 0.00 | 0.48 | 183,461 | 0.110 | 1.42 | 0.107 | 1.815 |


**Table. MSE: probability each focus group falls below 0.5 B_MSY.**

| procedure | group | P_overfished | min_BBmsy_p50 | P_overfished_dynB0 | min_BBmsy_dynB0_p50 |
| --- | --- | --- | --- | --- | --- |
| Status_quo | spiny_lobster | 0.000 | 1.65 | 0.000 | 2.696 |
| Status_quo | parrotfish_2 | 0.080 | 1.15 | 0.013 | 2.940 |
| Status_quo | surgeonfishes | 0.147 | 1.01 | 0.000 | 2.832 |
| Status_quo | queen_triggerfish | 0.000 | 1.98 | 0.000 | 2.613 |
| Status_quo | grunts | 0.020 | 1.47 | 0.013 | 2.692 |
| Status_quo | snappers_shallow | 0.033 | 1.51 | 0.027 | 2.266 |
| Status_quo | groupers_shallow | 0.000 | 1.84 | 0.000 | 2.557 |
| Status_quo | squirrelfishes | 0.153 | 1.01 | 0.000 | 3.043 |
| Status_quo | goatfishes | 0.027 | 1.35 | 0.000 | 2.827 |
| Status_quo | boxfishes | 0.200 | 0.87 | 0.000 | 2.747 |
| Status_quo | angelfishes | 0.033 | 1.52 | 0.033 | 2.531 |
| Status_quo | wrasses_hogfish | 0.007 | 1.74 | 0.000 | 2.784 |
| Status_quo | porgies | 0.033 | 1.28 | 0.027 | 2.313 |
| Trap_minus25 | spiny_lobster | 0.000 | 1.65 | 0.000 | 2.704 |
| Trap_minus25 | parrotfish_2 | 0.080 | 1.16 | 0.013 | 2.954 |
| Trap_minus25 | surgeonfishes | 0.147 | 1.01 | 0.000 | 2.833 |
| Trap_minus25 | queen_triggerfish | 0.000 | 1.99 | 0.000 | 2.620 |
| Trap_minus25 | grunts | 0.020 | 1.47 | 0.013 | 2.703 |
| Trap_minus25 | snappers_shallow | 0.033 | 1.52 | 0.027 | 2.285 |
| Trap_minus25 | groupers_shallow | 0.000 | 1.85 | 0.000 | 2.572 |
| Trap_minus25 | squirrelfishes | 0.153 | 1.01 | 0.000 | 3.044 |
| Trap_minus25 | goatfishes | 0.027 | 1.35 | 0.000 | 2.842 |
| Trap_minus25 | boxfishes | 0.180 | 0.88 | 0.000 | 2.774 |
| Trap_minus25 | angelfishes | 0.033 | 1.53 | 0.033 | 2.540 |
| Trap_minus25 | wrasses_hogfish | 0.007 | 1.74 | 0.000 | 2.786 |
| Trap_minus25 | porgies | 0.033 | 1.33 | 0.027 | 2.380 |
| SPF_ceiling | spiny_lobster | 0.000 | 1.47 | 0.000 | 2.282 |
| SPF_ceiling | parrotfish_2 | 0.080 | 1.11 | 0.013 | 2.837 |
| SPF_ceiling | surgeonfishes | 0.147 | 1.01 | 0.000 | 2.821 |
| SPF_ceiling | queen_triggerfish | 0.000 | 1.88 | 0.000 | 2.480 |
| SPF_ceiling | grunts | 0.020 | 1.43 | 0.013 | 2.657 |
| SPF_ceiling | snappers_shallow | 0.033 | 1.39 | 0.027 | 2.097 |
| SPF_ceiling | groupers_shallow | 0.000 | 1.80 | 0.000 | 2.474 |
| SPF_ceiling | squirrelfishes | 0.153 | 1.01 | 0.000 | 3.037 |
| SPF_ceiling | goatfishes | 0.027 | 1.33 | 0.000 | 2.774 |
| SPF_ceiling | boxfishes | 0.207 | 0.87 | 0.000 | 2.676 |
| SPF_ceiling | angelfishes | 0.033 | 1.52 | 0.033 | 2.510 |
| SPF_ceiling | wrasses_hogfish | 0.007 | 1.72 | 0.000 | 2.756 |
| SPF_ceiling | porgies | 0.040 | 1.19 | 0.027 | 1.996 |
| SPF_ceiling_biased | spiny_lobster | 0.000 | 1.40 | 0.000 | 2.112 |
| SPF_ceiling_biased | parrotfish_2 | 0.080 | 1.09 | 0.013 | 2.758 |
| SPF_ceiling_biased | surgeonfishes | 0.147 | 1.01 | 0.000 | 2.814 |
| SPF_ceiling_biased | queen_triggerfish | 0.000 | 1.87 | 0.000 | 2.398 |
| SPF_ceiling_biased | grunts | 0.020 | 1.42 | 0.013 | 2.623 |
| SPF_ceiling_biased | snappers_shallow | 0.040 | 1.38 | 0.027 | 2.020 |
| SPF_ceiling_biased | groupers_shallow | 0.000 | 1.77 | 0.000 | 2.416 |
| SPF_ceiling_biased | squirrelfishes | 0.153 | 1.00 | 0.000 | 3.030 |
| SPF_ceiling_biased | goatfishes | 0.027 | 1.31 | 0.000 | 2.723 |
| SPF_ceiling_biased | boxfishes | 0.207 | 0.85 | 0.000 | 2.576 |
| SPF_ceiling_biased | angelfishes | 0.033 | 1.51 | 0.033 | 2.498 |
| SPF_ceiling_biased | wrasses_hogfish | 0.007 | 1.71 | 0.000 | 2.741 |
| SPF_ceiling_biased | porgies | 0.080 | 1.11 | 0.033 | 1.742 |
| CPUE_HCR | spiny_lobster | 0.000 | 1.54 | 0.000 | 2.467 |
| CPUE_HCR | parrotfish_2 | 0.080 | 1.10 | 0.013 | 2.877 |
| CPUE_HCR | surgeonfishes | 0.147 | 1.01 | 0.000 | 2.825 |
| CPUE_HCR | queen_triggerfish | 0.000 | 1.95 | 0.000 | 2.548 |
| CPUE_HCR | grunts | 0.020 | 1.44 | 0.013 | 2.667 |
| CPUE_HCR | snappers_shallow | 0.033 | 1.48 | 0.027 | 2.174 |
| CPUE_HCR | groupers_shallow | 0.000 | 1.81 | 0.000 | 2.518 |
| CPUE_HCR | squirrelfishes | 0.153 | 1.01 | 0.000 | 3.038 |
| CPUE_HCR | goatfishes | 0.027 | 1.33 | 0.000 | 2.772 |
| CPUE_HCR | boxfishes | 0.200 | 0.84 | 0.000 | 2.676 |
| CPUE_HCR | angelfishes | 0.033 | 1.51 | 0.033 | 2.511 |
| CPUE_HCR | wrasses_hogfish | 0.007 | 1.72 | 0.000 | 2.768 |
| CPUE_HCR | porgies | 0.033 | 1.20 | 0.027 | 2.133 |


![Figure (fig18). Closed-loop management strategy evaluation.](../../Projects/StThomas_Trap/output/figures/fig18_mse.png){width=100%}


## Ecosystem-level indicators

**Table. Ecosystem-overfishing indices (selected years).**

| year | ryther_p50 | ryther_p05 | ryther_p95 | fogarty_permil_p50 | fogarty_permil_p05 | fogarty_permil_p95 | ryther_status | fogarty_status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 1,985 | 0.294 | 0.176 | 0.432 | 0.254 | 0.136 | 0.428 | below | caution |
| 1,995 | 0.461 | 0.301 | 0.717 | 0.449 | 0.251 | 0.728 | below | caution |
| 2,005 | 0.973 | 0.684 | 1.586 | 0.971 | 0.585 | 1.737 | below | above |
| 2,015 | 0.338 | 0.202 | 0.546 | 0.324 | 0.180 | 0.566 | below | caution |
| 2,022 | 0.193 | 0.122 | 0.287 | 0.186 | 0.101 | 0.314 | below | below |
| 2,023 | 0.184 | 0.115 | 0.286 | 0.178 | 0.101 | 0.317 | below | below |
| 2,024 | 0.180 | 0.111 | 0.282 | 0.186 | 0.100 | 0.316 | below | below |
| 2,045 | 0.238 | 0.122 | 0.521 | 0.218 | 0.108 | 0.446 | below | below |


![Figure (fig14). Ecosystem-overfishing indices.](../../Projects/StThomas_Trap/output/figures/fig14_eco_indices.png){width=100%}



# Discussion


## Interpretation of the St. Croix results

**Real data change the answer.** With published landings, the trap fishery is lightly exploited relative to the productivity that the energy budget and the NCRMP surveys imply. Every calibrated group is at about 2–3.4× B_MSY, and the median effort ceilings are about twice current trap and hook-and-line effort. The placeholder version of this case study identified hogfish, porgies and queen triggerfish as choke groups at current effort. That result came from placeholder landings: real wrasse landings are about 100 lb yr⁻¹, not thousands. The lesson for the framework is that the choke-group analysis is only as good as the species-by-gear landings it uses.

**Surveys now set the scale of the reef-fish complexes, and their detectability is the key unknown.** Anchoring the energy partition on NCRMP biomass replaced 1980s Ecopath priors with modern, stratified, design-based estimates. In the Sobol' analysis, the survey factor explains about half of the variance in total MMSY. Within it, the detectability prior (the share of each stock on the hard-bottom frame and visible to divers, CV 0.5) dominates the sampling error. The queen triggerfish comparison shows why this matters. Its survey biomass implies an MMSY 3.3× the assessment's equilibrium yield. A diver–trap or video calibration, and surveys of the deeper shelf, would address the largest single source of uncertainty in the model.

**Inter-annual dynamics need recruitment, and status needs a dynamic baseline.** The biomass-dynamic core responds to environmental change through carrying capacity, and biomass relaxes toward it at the population growth rate. Without explicit recruitment variability, the model was smoother than the surveys. AR(1) recruitment deviations scaled by natural mortality, and conditioned on survey trends in each draw, improved prediction of held-out data. The anomaly correlation with queen triggerfish CPUE rose from 0.59 to 0.80, and the error on the 2021 NCRMP survey fell. They also showed that the recruitment state in the survey years is itself a leading uncertainty (Sobol' ST 0.44 on total MMSY), because surveys anchor productivity. Annual, rather than biennial, surveys would reduce it directly.

The same realism changes how status should be judged. Short-lived, barely fished groups now dip below a fixed 0.5 B_MSY in some years without any fishing. Comparing each stock with its own unfished trajectory (dynamic B₀) separates fishing effects from natural variability.

**Theory still matters.** The per-recruit x on natural mortality gives yield fractions of 0.17–0.32, not Gulland's 0.5. Natural mortality and the life-history x together explain about a third of the variance in total MMSY. St. Croix otolith ages and TIP length data would therefore improve the estimates for every unit, not only the assessed ones.

**Lobster scale rests on its assessment.** Lobster has no survey. Its MMSY is set by the energy budget (NPP, transfer efficiency, competitor biomass) and calibrated by its MSY proxy. Without the proxy, the predictive interval is very wide (84,000–976,000 lb). Lobster density surveys would give an independent constraint.

**Climate effects are large but uncertain.** Projected MMSY declines of about 20–46% under SSP5-8.5 come mainly from the thermal-performance curves. These are realized-niche curves, so their magnitudes are assumptions (Appendix B, A18). They are tested by the `no_thermal` ensemble variant. The direction is robust.

**Management procedures.**

* Under current conditions, effort could roughly double before a calibrated group is overfished. The binding groups (porgies for traps and hook-and-line, lobster for diving) are the least well surveyed, so expanding effort should follow better data on them.
* The SPF effort-ceiling rule roughly doubles focus-group catch at a small increase in risk, and an optimistic assessment adds further risk.
* Against a dynamic B₀, the fishing-attributable risk is 11% under every procedure. It comes from shallow snappers, angelfishes and porgies in operating models depleted by the reconstructed historical landings. Trap management does not change it, so it calls for better landings and survey data for those units rather than tighter trap limits.


## What the model can and cannot say

CaribTTM answers one question: **how much yield can each part of the St. Croix food web sustain, given the energy its habitats produce and how that energy is shared?** Its strengths:

* **Absolute scale from energy, not catch history alone.** Primary production and transfer efficiency bound total yield independently of the landings record. NCRMP survey biomass, the assessments' MSY proxies and catch feasibility then set how it is shared. This is most valuable for the many unassessed complexes, where landings-only approaches cannot separate low productivity from low exploitation.
* **Explicit mechanisms for conditions that are changing.** Coral loss, warming, hurricanes, lionfish, *Sargassum*, nursery degradation and fishing on herbivores all enter through documented pathways. Their projected effects can be compared by scenario.
* **Consistency between the yield cap and the dynamics.** The x priors and production shapes come from the same per-recruit analysis. Status calls (B/B_MSY) and yield caps therefore rest on one theory.
* **Gear-level outputs.** Effort ceilings and choke groups translate group caps into the units a trap-fishery manager controls.

Its limitations are equally important:

* **Groups, not species.** Biomass pools cannot represent size structure, growth overfishing (except through the per-recruit priors), sex change in groupers and parrotfishes, or spawning-aggregation dynamics.
* **No functional responses.** Pools are shared by demand weight, not by predator–prey functional responses. Strong top-down effects such as predator release are represented only through bottom-up fishing feedback.
* **Absolute production rates are transferred.** Benthic NPP values come from other Caribbean (and, for the reef range, Indian Ocean) sites. Food-web fraction and TTE are not measured for St. Croix. Together these set the overall scale, which the two OFL anchors pin only for their own groups.
* **Placeholder fishery data.** Until real landings, effort and assessment indices are used, the unassessed complexes' MMSY, the gear choke analysis and the MSE are demonstrations of the method.
* **Spatial aggregation.** The shelf is one spatial unit, with habitats as compartments. Lang Bank, the north and south shelves and the no-take areas are not spatially explicit.

## Relationship to assessments

CaribTTM does not replace single-species assessments.

* **For the two assessed stocks**, it uses their equilibrium MSY proxies as anchors and adds ecosystem context: how their productive capacity depends on habitat, temperature and competitors, and how it may change. OFLs are compared but not fitted, because an OFL is a catch at F_MSY given current biomass, not an equilibrium MSY.
* **For unassessed complexes**, it gives an energetically bounded estimate that can be compared with ACLs and, once data allow, with data-limited assessments.

The independent catch-only comparator shows where the energy budget and the catch history agree or disagree. Disagreement identifies which assumptions drive a result.

## Issues a CIE panel is likely to raise

The project's review-readiness and code-review documents (Appendix D) map anticipated critiques to responses. The most substantive are:

1. **Is the absolute scale credible?** The answer rests on:
   - the MSY-proxy anchors, tested by leave-one-out;
   - NCRMP survey biomass, tested by the held-out 2021 survey;
   - the structural ensemble (TTE, food-web fraction, x, production shape);
   - the catch-only comparator.
2. **Is the posterior dominated by a few draws?** The effective sample size, Pareto-k diagnostic and weight-truncation flag are reported. Wider adaptive sampling, or a sequential Monte Carlo sampler, would increase precision.
3. **Are ecological effects double-counted?** Nursery, refuge, *Sargassum* and lionfish effects act multiplicatively on capacity. Their combined effect is bounded by the structural variants that switch each off.
4. **How were the remaining assumptions chosen, and do they matter?** Every assumption is listed with its value and basis (Appendix B). The formal Sobol' analysis ranks the data sources by how much MMSY variance they explain (Section 10; Appendix F).


# Assumptions

Every assumption is listed in Appendix B with:

* its value or form;
* its basis: a citation, data product or explicit expert judgement;
* its type: theory, data-derived, literature value, expert judgement, placeholder or statistical convention;
* how its influence is tested, and what would replace it.

The most consequential are:

1. **Absolute production.**
   - transferred benthic NPP rates (A26);
   - the food-web fraction (A4);
   - transfer efficiency (A3).
2. **Calibration.** The assessment MSY proxies are treated as observations of MMSY (C1). NCRMP survey biomass, through its detectability prior, anchors the reef-fish partition (C10). Reconstructed pre-2012 landings set the catch-feasibility constraint (B1, C12).
3. **Population theory.**
   - the per-recruit priors for x and B_MSY/B₀ (A6–A10), especially the steepness and trap-selectivity assumptions;
   - the open-recruitment fraction for lobster (A11).
4. **Ecological placeholder magnitudes.** Nursery elasticity, herbivory elasticity, lionfish and *Sargassum* effects, ghost-trap efficiency and no-take shares (A13, A16, A19, A20; B4, B5).

# Data needs and research priorities

What was replaced with public data and what remains assumed are listed below. The complete list of data requirements, with public and private sources by FMP unit and the model's formal sensitivity to each, is in Appendix F.



The St. Croix project now uses **public data** in place of almost all earlier placeholders: published landings, effort, expansion factors, survey biomass, assessment benchmarks and life history. This page records what was replaced, what remains assumed, and what is still needed.

The full list of requirements, with likely public and private sources for every FMP unit and the model's formal (Sobol') sensitivity to each source, is in **Data Requirements, Sources and Model Sensitivity**. Priorities below follow that analysis.

### A. Replaced with public data

| Input | Now from | Years |
|---|---|---|
| Lobster landings by gear | SEDAR91-DW-09 | 1975–2023 |
| Queen triggerfish landings and trips by gear | SEDAR80-WP-10 (Martinez-Rivera et al. 2022) | 1998–2019 |
| All-species landings and trips by gear | SEDAR80-WP-10 Tables 7–8 | 1998–2019 |
| Landings by FMP unit | NOAA ACL monitoring (historical Reef Fish and Queen Conch FMPs; St. Croix FMP) | 2012–2024 |
| Reporting expansion factor | SEDAR80-RD17 (Valle-Esquivel & Díaz 2004): 1.41 ± 32% | 1974–2002 |
| Fishery-independent biomass, 12 reef-fish units | NCRMP St. Croix fish surveys, stratified estimator (NCEI 0224406, 0176080, 0216069, 0270582) | 2015–2021 |
| Coral cover | NCRMP St. Croix benthic surveys (NCEI 0176081, 0215460, 0270849) | 2017–2021 |
| Lionfish density | NCRMP St. Croix fish surveys | 2015–2021 |
| No-take share of reef and pavement | NCRMP sample frame (Buck Island Reef NM; East End MP) | static |
| Assessment benchmarks | Equilibrium MSY proxies: lobster 127,000 lb (SEDAR 57 update), QT 22,025 lb (QT SAR 2024) | — |
| Validation indices | QT standardized visual survey (SEDAR80-WP-08), QT and lobster nominal CPUE | QT 1998–2019 (survey 2001–2019); lobster 1990–2023 |
| QT life history | St. Croix QT SAR 2024 (M 0.18, K 0.15, L∞ 43 cm, L50 21.4 cm) | — |
| Pelagic NPP | PFEG MODIS/VIIRS NPP ensemble (API); checks the computed index | satellite era |

### B. Still assumed (flagged in `data_status`)

| # | Item | Current assumption | What would replace it | Priority (Sobol') |
|---|---|---|---|---|
| B1 | Survey detectability / availability | share of habitat use on the hard-bottom frame, CV 0.5 | paired visual–trap or video calibration; deep-shelf (30–100 m) surveys | **H** (survey factor ST 0.54 on total MMSY) |
| B2 | Biomass of lobster, conch, deepwater snappers, yellowtail, pelagics | Opitz (1996) priors | DPNR/UVI lobster and conch surveys; SEAMAP-C; deepwater snapper index | **H** for those units |
| B3 | Natural mortality and growth of unassessed units | FishBase (Then et al. 2015) | St. Croix otolith ages (SEFSC); TIP lengths | **H** (M ST 0.18; x ST 0.16) |
| B4 | Landings by unit before 2012 (except lobster and QT) | all-species totals × 2012–2016 composition; 1983–1997 from expansion-report totals | SEFSC Caribbean Commercial Landings by species (confidential) | **H** for shallow snappers and angelfish (ST 0.3) |
| B5 | Gear split of reef-fish landings (except lobster, QT) | expert shares | SEFSC CCL gear codes | M (choke-group allocation) |
| B6 | Non-monitored groups after 2019 (boxfish, goatfish, wrasses, jacks, porgies) | 2016–2019 mean | SEFSC CCL | L |
| B7 | Effort outside 1998–2019 | derived from landings per trip | DPNR/SEFSC trip reports | L |
| B8 | Trap selectivity | L50 15 cm TL | TIP length compositions; mesh studies | M |
| B9 | Benthic NPP, food-web fraction, transfer efficiency | literature values | St. Croix metabolism and food-web studies | M (lobster, deepwater units) |
| B10 | East End Marine Park no-take share | 0.3 | GIS overlay of no-take zones | L |
| B11 | Ecological-process magnitudes (nursery, herbivory, lionfish and Sargassum effects, ghost fishing, hurricane losses) | expert-informed | see Ecological Review | L for MMSY; M for projections |
| B12 | Recreational and subsistence removals | none | household or recreational surveys | M |

### F. Already acquired automatically (no action needed; refresh with `acquire_project_data()`)

| Data | Source | Years |
|---|---|---|
| SST (annual mean) | NOAA Coral Reef Watch CoralTemp monthly; AVHRR Pathfinder 5.3 for 1983–84 (PIFSC OceanWatch ERDDAP) | 1983–2024 |
| Degree heating weeks (annual max) | NOAA Coral Reef Watch (PIFSC) | 1985–2024 |
| Pelagic NPP index | computed VGPM + Eppley-VGPM from ESA OC-CCI chlorophyll, CRW SST and SeaWiFS/MODIS PAR (PIFSC) | 1998–2024 (earlier years held at the mean) |
| Chlorophyll-a, Kd490 | ESA OC-CCI v6 (PIFSC) | 1998–2024 |
| SST and NPP projections | CMIP6 CESM2 + ACCESS-ESM1-5, SSP2-4.5 and SSP5-8.5, delta method (PIFSC) | 2025–2045 |
| Benthic habitat areas | NOAA NCCOS USVI 2002 benthic habitat map (ArcGIS REST) | static |
| Hurricane disturbances | NOAA NHC HURDAT2 | 1983–2024 |
| Pelagic Sargassum index | USF AFAI 7-day composites (NOAA AOML ERDDAP) | 2016–2024 |

Optional sources that are configured but disabled, because they need credentials or were unreachable from the development container:

* GLORYS12 bottom temperature (Copernicus Marine; free account).
* MOM6-NWA12 (NOAA CEFI THREDDS).
* Pre-computed PFEG NPP products. *(Now enabled: used to check the computed pelagic NPP index, r = 0.95.)*


# Conclusions


1. CaribTTM provides a habitat-resolved, energetically bounded and theory-consistent estimate of multispecies sustainable yield for every functional group, guild and gear in an island fishery. It carries full uncertainty propagation and the diagnostics a CIE review expects, including a formal Sobol' sensitivity analysis by data source.

2. The data pipeline is reproducible for every input that has a public source. That now includes the St. Croix landings, effort and expansion factors published in SEDAR documents and NOAA ACL monitoring, and the NCRMP reef-fish and benthic surveys, as well as the environmental products. The model can be applied to St. Thomas/St. John or Puerto Rico by changing a bounding box and a few input tables.

3. For St. Croix with public data, the trap fishery is lightly exploited: every calibrated group is at about 2–3.4× B_MSY. The model reproduces the lobster MSY proxy. Its survey-anchored estimate for queen triggerfish exceeds the assessment's, which points to survey detectability as the key uncertainty.

4. Recruitment variability conditioned on survey trends makes the model dynamic between years and improves prediction of held-out data. With that realism, stock status should be judged against a dynamic unfished baseline rather than a fixed B_MSY.

5. Climate warming is the largest projected stressor. Open-access effort, nursery loss and optimistic assessments are the main avoidable risks.

6. The highest-value data, ranked by formal sensitivity and detailed by FMP unit in *Data Requirements, Sources and Model Sensitivity*, are:
   * annual NCRMP surveys, calibration of their detectability, and surveys of the deeper shelf;
   * biomass surveys for lobster, conch and deepwater snappers;
   * St. Croix otolith ages and TIP lengths, for natural mortality, growth and selectivity;
   * confidential species-level landings by gear (SEFSC Caribbean Commercial Landings), to replace the pre-2012 composition reconstruction;
   * St. Croix benthic production and transfer-efficiency estimates, for the units without surveys.



# References {-}



### Framework

* Karnauskas, M., Woodstock, M., Agar, J., Solis, D., Vandermeulen, R. (2026). US Caribbean Application of Alternate Assessment Methods: An integrated trophic frontier framework for managing U.S. Caribbean fisheries. SEDAR103-DW-20. SEDAR, North Charleston, SC. 19 pp.
* Karnauskas, M., et al. (2026). An integrated trophic frontier framework for managing U.S. Caribbean fisheries. Presentation, SEDAR 103 Data Workshop, August 17–21, 2026.
* Southeast Integrated Ecosystem Assessment Program (2025). Caribbean Ecosystem Status Report. NOAA Tech. Memo. NMFS-792. 61 p.
* Caribbean Fishery Management Council (2016). Puerto Rico Commercial Snapper Unit 2 Federal Permit Program: Scoping document. NMFS.
* Caribbean Fishery Management Council (2019). Comprehensive Fishery Management Plan for the St. Croix Exclusive Economic Zone. Final rule: Federal Register 87(176), 13 Sep 2022 (2022-19409).

### Trophic transfer, MSY and data-limited methods

* Beddington, J. R., Cooke, J. G. (1983). The potential yield of fish stocks. FAO Fish. Tech. Pap. 242.
* Garcia, S., Sparre, P., Csirke, J. (1989). Estimating surplus production and maximum sustainable yield from biomass data when catch and effort time series are not available. Fisheries Research 8: 13–23.
* Gulland, J. A. (1971). The Fish Resources of the Ocean. Fishing News Books, West Byfleet.
* Kimura, D. K., Tagart, J. V. (1982). Stock reduction analysis, another solution to the catch equations. Can. J. Fish. Aquat. Sci. 39: 1467–1472.
* Lindeman, R. L. (1942). The trophic-dynamic aspect of ecology. Ecology 23: 399–417.
* Martell, S., Froese, R. (2013). A simple method for estimating MSY from catch and resilience. Fish and Fisheries 14: 504–514.
* McClanahan, T. R., et al. (2011). Critical thresholds and tangible targets for ecosystem-based management of coral reef fisheries. PNAS 108: 17230–17233.
* Munro, J. L., Williams, D. McB. (1985). Assessment and management of coral reef fisheries: biological, environmental and socio-economic aspects. Proc. 5th Int. Coral Reef Congr. 4: 545–581.
* Opitz, S. (1996). Trophic interactions in Caribbean coral reefs. ICLARM Tech. Rep. 43. 341 p.
* Pauly, D., Christensen, V. (1995). Primary production required to sustain global fisheries. Nature 374: 255–257.
* Randall, J. E. (1967). Food habits of reef fishes of the West Indies. Stud. Trop. Oceanogr. 5: 665–847.
* Rubin, D. B. (1988). Using the SIR algorithm to simulate posterior distributions. Bayesian Statistics 3: 395–402.
* Schaefer, M. B. (1954). Some aspects of the dynamics of populations important to the management of the commercial marine fisheries. Bull. Inter-Am. Trop. Tuna Comm. 1: 27–56.
* Walters, C. J., Christensen, V., Martell, S. J., Kitchell, J. F. (2005). Possible ecosystem impacts of applying MSY policies from single-species assessment. ICES J. Mar. Sci. 62: 558–568.
* Walters, C. J., Martell, S. J. D., Korman, J. (2006). A stochastic approach to stock reduction analysis. Can. J. Fish. Aquat. Sci. 63: 212–223.

### Stochastic production frontiers (downstream)

* Aigner, D., Lovell, C. A. K., Schmidt, P. (1977). Formulation and estimation of stochastic frontier production function models. J. Econometrics 6: 21–37.
* Kumbhakar, S. C., Lovell, C. A. K. (2000). Stochastic Frontier Analysis. Cambridge University Press.

### Primary production: pelagic

* Behrenfeld, M. J., Falkowski, P. G. (1997). Photosynthetic rates derived from satellite-based chlorophyll concentration. Limnol. Oceanogr. 42: 1–20.
* Ryan-Keogh, T. J., Thomalla, S. J., Chang, N., Moalusi, T. (2023). A new global oceanic multi-model net primary productivity data product. Earth Syst. Sci. Data 15: 4829–4848.
* Silsbe, G. M., Behrenfeld, M. J., Halsey, K. H., Milligan, A. J., Westberry, T. K. (2016). The CAFE model: A net production model for global ocean phytoplankton. Global Biogeochem. Cycles 30: 1756–1777.
* Westberry, T., Behrenfeld, M. J., Siegel, D. A., Boss, E. (2008). Carbon-based primary productivity modeling with vertically resolved photoacclimation. Global Biogeochem. Cycles 22: GB2024.

### Primary production: benthic (habitat-specific)

> Several entries below were compiled from a literature synthesis (NotebookLM) of Caribbean benthic productivity. Full titles, volumes and pages marked with partial details should be verified against the original publications before formal citation.

* Adey, W. H., Steneck, R. S. (1985). Highly productive eastern Caribbean reefs: synergistic effects of biological, chemical, physical, and geological factors. In: The Ecology of Coral Reefs (M. L. Reaka, ed.), NOAA Symp. Ser. Undersea Res. 3: 163–187. *(St. Croix fore-reef metabolism)*
* Cortés, J., et al. (2014). CARICOMP synthesis of seagrass productivity. *(as cited in van Tussenbroek et al. 2014)*
* Douglas, A. E. (2001). The productivity of corals. In: Oceanography (Vol. II), Encyclopedia of Life Support Systems (EOLSS).
* Duarte, C. M. (1990). Seagrass nutrient content. Mar. Ecol. Prog. Ser. 67: 201–207.
* Duarte, C. M., Marbà, N., Gacia, E., et al. (2010). Seagrass community metabolism: assessing the carbon sink capacity of seagrass meadows. Global Biogeochem. Cycles 24: GB4032.
* Eidens, C., Bayraktarov, E., Pizarro, V., Wilke, T., Wild, C. (2012, 2014). Seasonal upwelling stimulates primary production of Colombian Caribbean coral reefs. Proc. 12th ICRS; Coral Reefs.
* Gattuso, J.-P., Frankignoulle, M., Wollast, R. (1998). Carbon and carbonate metabolism in coastal aquatic ecosystems. Annu. Rev. Ecol. Syst. 29: 405–434.
* Gomis, E., Strydom, S., Foster, N. R., Montemayor, D., Mateo, M. A., Serrano, E., Serrano, O. (2025). Global estimates of seagrass blue carbon stocks in biomass and net primary production. Nature Communications 16: 9530.
* Hatcher, B. G. (1990). Coral reef primary productivity: a hierarchy of pattern and process. Trends Ecol. Evol. 5: 149–155.
* Lewis, J. B. (1977). Processes of organic production on coral reefs. Biol. Rev. 52: 305–347.
* López-Calderón, J., et al. (2013). Decadal monitoring of *Thalassia testudinum* growth, Bocas del Toro, Panama.
* Loría-Naranjo, M., Samper-Villarreal, J., Cortés, J. (2018). Long-term changes in seagrass at Cahuita, Costa Rica.
* Lugo, A. E., Snedaker, S. C. (1974). The ecology of mangroves. Annu. Rev. Ecol. Syst. 5: 39–64.
* Naumann, M. S., Jantzen, C., Haas, A. F., Iglesias-Prieto, R., Wild, C. (2013). Benthic primary production budget of a Caribbean reef lagoon (Puerto Morelos, Mexico). PLoS ONE 8: e82923.
* Paynter, C. K., Cortés, J., Engels, M. (2001). Biomass, productivity and density of the seagrass *Thalassia testudinum* at three sites in Cahuita National Park, Costa Rica. Rev. Biol. Trop. 49 (Suppl. 2): 265–272.
* Ramachandran Nair, P. V., Pillai, C. S. G. (1972). Primary productivity of some coral reefs in the Indian seas. Proc. Symp. Corals and Coral Reefs: 33–42.
* Rogers, C. S. (1979). The productivity of San Cristobal Reef, Puerto Rico. Limnol. Oceanogr. 24: 342–349.
* van Tussenbroek, B. I., et al. (2014). Caribbean-wide, long-term study of seagrass beds reveals local variations, shifts in community structure and occasional collapse. PLoS ONE 9: e90600.
* Wanders, J. B. W. (1976). The role of benthic algae in the shallow reef of Curaçao (Netherlands Antilles). I: Primary productivity in the coral reef. Aquat. Bot. 2: 235–270.

### St. Croix assessments, benchmarks and monitoring

* SEDAR (2019). SEDAR 57 – Caribbean Spiny Lobster (St. Croix). SEDAR, North Charleston, SC.
* SEFSC (2022). SEDAR 57 Stock Assessment Update – St. Croix Caribbean Spiny Lobster (SEDAR91-RD20); OFL/ABC adopted in Federal Register 2024-09227 (30 Apr 2024).
* SEDAR (2024). SEDAR 80 – U.S. Caribbean Queen Triggerfish. CFMC SSC April 2024 meeting summary (OFL/ABC); Framework Action 3 final rule, Federal Register 2026-05251 (18 Mar 2026).
* SEDAR (2025). SEDAR 84 – U.S. Caribbean Yellowtail Snapper, St. Croix.
* NOAA Fisheries. Annual Catch Limit Monitoring under the St. Croix Fishery Management Plan (web page; queen conch and pelagic ACLs and landings).
* NOAA NCCOS (2001). Benthic Habitat Maps of the U.S. Virgin Islands – St. Croix, prepared by visual interpretation from remote sensing imagery collected by NOAA, 1999.
* NOAA National Coral Reef Monitoring Program (NCRMP). Status of coral reefs in the U.S. Virgin Islands (benthic and fish monitoring, 2013–2023).
* NOAA Coral Reef Watch. Degree Heating Week products.
* Martinez-Rivera, S., et al. (2022). Commercial fishery landings of queen triggerfish (*Balistes vetula*) in the United States Caribbean, 1983–2019 (draft). SEDAR80-WP-10. SEDAR, North Charleston, SC. *(St. Croix QT landings and trips by gear, 1998–2019; all-species trips by gear)*
* Valle-Esquivel, M., Díaz, G. A. (2004). Preliminary estimation of reported landings, expansion factors and expanded landings for the commercial fisheries of the United States Virgin Islands. SEDAR80-RD17. *(St. Croix expansion factors 1974–2002)*
* SEDAR (2022). SEDAR80-WP-08. Fishery-independent reef fish visual survey population density and length composition for queen triggerfish in the U.S. Caribbean. *(standardized St. Croix QT index)*
* SEDAR (2022). SEDAR80-WP-06. Queen triggerfish commercial Trip Interview Program length compositions, St. Croix.
* SEFSC (2024). St. Croix Queen Triggerfish Stock Assessment Report (SAR), presented to the CFMC SSC, April 2024. *(M, growth, maturity; yield at F_SPR40%)*
* SEDAR (2025). SEDAR91-DW-09. Commercial landings of Caribbean spiny lobster in St. Croix. *(landings by gear, 1975–2023)*
* NOAA Fisheries. Historical annual catch limit monitoring under the Reef Fish and Queen Conch Fishery Management Plans, 2012–2019 (web pages).
* NOAA NCRMP (2016–2023). National Coral Reef Monitoring Program: USVI reef fish surveys, St. Croix 2015, 2017, 2019, 2021. NOAA NCEI accessions 0224406, 0176080, 0216069, 0270582; benthic surveys 0176081, 0215460, 0270849.
* Antoni (2017), on queen triggerfish genetic connectivity, as cited in the St. Croix QT SAR (SEFSC 2024). *(full reference not verified here; supports open recruitment for QT)*

### Ocean models

* Jean-Michel, L., et al. (2021). The Copernicus Global 1/12° Oceanic and Sea Ice GLORYS12 Reanalysis. Front. Earth Sci. 9: 698876.
* Ross, A. C., et al. (2023). A high-resolution ocean model for the Northwest Atlantic (MOM6-NWA12). Geosci. Model Dev. 16: 6943–6985.

### Robustness, validation and evidence synthesis

* Cochran, W. G. (1977). Sampling Techniques, 3rd ed. Wiley. *(stratified estimator for NCRMP data)*
* Froese, R., Binohlan, C. (2000). Empirical relationships to estimate asymptotic length, length at first maturity and length at maximum yield per recruit in fishes. J. Fish Biol. 56: 758–773.
* Froese, R., Pauly, D. (eds) (2024). FishBase, version 24.07 (www.fishbase.org); tables accessed via the rfishbase data release on Hugging Face (datasets/cboettig/fishbase).
* Kaschner, K., et al. (2019). AquaMaps: predicted range maps for aquatic species (temperature preferences via FishBase).
* Juman, R. A. (2005a). The structure and productivity of the *Thalassia testudinum* community in Bon Accord Lagoon, Tobago. Rev. Biol. Trop. 53 (Suppl. 1): 219–227. (Productivity 3.9–4.9 g DW m⁻² d⁻¹; a nutrient-enriched lagoon.)
* Juman, R. A. (2005b). Biomass, litterfall and decomposition rates for the fringed *Rhizophora mangle* forest lining the Bon Accord Lagoon, Tobago. Rev. Biol. Trop. 53 (Suppl. 1): 207–217.
* Link, J. S., Watson, R. A. (2019). Global ecosystem overfishing: clear delineation within real limits to production. Science Advances 5: eaav0474.
* McAllister, M. K., Ianelli, J. N. (1997). Bayesian stock assessment using catch-age data and the sampling-importance resampling algorithm. Can. J. Fish. Aquat. Sci. 54: 284–300.
* Mohn, R. (1999). The retrospective problem in sequential population analysis. ICES J. Mar. Sci. 56: 473–488.
* Morel, A., Huot, Y., Gentili, B., Werdell, P. J., Hooker, S. B., Franz, B. A. (2007). Examining the consistency of products derived from various ocean color sensors in open ocean (Case 1) waters. Remote Sens. Environ. 111: 69–88. *(Kd(PAR) from Kd(490))*
* NOAA NCEI (2022). ETOPO 2022 15 Arc-Second Global Relief Model. doi:10.25921/fd45-gt74.
* Owen, A., Zhou, Y. (2000). Safe and effective importance sampling. J. Am. Stat. Assoc. 95: 135–143.
* Saltelli, A., et al. (2008). Global Sensitivity Analysis: The Primer. Wiley.
* Saltelli, A., Annoni, P., Azzini, I., Campolongo, F., Ratto, M., Tarantola, S. (2010). Variance based sensitivity analysis of model output. Design and estimator for the total sensitivity index. Comput. Phys. Commun. 181: 259–270.
* Thorson, J. T., Jensen, O. P., Zipkin, E. F. (2014). How variable is recruitment for exploited marine fishes? A hierarchical model for testing life history theory. Can. J. Fish. Aquat. Sci. 71: 973–983.
* Jansen, M. J. W. (1999). Analysis of variance designs for model output. Comput. Phys. Commun. 117: 35–43.
* Jacques, J., Lavergne, C., Devictor, N. (2006). Sensitivity analysis in presence of model uncertainty and correlated inputs. Reliab. Eng. Syst. Saf. 91: 1126–1134. *(grouped Sobol' indices)*
* Sathyendranath, S., et al. (2019). An ocean-colour time series for use in climate studies: the experience of the Ocean-Colour Climate Change Initiative (OC-CCI). Sensors 19: 4285.
* Then, A. Y., Hoenig, J. M., Hall, N. G., Hewitt, D. A. (2015). Evaluating the predictive performance of empirical estimators of natural mortality rate using information on over 200 fish species. ICES J. Mar. Sci. 72: 82–92.
* Vehtari, A., Simpson, D., Gelman, A., Yao, Y., Gabry, J. (2024). Pareto smoothed importance sampling. J. Mach. Learn. Res. 25(72): 1–58 (arXiv:1507.02646, 2015).

### Ecological and fisheries-theory additions

* Adams, A. J., et al. (2006). Nursery function of tropical back-reef systems. Mar. Ecol. Prog. Ser. 318: 287–301.
* Albins, M. A. (2013). Effects of invasive Pacific red lionfish *Pterois volitans* versus a native predator on Bahamian coral-reef fish communities. Biol. Invasions 15: 29–43.
* Albins, M. A., Hixon, M. A. (2008). Invasive Indo-Pacific lionfish *Pterois volitans* reduce recruitment of Atlantic coral-reef fishes. Mar. Ecol. Prog. Ser. 367: 233–238.
* Beddington, J. R., Cooke, J. G. (1983). The potential yield of fish stocks. FAO Fish. Tech. Pap. 242.
* Clark, W. G. (1991). Groundfish exploitation rates based on life history parameters. Can. J. Fish. Aquat. Sci. 48: 734–750.
* Froese, R., Demirel, N., Coro, G., Kleisner, K. M., Winker, H. (2017). Estimating fisheries reference points from catch and resilience. Fish Fish. 18: 506–526.
* Green, S. J., Akins, J. L., Maljković, A., Côté, I. M. (2012). Invasive lionfish drive Atlantic coral reef fish declines. PLoS ONE 7: e32596.
* Harley, S. J., Myers, R. A., Dunn, A. (2001). Is catch-per-unit-effort proportional to abundance? Can. J. Fish. Aquat. Sci. 58: 1760–1772.
* Hu, C., Feng, L., Hardy, R. F., Hochberg, E. J. (2015). Spectral and spatial requirements of remote measurements of pelagic *Sargassum* macroalgae. Remote Sens. Environ. 167: 229–246.
* Kough, A. S., Paris, C. B., Butler, M. J. IV (2013). Larval connectivity and the international management of fisheries. PLoS ONE 8: e64970.
* Mace, P. M., Doonan, I. J. (1988). A generalised bioeconomic simulation model for fish population dynamics. NZ Fish. Assess. Res. Doc. 88/4.
* Maunder, M. N., Punt, A. E. (2004). Standardizing catch and effort data: a review of recent approaches. Fish. Res. 70: 141–159.
* Mumby, P. J., et al. (2004). Mangroves enhance the biomass of coral reef fish communities in the Caribbean. Nature 427: 533–536.
* Mumby, P. J., et al. (2006). Fishing, trophic cascades, and the process of grazing on coral reefs. Science 311: 98–101.
* Mumby, P. J., Hastings, A., Edwards, H. J. (2007). Thresholds and the resilience of Caribbean coral reefs. Nature 450: 98–101.
* Myers, R. A., Bowen, K. G., Barrowman, N. J. (1999). Maximum reproductive rate of fish at low population sizes. Can. J. Fish. Aquat. Sci. 56: 2404–2419.
* Nagelkerken, I., et al. (2002). How important are mangroves and seagrass beds for coral-reef fish? The nursery hypothesis tested on an island scale. Mar. Ecol. Prog. Ser. 244: 299–305.
* Oakley, J. E., O'Hagan, A. (2004). Probabilistic sensitivity analysis of complex models: a Bayesian approach. J. R. Stat. Soc. B 66: 751–769.
* Palomares, M. L. D., Pauly, D. (2019). On the creeping increase of vessels' fishing power. Ecol. Soc. 24: 31.
* Shertzer, K. W., Conn, P. B. (2012). Spawner-recruit relationships of demersal marine fishes: prior distribution of steepness. Bull. Mar. Sci. 88: 39–50.
* Smith, V. L. (1969). On models of commercial fishing. J. Polit. Econ. 77: 181–198.
* Stoner, A. W., Ray-Culp, M. (2000). Evidence for Allee effects in an over-harvested marine gastropod: density-dependent mating and egg production. Mar. Ecol. Prog. Ser. 202: 297–302.
* van Tussenbroek, B. I., et al. (2017). Severe impacts of brown tides caused by *Sargassum* spp. on near-shore Caribbean seagrass communities. Mar. Pollut. Bull. 122: 272–281.
* Wang, M., Hu, C., Barnes, B. B., Mitchum, G., Lapointe, B., Montoya, J. P. (2019). The great Atlantic *Sargassum* belt. Science 365: 83–87.
* Zhou, S., Yin, S., Thorson, J. T., Smith, A. D. M., Fuller, M. (2012). Linking fishing mortality reference points to life history traits: an empirical study. Can. J. Fish. Aquat. Sci. 69: 1292–1301.
* Casazza, T. L., Ross, S. W. (2008). Fishes associated with pelagic *Sargassum* and open water lacking *Sargassum* in the Gulf Stream off North Carolina. Fish. Bull. 106: 348–363.
* Schofield, P. J. (2010). Update on geographic spread of invasive lionfishes (*Pterois volitans* and *P. miles*) in the Western North Atlantic Ocean, Caribbean Sea and Gulf of Mexico. Aquat. Invasions 5 (Suppl. 1): S117–S122.

### Additional primary sources (code-review audit)

* Arthur, C., Sutton-Grier, A. E., Murphy, P., Bamford, H. (2014). Out of sight but not out of mind: harmful effects of derelict traps in selected U.S. coastal waters. Mar. Pollut. Bull. 86: 19–28.
* Clark, R., Pittman, S. J., Battista, T. A., Caldow, C. (eds) (2012). Survey and impact assessment of derelict fish traps in St. Thomas and St. John, U.S. Virgin Islands. NOAA Technical Memorandum NOS NCCOS 147.
* Duarte, C. M. (1991). Seagrass depth limits. Aquat. Bot. 40: 363–377.
* Eppley, R. W. (1972). Temperature and phytoplankton growth in the sea. Fish. Bull. 70: 1063–1085.
* Forsythe, W. C., Rykiel, E. J., Stahl, R. S., Wu, H., Schoolfield, R. M. (1995). A model comparison for daylength as a function of latitude and day of year. Ecol. Model. 80: 87–95.
* Gower, J., Young, E., King, S. (2013). Satellite images suggest a new *Sargassum* source region in 2011. Remote Sens. Lett. 4: 764–773.
* Ionides, E. L. (2008). Truncated importance sampling. J. Comput. Graph. Stat. 17: 295–311.
* Link, J. S., Watson, R. A. (2019). Global ecosystem overfishing: clear delineation within real limits to production. Sci. Adv. 5: eaav0474.
* Morel, A., Berthon, J.-F. (1989). Surface pigments, algal biomass profiles, and potential production of the euphotic layer: relationships reinvestigated in view of remote-sensing applications. Limnol. Oceanogr. 34: 1545–1562.
* Nair, P. V. R., Pillai, C. S. G. (1972). Primary productivity of some coral reefs in the Indian seas. Proc. Symp. Corals and Coral Reefs, Marine Biological Association of India: 33–42. *(Indian Ocean values, used only to bracket the reef NPP range)*
* Palomares, M. L. D., Bailly, N. (eds) (2024). SeaLifeBase, version 24.07 (www.sealifebase.org); AquaMaps temperature preferences for *Panulirus argus* and *Aliger gigas*.
* Renchen, G. F., Pittman, S. J., Brandt, M. E., et al. (2010). A field study of the ecological impacts of derelict fish traps in the US Virgin Islands. Proc. Gulf Caribb. Fish. Inst. 63. *(confirm page range)*
* Wang, M., Hu, C. (2016). Mapping and quantifying *Sargassum* distribution and coverage in the Central West Atlantic using MODIS observations. Remote Sens. Environ. 183: 350–367.
* Zhang, J., Stephens, M. A. (2009). A new and efficient estimation method for the generalized Pareto distribution. Technometrics 51: 316–325.
* Allen, K. R. (1971). Relation between production and biomass. J. Fish. Res. Board Can. 28: 1573–1581.
* Christensen, V., Walters, C. J. (2004). Ecopath with Ecosim: methods, capabilities and limitations. Ecol. Model. 172: 109–139.
* Fletcher, R. I. (1978). On the restructuring of the Pella-Tomlinson system. Fish. Bull. 76: 515–521.
* Pella, J. J., Tomlinson, P. K. (1969). A generalized stock production model. Inter-Am. Trop. Tuna Comm. Bull. 13: 419–496.
* Thorson, J. T., Cope, J. M., Branch, T. A., Jensen, O. P. (2012). Spawning biomass reference points for exploited marine fishes, incorporating taxonomic and body size information. Can. J. Fish. Aquat. Sci. 69: 1556–1568.


# Appendix A. Notation {-}

| Symbol | Meaning | Units |
|---|---|---|
| $A_h$ | area of habitat h | km² |
| NPP$_h$ | net primary production of habitat h | t C km⁻² yr⁻¹ |
| $f_h$ | food-web fraction of NPP | – |
| $c$ | carbon to wet weight | g WW g C⁻¹ |
| $E_{h,k}$ | production of trophic-level pool k in habitat h | t WW yr⁻¹ |
| $\tau_h$ | trophic transfer efficiency | – |
| $D_{ik}$ | diet fraction of group i from pool k | – |
| $\pi_{ih}$ | habitat preference | – |
| $w_i$ | demand weight (biomass density × P/B) | t km⁻² yr⁻¹ |
| $P_i$ | production of group i | t WW yr⁻¹ |
| $M_i$ | natural mortality | yr⁻¹ |
| $K_i$, $K_{0,i}$ | carrying capacity (prevailing; no fishing feedback) | t |
| $\rho_i$, $\bar Q_i$ | refuge exponent; habitat quality experienced | – |
| $\nu_i$, $N_i$ | nursery elasticity; nursery index | – |
| $x_i$ | MSY/(M·B₀) | – |
| $\beta_i$, $n_i$ | B_MSY/K; Pella–Tomlinson shape | – |
| $\phi_i$, $s_i$ | open-recruitment fraction; supply index | – |
| $C_i$, $G_i$, $I_i$ | catch; ghost-fishing removals; immigration | t yr⁻¹ |
| $q_{gi}$, $E_g$ | catchability; effort of gear g | yr⁻¹ per unit effort; trips |
| $f_i$ | fishable (non-no-take) fraction | – |
| $\Gamma$, $G$, $\gamma$ | herbivory multiplier on coral growth; grazing index; elasticity | – |
| MMSY | multispecies maximum sustainable yield, $x M K$ | t (lb) yr⁻¹ |

# Appendix B. Assumptions register {-}



This register lists every assumption in CaribTTM and the St. Croix case study. Each row gives:

* the value or form used;
* its **basis** (a citation where one exists, or "expert judgement");
* its **type**;
* how its influence is **tested** and what would **replace** it.

Each input row also carries its own `data_status` and `reference` columns in `Projects/StThomas_Trap/data/` (see St. Croix Input Values).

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

### A. Model structure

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
| A11 | Spiny lobster recruitment is mostly imported | φ = 0.8 ± 25% | Kough, Paris & Butler (2013) | L/P | ens: closed_population; data need G1 |
| A12 | The open-recruitment component relaxes to K at rate 2xM, so its yield at F = 2xM equals x·M·K | — | Model construction: keeps one reference-point definition. It understates an open population's MSY, which is conservative. | E | ens: closed_population |
| A13 | Capacity scales with nursery-habitat area × quality | elasticity ν = 0.2–0.5 | Nagelkerken et al. (2002); Mumby et al. (2004); Adams et al. (2006). Magnitudes are expert judgement. | E/P | ens: no_nursery; data need G3 |
| A14 | Capacity scales with structural refuge (coral cover) | ρ = 0–0.7 | Expert judgement | E | GSA; data need C8 |
| A15 | Relative habitat preferences | 0–1 matrix, CV 0.2 | Expert judgement from habitat descriptions (Randall 1967; FishBase/SeaLifeBase) | E | `pref_cv`; data need C7 |
| A16 | Coral recovery scales with herbivore grazing (projections only, capped at 2×) | γ = 1 ± 50% | Mumby et al. (2006, 2007). Magnitude is expert judgement. | E/P | ens: no_herbivory_feedback; data need G4 |
| A17 | Coral cover dynamics | growth 0.10 ± 30% yr⁻¹, cap 0.30, bleaching 3% per DHW above 4 °C-weeks | Literature-typical Caribbean values. Coral cover is observed in all historical years, so this matters only in projections. | L/E | CV; scenarios |
| A18 | Thermal responses follow AquaMaps temperature-preference curves (realized niche, not physiology) | Gaussian; σ = (max − min)/2 | FishBase / SeaLifeBase AquaMaps fields | D/E | ens: no_thermal |
| A19 | Lionfish reduce K of small-prey groups (−10%) and mesopredators (−5%) at full invasion | timeline 2009–2012 | Albins & Hixon (2008); Green et al. (2012); Albins (2013); Schofield (2010). Magnitudes are expert judgement. | E/P | ens: no_lionfish_sargassum; data need G6 |
| A20 | Sargassum degrades nursery groups (−3% K per index unit) and benefits pelagics (+3%) | AFAI index 2016–2024; 2011–2015 relative magnitudes | Index: data (Hu et al. 2015; AOML ERDDAP). Effects: van Tussenbroek et al. (2017); Casazza & Ross (2008). Magnitudes and pre-2016 values are placeholders. | D/E/P | ens: no_lionfish_sargassum; data need G7 |
| A21 | Seagrass and macroalgae production scale with bottom light from Kd490 | depths 4 m / 8 m; elasticity 1; held at 1 before 1998 | Kd(PAR) from Morel et al. (2007); light limitation (Duarte 1991). Depths and elasticity are assumptions. | D/E | Effect ±2%; not varied |
| A22 | Stressor effects combine multiplicatively | — | Multiplicative null model | E | Recommended interaction variant |
| A23 | Last year's catch is removed from the trophic-level pool it fed on (bottom-up fishing feedback only) | — | SEDAR103-DW-20 | T/E | Earlier ensemble: < 0.1% effect on trap groups |
| A24 | Inter-annual variability comes from AR(1) recruitment deviations, scaled by min(1, M), plus a small white-noise process error | σ_R 0.6, ρ 0.4; residual process SD 0.05 | Thorson et al. (2014) meta-analysis; recruitment replacing natural deaths | L/S | Sobol' factor `recruitment_variability`; held-out CPUE and NCRMP 2021 |
| A28 | Recruitment deviations are conditioned on survey trends through a linear-Gaussian approximation, with availability SD 0.2 added to survey error | linearized impulse responses; within-series contrasts | Kalman-type conditioning; exact for small deviations | S | Unit test recovers known deviations; held-out validation |
| A25 | Deeper-shelf (30–100 m) production is light-limited | NPP from Kd(PAR), PAR and a tanh P–I curve, CV 0.6 | Morel et al. (2007); ETOPO 2022 | D/E | CV |
| A26 | Benthic NPP rates transferred from Caribbean (and, for the reef range, Indian Ocean) studies | see habitats.csv | Adey & Steneck (1985, St. Croix); Naumann et al. (2013); Juman (2005); Wanders (1976); Gattuso et al. (1998); Nair & Pillai (1972) | L | CV 0.3–0.6; VOI; data need D2 |
| A27 | Carbon-to-wet-weight conversion | 9 ± 10% | Pauly & Christensen (1995) | L | CV |

### B. Fishery and observation processes

| ID | Assumption | Value / form | Basis | Type | Tested / replaced by |
|---|---|---|---|---|---|
| B1 | Reported landings understate removals by a constant factor | 1.41 ± 32% | St. Croix expansion factors 1974–2002 (SEDAR80-RD17, Valle-Esquivel & Díaz 2004); assumed constant after 2002 | D/E | CV; Sobol' factor `landings`; data need A3 |
| B2 | Landings and effort records have lognormal observation error | CV 0.2 / 0.1 | Expert judgement for self-reported trip tickets | E | CV |
| B3 | Catchability is constant and estimated from the last 3 historical years; projected F = qE | — | Standard effort-driven projection | S/E | MSE robustness |
| B4 | No-take areas remove a fixed share of each habitat from fishing. Historical catch is capped at 90% of fishable biomass per month, implicitly allowing spillover. | from the NCRMP sample frame | Buck Island Reef NM is all no-take (data). The no-take share of the East End Marine Park is assumed to be 0.3. | D/E | Scenario MPA_expansion; data need G2 |
| B5 | Derelict traps keep fishing | efficiency 0.2 ± 50%; half-life 1.5 yr; chronic loss 10% yr⁻¹; storm losses from disturbance templates | Chronic loss: Clark et al. (2012) data. Ghost fishing observed: Renchen et al. (2010); Arthur et al. (2014). Efficiency and half-life are placeholders. | D/P | ens: no_ghost_fishing; data need G5 |
| B6 | Fishery-dependent CPUE has catchability creep, and CPUE may be hyperstable | creep 2% yr⁻¹; β = 1 | Palomares & Pauly (2019); Harley et al. (2001) | L/E | Data need G9 |
| B7 | Initial (1983) depletion | B/K = 0.4–0.8 by group, CV 0.2–0.3 | Expert judgement | E | GSA; data need C10 |
| B8 | Hurricane losses (NPP, coral, traps, lobster production) and recovery half-lives | 25% / 15% / 60% / …, half-lives 1.5–2 yr; intensity CV 0.3; common loss multiplier CV 0.5 | Placeholders; intensity from HURDAT2 data | P/D | CV; data need E2 |
| B9 | Effort responds to catch rate only in the Open_access_effort scenario | elasticity 0.5 | Smith (1969) | T/E | Scenario |

### C. Calibration and statistics

| ID | Assumption | Value / form | Basis | Type | Tested / replaced by |
|---|---|---|---|---|---|
| C1 | **An equilibrium MSY proxy from each assessment is treated as an observation of MMSY** (2022–2024 mean) with lognormal CV 0.25 | lobster 127,000 lb (SEDAR 57 update); queen triggerfish 22,025 lb (yield at F_SPR40%, QT SAR 2024) | These are equilibrium quantities, unlike OFLs (F_MSY × current biomass), which are kept for comparison only. The SPR40% proxy for queen triggerfish is itself an assumption of the assessment. | S/E | Leave-one-benchmark-out validation; `data_influence()` |
| C2 | Historical landings must be supportable (stock-reduction logic) | penalty on the largest annual shortfall, CV 0.25 | Kimura & Tagart (1982); Walters et al. (2006); Martell & Froese (2013) | T | Self-test; feasibility diagnostics |
| C3 | Only trap-fishery groups and assessed stocks constrain calibration; others are carried but not calibrated | 13 + 2 groups | Project scope | E | Reported as "Outside focus (uncalibrated)" |
| C4 | 1980s Opitz (1996) Ecopath biomasses, scaled by the mass-balance factor 0.239, centre the 1983 partition priors | lognormal CV 0.5 (1.0 where weak) | Opitz (1996) | L/E | Wide CVs; VOI; data need C1 |
| C5 | Group P/B is the geometric mean of Opitz (1996) P/B and FishBase M | CV = max(0.25, \|log ratio\| / 2) | Opitz (1996); Then et al. (2015) | L | CV |
| C6 | The posterior is represented by importance-weighted prior draws | adaptive factorized proposals; Pareto smoothing, or truncation when k ≥ 0.7 | Owen & Zhou (2000); Vehtari et al. (2024); Ionides (2008) | S | ESS, Pareto k and raw ESS reported |
| C7 | Reference period and management percentile | 2022–2024; P* = 0.40 | SEDAR103-DW-20 example | E | Settings |
| C8 | Status thresholds | overfished if B < 0.5 B_MSY; Ryther ≈ 1 (3 extreme) t km⁻² yr⁻¹; Fogarty 0.22–0.92‰ | MSST proxy; Link & Watson (2019) | L | — |
| C9 | Fishery-dependent CPUE (QT, lobster) and the standardized QT survey index are held out (role = validate), not fitted | — | Hyperstability and creep make CPUE a weak abundance index; holding it out allows an honest validation | S | Out-of-sample validation |
| C10 | **NCRMP absolute biomass anchors the energy partition of surveyed groups** (2015–2019; 2021 held out) | detectability q ~ lognormal(habitat-use share on the survey frame, CV 0.5) | Stratified estimator (Cochran 1977). The detectability prior (share of habitat use on reef and pavement, full detectability within the frame) is an assumption. | D/E | Sobol' factor `biomass_surveys`; 2021 validation; residual misfit penalized (SD 0.1) |
| C11 | The 2017 NCRMP survey uses the 2019 sample frame (NTOT) | — | The 2017 data package has no NTOT table | E | Small effect: frames differ by < 2% (2015 231.5 km², 2019 and 2021 235.3 km²) |
| C12 | Landings composition before 2012 equals the 2012–2016 species-group shares. Totals for 1983–1997 come from expansion-report totals; non-monitored groups after 2019 equal their 2016–2019 mean. | — | No species-level public landings before 2012 (except QT and lobster) | E | Sobol' factor `landings`; data need A1 |
| C13 | Gear split of reef-fish landings (other than QT and lobster) | expert shares by group | No public gear split by species group | E | Data need A1 |

### D. Decision tools

| ID | Assumption | Value / form | Basis | Type |
|---|---|---|---|---|
| D1 | Catch-only comparator: Schaefer dynamics; resilience range from M; start depletion 0.5–0.9; end depletion 0.2–0.8 | — | Martell & Froese (2013); Froese et al. (2017) defaults | L/E |
| D2 | Value of information uses first-order (main-effect) variance shares; interactions are ignored | 20 quantile bins, bias-corrected | Saltelli et al. (2008); Oakley & O'Hagan (2004) | S |
| D5 | Sobol' indices are computed over the prior (with survey anchoring) for grouped factors, one per data source; outputs are log MMSY | N base samples × (20 + 2) runs; bootstrap intervals | Saltelli et al. (2010); Jansen (1999); Jacques et al. (2006). Grouping inputs by data source is a modelling choice. | S |
| D3 | MSE assessment error and decision rules | MMSY CV 0.3 (and a +50% bias case); every 3 years; ±25% change cap; P* = 0.4 | Expert judgement; typical of data-limited MSE | E |
| D4 | MSE operating models are the SIR-retained draws under the Baseline scenario | 150 draws | — | S |

### Where assumptions are stated

* **Input files:** every row has `data_status` (derived / published / API / PLACEHOLDER / ASSUMPTION) and `reference`. `settings.csv` notes label ASSUMPTION and PLACEHOLDER values.
* **Placeholders to replace:** Data Needs (A1–G9).
* **Process-level rationale and gaps:** Ecological Review.
* **Equations:** Model Description.


# Appendix C. Complete St. Croix input tables {-}

The tables below are generated from `Projects/StThomas_Trap/data/` and are the inputs used for the results in Section 10.



Generated by `docs/build_input_tables.R` from `Projects/StThomas_Trap/data/`. Do not edit by hand.
Values flagged `PLACEHOLDER` must be replaced with real data before management use.

### settings.csv

| key | value | notes |
| --- | --- | --- |
| project_name | St. Croix trap fishery case study | Shown in outputs |
| hist_start | 1983 | First historical year: start of the commercial landings series used in SEDAR 80 (1983-2019); public satellite SST from 1981 (Pathfinder) / 1985 (CRW) |
| hist_end | 2024 | Last historical year; reference points use the final ref_years |
| proj_end | 2045 | Final projection year (effort-driven) |
| ref_years | 3 | Years averaged for reference points (2022-2024) |
| substeps | 12 | Monthly Euler steps for biomass dynamics |
| c_to_ww | 9 | g wet weight per g C (Pauly & Christensen 1995) |
| c_to_ww_cv | 0.1 | ASSUMPTION: 10% uncertainty on the C:WW conversion |
| n_draws | 6000 | Monte Carlo draws per sampling round (prior + adaptive rounds) |
| seed | 103 | Random seed (SEDAR 103) |
| diet_concentration | 40 | Dirichlet concentration for diet uncertainty |
| catch_expansion | 1.41 | Mean St. Croix expansion factor EF1 1983-2002 = 1.41 (SEDAR80-RD17 Table 21; EF1 understates non-reporting) |
| catch_expansion_cv | 0.32 | CV of annual EF1 1983-2002 (SEDAR80-RD17) |
| fishing_feedback | TRUE | Remove previous-year catch from TL pools |
| pstar | 0.40 | Percentile of MMSY used as management target (SEDAR103-DW-20 example) |
| gear_alloc_method | catch_share | catch_share or slide |
| q_years | 3 | Years used to estimate projection catchability |
| coral_growth | 0.10 | Coral cover intrinsic growth (yr-1) |
| coral_max_cover | 0.30 | Coral cover carrying capacity (proportion) |
| bleach_dhw_threshold | 4 | DHW (degC-weeks) where bleaching mortality starts |
| bleach_mort_per_dhw | 0.03 | Proportional coral loss per DHW above threshold |
| bleach_mort_cv | 0.3 | ASSUMPTION: 30% uncertainty on bleaching mortality per DHW |
| dhw_variable | dhw | Covariate name holding annual max DHW |
| sir_resample | 2000 | Number of SIR resamples (0 = off) |
| index_min_cv | 0.2 | Minimum CV applied to index observations |
| sir_catch_feasibility | TRUE | Stock-reduction-analysis penalty when simulated stock cannot support observed landings |
| catch_feasibility_cv | 0.25 | Tolerance of the catch-feasibility penalty (self-reported landings with ~20% error) |
| bbmsy_overfished | 0.5 | B/BMSY threshold for Overfished status (MSST proxy) |
| domain_lon_min | -65.0 | St. Croix shelf bounding box (data acquisition) |
| domain_lon_max | -64.4 | St. Croix shelf bounding box (east) |
| domain_lat_min | 17.6 | St. Croix shelf bounding box (south) |
| domain_lat_max | 17.95 | St. Croix shelf bounding box (north) |
| use_acquired | TRUE | Merge API-acquired data in data/acquired/ (user values take precedence) |
| landings_cv | 0.2 | Observation CV of each landings record (self-reported trip tickets) |
| effort_cv | 0.1 | Observation CV of each effort record |
| pref_cv | 0.2 | CV on habitat preferences |
| coral_growth_cv | 0.3 | ASSUMPTION: 30% uncertainty on intrinsic coral growth |
| disturbance_loss_cv | 0.5 | Uncertainty (CV) of a common multiplier on hurricane loss magnitudes (placeholder losses) |
| holdout_from_year |  | Set (e.g. 2015) to hold later index observations out of calibration; validation designs are also evaluated by re-weighting |
| ryther_low | 1 | Practical not-to-exceed Ryther index ~1 t/km2/yr (range 0.3-1.1; Link & Watson 2019) |
| ryther_high | 3 | Extreme Ryther threshold (3 t/km2/yr; Link & Watson 2019) |
| fogarty_low | 0.22 | Fogarty ratio thresholds (per mil; Link & Watson 2019) |
| fogarty_high | 0.92 | Upper Fogarty threshold (0.92 per mil; Link & Watson 2019) |
| sir_adaptive_rounds | 2 | Adaptive importance-sampling rounds (proposal refit on partition priors; exact mixture correction) |
| sir_feasibility_groups | trap | Calibration focuses on the trap fishery: only trap-relevant groups (and assessed stocks) constrain the posterior |
| cores | 4 | Parallel cores for Stage-1 draws |
| effort_creep | 0.02 | Annual catchability creep applied to fishery-dependent CPUE indices (~2%/yr; Palomares & Pauly 2019) |
| effort_response | 0 | Elasticity of projected effort to catch rate; 0 = scenario-driven effort (see Open_access_effort scenario) |
| ghost_efficiency | 0.2 | PLACEHOLDER: lost-trap catch rate relative to active traps (derelict traps in USVI kept fishing: Renchen et al. 2010; Clark et al. 2012; Arthur et al. 2014) |
| ghost_efficiency_cv | 0.5 | ASSUMPTION: wide (50%) uncertainty on ghost-trap efficiency |
| ghost_half_life | 1.5 | ASSUMPTION: years for half of lost traps to stop fishing (trap degradation; replace with USVI decay data) |
| ghost_gears | trap | Gears whose lost traps keep fishing |
| herbivore_groups | parrotfish_1;parrotfish_2;surgeonfishes | Grazers controlling coral recovery (Mumby et al. 2006) |
| herbivory_elasticity | 1 | Coral growth x (grazing/reference)^gamma in projections (PLACEHOLDER magnitude) |
| herbivory_elasticity_cv | 0.5 | ASSUMPTION: wide (50%) uncertainty on herbivory elasticity |
| psis | TRUE | Pareto-smoothed importance weights |
| ghost_background_loss | 0.10 | Annual trap loss outside storms ~10% (about 650 of 6,500 traps per year in St. Thomas/St. John; Clark et al. 2012) |
| anchor_misfit_sd | 0.1 | SD (log scale) of the residual survey misfit left after survey-anchored partitioning; penalized in the SIR weights |

### habitats.csv

| habitat | type | area_km2 | area_cv | npp_value | npp_unit | npp_cv | food_web_fraction | food_web_fraction_cv | tte | tte_cv | quality_model | quality_covariate | quality_ref | init_quality | p1_quality_elasticity | npp_covariate | closed_fraction | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| coral_reef | benthic |  |  | 1500 | t_C_km2_yr | 0.5 | 0.35 | 0.3 | 0.15 | 0.2 | coral | coral_cover | 0.08 | 0.14 | 0 |  | 0.249 | area from NCCOS API; NPP published range; closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION) | NPP: Caribbean reef net production 986-4108 t C (Adey & Steneck 1985 St. Croix); 1200-3000 for Indian Ocean reefs (Nair & Pillai 1972) |
| colonized_pavement | benthic |  |  | 181 | mmol_O2_m2_d | 0.4 | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.171 | area from NCCOS API; NPP published; closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION); closed_fraction derived: NCRMP frame (Buck Island NM all no-take; East End MP no-take share 0.3 = ASSUMPTION) | Turf/macroalgae-dominated hardbottom; lagoon-wide Pn 181 +/- 28 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| seagrass | benthic |  |  | 4.2 | g_DW_m2_d | 0.5 | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | light_seagrass | 0.1 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Thalassia production 4.2 g DW m-2 d-1, annual mean of 3.9-4.9 (Juman 2005a, Tobago; nutrient-enriched lagoon, so the high end of the CARICOMP range - ASSUMPTION that it applies to St. Croix; CV 0.5); CARICOMP <200->2000 g DW m-2 yr-1 (van Tussenbroek et al. 2014); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| macroalgae | benthic |  |  | 582 | mmol_O2_m2_d | 0.5 | 0.25 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | light_macroalgae | 0.15 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Caribbean macroalgal beds Pn 582 mmol O2 m-2 d-1 (Wanders 1976 via Naumann et al. 2013); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| sand | benthic |  |  | 7 | mmol_O2_m2_d | 0.6 | 0.5 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.2 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Microphytobenthos Pn 7 +/- 4 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| mangrove | benthic |  |  | 400 | mmol_O2_m2_d | 0.3 | 0.2 | 0.4 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0 | area from NCCOS API; NPP published | Caribbean mangrove Pn 400 +/- 83 mmol O2 m-2 d-1 (Gattuso et al. 1998); food_web_fraction = litter export |
| deep_hardbottom | benthic |  |  |  |  |  | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.1 | API: area from ETOPO 30-100 m; NPP light-limited from Kd490 + PAR; closed_fraction PLACEHOLDER (approximate BIRNM + EEMP no-take share; replace with GIS overlay) | Mesophotic hardbottom 30-100 m (incl. Lang Bank). NPP = colonized pavement NPP scaled by light at depth (Morel et al. 2007 KdPAR; tanh P-I curve) |
| pelagic | pelagic | 1500 | 0.2 |  | g_C_m2_yr |  | 0.4 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | npp_pelagic_index | 0 | area PLACEHOLDER (shelf + 10 km buffer); NPP API: satellite NPP ensemble (MODIS VGPM + VIIRS SNPP/NOAA-20, PFEG ERDDAP) | Domain mean of the pre-computed satellite NPP ensemble (102 g C m-2 yr-1, CV 0.21); SEDAR103-DW-20 regional value 85 lies within the range; annual index from VGPM/Eppley-VGPM |

### groups.csv

| group | fmp_complex | guild | group_type | include | harvest_allowed | trap_relevant | data_tier | pb | pb_cv | x_msy | x_msy_cv | partition_method | partition_value | partition_cv | B0_fixed_t | B0_fixed_cv | init_depletion | init_depletion_cv | refuge_dependence | immigration_t | process_sd | energy_density_kJ_g | open_recruitment | open_recruitment_cv | recruit_covariate | nursery_habitat | nursery_dependence | data_status | reference | m_nat | m_nat_cv | bmsy_k |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Spiny lobster | Invertivores | fmp | TRUE | TRUE | TRUE | 1 | 1 | 0.2 | 0.323 | 0.2 | biomass | 3.27 | 0.5 |  |  | 0.5 | 0.25 | 0.5 | 0 | 0.15 | 4.5 | 0.8 | 0.25 |  | macroalgae;seagrass | 0.3 | derived: Opitz (1996) balanced model; nursery_dependence PLACEHOLDER; open_recruitment PLACEHOLDER magnitude; x_msy/M derived (life-history) | Opitz 1996 Table 3.22 Lobsters (B 3.27 g/m2, P/B 1.0); SEDAR 57 M ~0.34; x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); open recruitment 0.8 (larval supply largely from upstream; Kough, Paris & Butler 2013); x blends per-recruit h=0.99 (open) and h=0.75 (local); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.34 | 0.2 | 0.315 |
| queen_conch | Queen conch | Herbivores | fmp | TRUE | TRUE | FALSE | 2 | 0.6 | 0.25 | 0.4 | 0.25 | biomass | 3 | 1 |  |  | 0.4 | 0.3 | 0 | 0 | 0.15 | 4 |  |  |  | seagrass | 0.5 | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER | Low x_msy reflects depensation/Allee effects; nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude |  |  |  |
| parrotfish_1 | Parrotfish 1 (blue midnight rainbow) | Herbivores | fmp | TRUE | FALSE | TRUE | 3 | 0.36 | 0.25 | 0.18 | 0.2 | biomass | 18 | 0.5 |  |  | 0.8 | 0.15 | 0.5 | 0 | 0.1 | 4.5 |  |  |  | mangrove;seagrass | 0.4 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 75.31 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.38, FishBase M_Then 0.34); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.339 | 0.3 | 0.346 |
| parrotfish_2 | Parrotfish 2 | Herbivores | fmp | TRUE | TRUE | TRUE | 2 | 0.926 | 0.25 | 0.226 | 0.29 | biomass | 7.62 | 0.5 |  |  | 0.6 | 0.25 | 0.5 | 0 | 0.1 | 4.5 |  |  |  | seagrass | 0.2 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 31.93 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.05, FishBase M_Then 0.82); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.73 | 0.3 | 0.328 |
| surgeonfishes | Surgeonfish | Herbivores | fmp | TRUE | TRUE | TRUE | 3 | 0.79 | 0.25 | 0.214 | 0.23 | biomass | 2.94 | 0.5 |  |  | 0.7 | 0.2 | 0.4 | 0 | 0.1 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 12.30 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.71, FishBase M_Then 0.88); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.78 | 0.3 | 0.352 |
| queen_triggerfish | Triggerfish (queen triggerfish) | Invertivores | fmp | TRUE | TRUE | TRUE | 1 | 0.442 | 0.31 | 0.26 | 0.2 | biomass | 0.219 | 0.5 |  |  | 0.6 | 0.25 | 0.3 | 0 | 0.12 | 4.5 | 0.5 | 0.4 |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history); open_recruitment PLACEHOLDER magnitude | Opitz 1996 Table 3.6 (raw 0.92 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.60, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; M, growth, maturity from the St. Croix QT SAR (SEFSC 2024); open recruitment 0.5 (regional connectivity, Antoni 2017; SAR steepness 0.99) | 0.18 | 0.2 | 0.332 |
| grunts | Grunts | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.677 | 0.39 | 0.221 | 0.2 | biomass | 6.4 | 0.5 |  |  | 0.6 | 0.2 | 0.6 | 0 | 0.1 | 4.5 |  |  |  | seagrass;mangrove | 0.5 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 26.80 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.46); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.4 | 0.3 | 0.361 |
| snappers_shallow | Snapper 3 (lane gray mutton schoolmaster) | Mesopredators | fmp | TRUE | TRUE | TRUE | 3 | 0.378 | 0.53 | 0.177 | 0.2 | biomass | 6.04 | 0.5 |  |  | 0.5 | 0.25 | 0.5 | 0 | 0.12 | 5 |  |  |  | mangrove;seagrass | 0.4 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.32 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.22); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.206 | 0.3 | 0.356 |
| yellowtail_snapper | Snapper 4 (yellowtail) | Mesopredators | fmp | TRUE | TRUE | FALSE | 2 | 0.414 | 0.44 | 0.255 | 0.2 | biomass | 6.04 | 0.5 |  |  | 0.6 | 0.25 | 0.3 | 0 | 0.12 | 5 |  |  |  | seagrass | 0.3 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.33 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.27); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.268 | 0.3 | 0.349 |
| snappers_deep | Snapper 1 & 2 (deepwater) | Piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.402 | 0.25 | 0.269 | 0.2 | biomass | 2 | 1 |  |  | 0.5 | 0.25 | 0.1 | 0 | 0.12 | 5 |  |  |  |  |  | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Hook-and-line fishery; minor trap bycatch; P/B = geomean(Opitz 0.40, FishBase M_Then 0.40); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.374 | 0.3 | 0.342 |
| groupers_shallow | Groupers (red hind coney graysby) | Piscivores | fmp | TRUE | TRUE | TRUE | 2 | 0.314 | 0.38 | 0.174 | 0.2 | biomass | 2.08 | 0.5 |  |  | 0.4 | 0.25 | 0.7 | 0 | 0.15 | 5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 8.72 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.46, FishBase M_Then 0.21); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.236 | 0.3 | 0.352 |
| squirrelfishes | Squirrelfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 1.03 | 0.25 | 0.249 | 0.32 | biomass | 0.666 | 0.5 |  |  | 0.7 | 0.2 | 0.6 | 0 | 0.1 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.79 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.90, FishBase M_Then 1.19); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.973 | 0.3 | 0.328 |
| goatfishes | Goatfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.699 | 0.36 | 0.214 | 0.2 | biomass | 0.528 | 0.5 |  |  | 0.7 | 0.2 | 0.2 | 0 | 0.1 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.21 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.49); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.541 | 0.3 | 0.344 |
| boxfishes | Boxfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.8 | 0.25 | 0.221 | 0.4 | biomass | 0.708 | 0.5 |  |  | 0.7 | 0.2 | 0.2 | 0 | 0.1 | 4 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/bmsy_k ASSUMPTION (median of other groups) | Opitz 1996 Table 3.6 (raw 2.97 g/m2) x 0.239 (Table 3.22 balance); x_msy: median per-recruit prior of other groups (no FishBase growth data) |  |  | 0.349 |
| angelfishes | Angelfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.411 | 0.53 | 0.192 | 0.2 | biomass | 3.54 | 0.5 |  |  | 0.7 | 0.2 | 0.5 | 0 | 0.1 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 14.85 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.70, FishBase M_Then 0.24); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.284 | 0.3 | 0.363 |
| wrasses_hogfish | Wrasses (hogfish) | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.515 | 0.44 | 0.198 | 0.2 | biomass | 0.0475 | 1 |  |  | 0.5 | 0.25 | 0.3 | 0 | 0.1 | 4.5 |  |  |  | seagrass | 0.2 | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.20 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.284 | 0.3 | 0.356 |
| jacks | Jacks | Piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.481 | 0.73 | 0.26 | 0.2 | biomass | 7.89 | 0.5 |  |  | 0.6 | 0.25 | 0 | 0 | 0.15 | 5.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 33.05 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.23); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.275 | 0.3 | 0.379 |
| porgies | Porgies | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.527 | 0.42 | 0.203 | 0.2 | biomass | 0.0612 | 1 |  |  | 0.7 | 0.2 | 0.1 | 0 | 0.1 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.26 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.35); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.334 | 0.3 | 0.356 |
| pelagics | Pelagics (dolphinfish wahoo) | Pelagic piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.841 | 0.58 | 0.309 | 0.22 | biomass | 0.3 | 1 |  |  | 0.7 | 0.2 | 0 | 25 | 0.2 | 6 |  |  |  |  |  | PLACEHOLDER; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Highly migratory; immigration term represents regional supply (Greater Caribbean model); P/B = geomean(Opitz 1.50, FishBase M_Then 0.47); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.438 | 0.3 | 0.29 |
| zooplankton |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 40 | 0.3 | 0.5 | 0.1 | biomass | 32 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| benthic_grazers |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.26 | 0.3 | 0.5 | 0.1 | biomass | 209 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| benthic_detritivores_filter |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.74 | 0.3 | 0.5 | 0.1 | biomass | 1160 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| small_reef_fish |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 2.02 | 0.3 | 0.5 | 0.1 | biomass | 12 | 0.5 |  |  | 0.95 | 0.03 | 0.5 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| small_pelagics |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 3.2 | 0.3 | 0.5 | 0.1 | biomass | 14.6 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| other_reef_predators |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 0.38 | 0.3 | 0.5 | 0.1 | biomass | 2.52 | 0.5 |  |  | 0.95 | 0.03 | 0.3 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| sharks_apex |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 0.298 | 0.3 | 0.5 | 0.1 | biomass | 0.714 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| benthic_predatory_inverts |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.39 | 0.3 | 0.5 | 0.1 | biomass | 62.4 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |
| other_invertivore_fishes |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.2 | 0.3 | 0.5 | 0.1 | biomass | 8 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 4.5 |  |  |  |  |  | ASSUMPTION (no matched Opitz group; wide prior) | Pufferfishes, mojarras, small wrasses, flounders (non-FMP). B = 8 t/km2 and P/B = 1.2 are assumed values within the range of Opitz (1996) small invertivore fish groups; partition CV 0.5 |  |  |  |
| squids_pelagic_predators |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.3 | 0.3 | 0.5 | 0.1 | biomass | 1.5 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |  |  |  |

### diet.csv

| group | B_TL1 | B_TL2 | B_TL3 | B_TL4 | P_TL1 | P_TL2 | P_TL3 | P_TL4 | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 0.1 | 0.7 | 0.2 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Randall 1967; Opitz 1996 (mollusks echinoderms crustaceans) |
| queen_conch | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Algae/detritus grazer (diet category from Randall 1967; pools set to match FishBase trophic level) |
| parrotfish_1 | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Herbivore/detritivore (diet category from Randall 1967; pools set to match FishBase trophic level) |
| parrotfish_2 | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Herbivore/detritivore (diet category from Randall 1967; pools set to match FishBase trophic level) |
| surgeonfishes | 0.832 | 0.168 | 0 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Herbivore; shifted to FishBase TL 2.17 (was 2.00) |
| queen_triggerfish | 0 | 0.281 | 0.619 | 0.1 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Urchins crabs mollusks (Randall 1967); shifted to FishBase TL 3.82 (was 3.15) |
| grunts | 0 | 0.494 | 0.367 | 0.038 | 0 | 0.062 | 0.038 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Nocturnal benthic invertivores (seagrass foraging); shifted to FishBase TL 3.48 (was 3.10) |
| snappers_shallow | 0 | 0.137 | 0.391 | 0.272 | 0 | 0 | 0.091 | 0.109 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Crustaceans + fish; shifted to FishBase TL 4.24 (was 3.70) |
| yellowtail_snapper | 0 | 0.094 | 0.247 | 0.159 | 0 | 0.141 | 0.253 | 0.106 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Plankton + benthic prey; shifted to FishBase TL 4.03 (was 3.50) |
| snappers_deep | 0 | 0 | 0.352 | 0.048 | 0 | 0.176 | 0.376 | 0.048 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Fish + pelagic invertebrates; shifted to FishBase TL 3.92 (was 3.80) |
| groupers_shallow | 0 | 0.151 | 0.451 | 0.298 | 0 | 0 | 0.05 | 0.05 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Crabs + reef fish; shifted to FishBase TL 4.20 (was 3.70) |
| squirrelfishes | 0 | 0.349 | 0.351 | 0 | 0 | 0.15 | 0.15 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Nocturnal crustacean feeders; shifted to FishBase TL 3.50 (was 3.00) |
| goatfishes | 0 | 0.69 | 0.31 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Infaunal invertivores; shifted to FishBase TL 3.31 (was 3.00) |
| boxfishes | 0.114 | 0.542 | 0.344 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Benthic invertebrates + algae; shifted to FishBase TL 3.23 (was 2.80) |
| angelfishes | 0.08 | 0.743 | 0.176 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Sponges (TL2 benthic); shifted to FishBase TL 3.10 (was 2.90) |
| wrasses_hogfish | 0 | 0.349 | 0.651 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Mollusks crustaceans; shifted to FishBase TL 3.65 (was 3.00) |
| jacks | 0 | 0 | 0.358 | 0.142 | 0 | 0 | 0.358 | 0.142 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Piscivores; shifted to FishBase TL 4.28 (was 4.00) |
| porgies | 0 | 0.564 | 0.436 | 0 | 0 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Benthic invertebrates; shifted to FishBase TL 3.44 (was 3.00) |
| pelagics | 0 | 0 | 0 | 0 | 0 | 0 | 0.6 | 0.4 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Dolphinfish/wahoo: small pelagics squid (diet category from Randall 1967; pools set to match FishBase trophic level) |
| zooplankton | 0.1 | 0 | 0 | 0 | 0.9 | 0 | 0 | 0 | derived (Randall 1967 food habits; pools matched to FishBase TL) | Phytoplankton + benthic detritus (diet category from Randall 1967; pools set to match FishBase trophic level) |
| benthic_grazers | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| benthic_detritivores_filter | 0.7 | 0 | 0 | 0 | 0.3 | 0 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| small_reef_fish | 0.3 | 0.4 | 0 | 0 | 0 | 0.3 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| small_pelagics | 0 | 0 | 0 | 0 | 0 | 1 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| other_reef_predators | 0 | 0.2 | 0.6 | 0 | 0 | 0 | 0.2 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| sharks_apex | 0 | 0 | 0.3 | 0.3 | 0 | 0 | 0.2 | 0.2 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| benthic_predatory_inverts | 0.2 | 0.6 | 0.2 | 0 | 0 | 0 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| other_invertivore_fishes | 0 | 0.9 | 0 | 0 | 0 | 0.1 | 0 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |
| squids_pelagic_predators | 0 | 0 | 0 | 0 | 0 | 0.5 | 0.5 | 0 | derived (aggregated to TL pools; ASSUMPTION: pooling) | Pooled from the Opitz (1996) Virgin Islands Ecopath diet matrix to trophic-level pools |

### habitat_preference.csv

| group | coral_reef | colonized_pavement | seagrass | macroalgae | sand | mangrove | deep_hardbottom | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 1 | 0.8 | 0.6 | 0.4 | 0.2 | 0.3 | 0.5 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| queen_conch | 0 | 0.3 | 1 | 0.5 | 0.8 | 0 | 0 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| parrotfish_1 | 1 | 0.7 | 0.3 | 0.3 | 0 | 0.5 | 0.2 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| parrotfish_2 | 1 | 0.8 | 0.5 | 0.5 | 0 | 0.2 | 0.3 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| surgeonfishes | 1 | 1 | 0.3 | 0.4 | 0 | 0 | 0.3 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| queen_triggerfish | 0.8 | 1 | 0.5 | 0.3 | 0.6 | 0 | 0.6 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| grunts | 1 | 0.6 | 1 | 0.3 | 0.7 | 0.6 | 0.2 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| snappers_shallow | 1 | 0.7 | 0.6 | 0.3 | 0.4 | 0.7 | 0.3 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| yellowtail_snapper | 1 | 0.8 | 0.5 | 0.3 | 0.2 | 0.2 | 0.6 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| snappers_deep | 0 | 0.3 | 0 | 0 | 0 | 0 | 1 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| groupers_shallow | 1 | 0.8 | 0.1 | 0.2 | 0 | 0 | 0.7 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| squirrelfishes | 1 | 0.6 | 0 | 0 | 0 | 0 | 0.5 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| goatfishes | 0.2 | 0.4 | 0.8 | 0.3 | 1 | 0 | 0.2 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| boxfishes | 0.7 | 0.5 | 0.8 | 0.3 | 0.6 | 0 | 0 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| angelfishes | 1 | 0.8 | 0 | 0.2 | 0 | 0 | 0.5 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| wrasses_hogfish | 0.8 | 1 | 0.5 | 0.3 | 0.3 | 0 | 0.3 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| jacks | 0.6 | 0.5 | 0.2 | 0.1 | 0.3 | 0.2 | 0.5 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| porgies | 0.3 | 0.5 | 0.8 | 0.3 | 1 | 0 | 0.2 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| zooplankton | 1 | 1 | 1 | 1 | 1 | 1 | 1 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| benthic_grazers | 1 | 1 | 1 | 1 | 0.5 | 0.5 | 0.6 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| benthic_detritivores_filter | 0.6 | 0.8 | 1 | 0.8 | 1 | 1 | 0.8 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| small_reef_fish | 1 | 0.8 | 0.5 | 0.5 | 0.2 | 0.5 | 0.6 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| small_pelagics | 0 | 0 | 0 | 0 | 0 | 0 | 0 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| other_reef_predators | 1 | 0.8 | 0.5 | 0.4 | 0.4 | 0.5 | 0.6 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| sharks_apex | 0.8 | 0.6 | 0.4 | 0.2 | 0.3 | 0.3 | 0.8 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| pelagics | 0 | 0 | 0 | 0 | 0 | 0 | 0 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| benthic_predatory_inverts | 1 | 1 | 1 | 0.8 | 0.8 | 0.8 | 0.8 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| other_invertivore_fishes | 0.6 | 0.6 | 1 | 0.5 | 1 | 0.6 | 0.3 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |
| squids_pelagic_predators | 0 | 0 | 0 | 0 | 0 | 0 | 0 | ASSUMPTION (expert judgement) | Relative habitat affinity (0-1) from species habitat descriptions (Randall 1967; FishBase/SeaLifeBase habitat fields); replace with NCRMP occupancy by habitat stratum; uncertainty via settings pref_cv |

### gears.csv

| gear | description | effort_units |
| --- | --- | --- |
| trap | Pots and traps (fish and lobster traps combined, as reported in USVI logbooks) | trips |
| dive | Free/SCUBA diving (spear and hand) | trips |
| hook_line | Hook and line (handline, rod and reel, troll) | trips |
| other | Other gears (nets, seines, longline) | trips |

### env_response.csv

| group | variable | type | target | baseline | sensitivity | sensitivity_cv | t_opt | t_width | threshold | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| pelagics | npp_pelagic_index | loglinear | K |  | 0.5 | 0.5 |  |  |  | PLACEHOLDER | Example: pelagic forage availability |
| angelfishes | sst | thermal_performance | production |  |  | 0 | 27.028 | 2.04 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.0/27.0/28.1 degC; width = (max-min)/2 |
| boxfishes | sst | thermal_performance | production |  |  | 0 | 25.749 | 2.53 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.9/25.7/28.0 degC; width = (max-min)/2 |
| goatfishes | sst | thermal_performance | production |  |  | 0 | 26.554 | 2.37 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.3/26.6/28.0 degC; width = (max-min)/2 |
| groupers_shallow | sst | thermal_performance | production |  |  | 0 | 27.018 | 1.76 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.5/27.0/28.0 degC; width = (max-min)/2 |
| grunts | sst | thermal_performance | production |  |  | 0 | 26.909 | 1.55 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.9/26.9/28.0 degC; width = (max-min)/2 |
| jacks | sst | thermal_performance | production |  |  | 0 | 26.79 | 2.44 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.1/26.8/28.0 degC; width = (max-min)/2 |
| parrotfish_1 | sst | thermal_performance | production |  |  | 0 | 27.3 | 2.2 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.7/27.3/28.1 degC; width = (max-min)/2 |
| parrotfish_2 | sst | thermal_performance | production |  |  | 0 | 27.447 | 1.03 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 26.2/27.4/28.2 degC; width = (max-min)/2 |
| pelagics | sst | thermal_performance | production |  |  | 0 | 26.05 | 5.1 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 18.1/26.1/28.4 degC; width = (max-min)/2 |
| porgies | sst | thermal_performance | production |  |  | 0 | 26.381 | 2.47 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.9/26.4/27.9 degC; width = (max-min)/2 |
| queen_triggerfish | sst | thermal_performance | production |  |  | 0 | 25.9 | 2.75 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.5/25.9/28.0 degC; width = (max-min)/2 |
| snappers_shallow | sst | thermal_performance | production |  |  | 0 | 25.938 | 2.72 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.4/25.9/27.8 degC; width = (max-min)/2 |
| squirrelfishes | sst | thermal_performance | production |  |  | 0 | 27.262 | 2.11 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.9/27.3/28.1 degC; width = (max-min)/2 |
| surgeonfishes | sst | thermal_performance | production |  |  | 0 | 27.22 | 1.96 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.1/27.2/28.1 degC; width = (max-min)/2 |
| wrasses_hogfish | sst | thermal_performance | production |  |  | 0 | 26.8 | 2.16 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.7/26.8/28.0 degC; width = (max-min)/2 |
| yellowtail_snapper | sst | thermal_performance | production |  |  | 0 | 25.9 | 3.1 |  | derived: FishBase/AquaMaps temperature preference | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 21.7/25.9/27.9 degC; width = (max-min)/2 |
| squirrelfishes | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| goatfishes | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| wrasses_hogfish | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| grunts | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| parrotfish_2 | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| angelfishes | lionfish | loglinear | K | 0 | -0.1 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish predation on small reef fish and recruits (Albins & Hixon 2008; Green et al. 2012); 10% K reduction at full invasion |
| groupers_shallow | lionfish | loglinear | K | 0 | -0.05 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish competition with native mesopredators (Albins 2013) |
| snappers_shallow | lionfish | loglinear | K | 0 | -0.05 | 1 |  |  |  | PLACEHOLDER magnitude | Lionfish competition with native mesopredators (Albins 2013) |
| grunts | sargassum | loglinear | K | 0 | -0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Sargassum inundation degrades nearshore seagrass/mangrove nurseries (van Tussenbroek et al. 2017); per unit of relative AFAI index |
| snappers_shallow | sargassum | loglinear | K | 0 | -0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Sargassum inundation degrades nearshore seagrass/mangrove nurseries (van Tussenbroek et al. 2017); per unit of relative AFAI index |
| queen_conch | sargassum | loglinear | K | 0 | -0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Sargassum inundation degrades nearshore seagrass/mangrove nurseries (van Tussenbroek et al. 2017); per unit of relative AFAI index |
| parrotfish_1 | sargassum | loglinear | K | 0 | -0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Sargassum inundation degrades nearshore seagrass/mangrove nurseries (van Tussenbroek et al. 2017); per unit of relative AFAI index |
| spiny_lobster | sargassum | loglinear | K | 0 | -0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Sargassum inundation degrades nearshore seagrass/mangrove nurseries (van Tussenbroek et al. 2017); per unit of relative AFAI index |
| pelagics | sargassum | loglinear | K | 0 | 0.03 | 1 |  |  |  | PLACEHOLDER magnitude | Pelagic Sargassum is habitat for dolphinfish and juveniles of other pelagics (Casazza & Ross 2008) |
| spiny_lobster | sst | thermal_performance | production |  |  | 0 | 26.7 | 2.15 |  | derived: SeaLifeBase/AquaMaps temperature preference | AquaMaps (via SeaLifeBase v24.07, SpecCode 26102) TempPref min/mean/max = 23.7/26.7/28.0 degC; width = (max-min)/2 |
| queen_conch | sst | thermal_performance | production |  |  | 0 | 27 | 1.35 |  | derived: SeaLifeBase/AquaMaps temperature preference | AquaMaps (via SeaLifeBase v24.07, SpecCode 2799) TempPref min/mean/max = 25.3/27.0/28.0 degC; width = (max-min)/2 |

### disturbances.csv

| year | event | intensity | habitat | p1_loss | quality_loss | half_life_yr | gear | effort_loss | effort_half_life_yr | group | production_loss | data_status | notes |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
|  | major_hurricane | 1 | coral_reef;colonized_pavement;seagrass;macroalgae;mangrove | 0.25 | 0.15 | 2 | trap | 0.6 | 1.5 | spiny_lobster | 0.2 | template | Template used by scenarios (year supplied by scenario) |
|  | major_hurricane_other_gears | 1 | none | 0 | 0 | 1 | dive;hook_line;other | 0.3 | 1 |  | 0 | template | Template used by scenarios |

### benchmarks.csv

| group | metric | value_lb | use_in_sir | sir_cv | year | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | OFL | 163823 | FALSE | 0.4 | 2024 | published | SEDAR 57 Update; Federal Register 2024-09227 (St. Croix FMP) |
| spiny_lobster | ABC | 144478 | FALSE |  | 2024 | published | SEDAR 57 Update; Federal Register 2024-09227 |
| spiny_lobster | ACL | 137254 | FALSE |  | 2024 | published | Framework action (2024-2026) St. Croix spiny lobster ACL |
| queen_triggerfish | OFL | 22773 | FALSE | 0.4 | 2025 | published | SEDAR 80; CFMC SSC April 2024 meeting summary |
| queen_triggerfish | ABC | 18808 | FALSE |  | 2025 | published | SEDAR 80; CFMC SSC April 2024 (Tier 3b) |
| queen_triggerfish | ACL | 18808 | FALSE |  | 2026 | published | Framework Action 3 final rule (Federal Register 2026-05251) |
| parrotfish_2 | ACL | 72365 | FALSE |  | 2022 | published | St. Croix FMP final rule (Federal Register 2022-19409) |
| snappers_shallow | ACL | 14156 | FALSE |  | 2022 | published | St. Croix FMP final rule (Snapper 3) |
| snappers_deep | ACL | 69366 | FALSE |  | 2022 | published | St. Croix FMP: Snapper 1 (61455) + Snapper 2 (7911) |
| queen_conch | ACL | 50000 | FALSE |  | 2021 | published | NOAA ACL monitoring page (St. Croix FMP) |
| pelagics | ACL | 86633 | FALSE |  | 2021 | published | NOAA ACL monitoring page (dolphinfish only) |
| spiny_lobster | MSY_proxy | 127000 | TRUE | 0.25 | 2021 | published | SEDAR 57 St. Croix update (SEDAR91-RD20) Table 4.2: equilibrium retained yield at SPR30% proxy, SD 14,900 lb |
| queen_triggerfish | MSY_proxy | 22025 | TRUE | 0.25 | 2027 | published | St. Croix queen triggerfish SAR (SEFSC 2024) Table 10: long-term yield at F_SPR40% (reference model) |

### scenarios.csv

| scenario | driver | target | start_year | end_year | value | notes |
| --- | --- | --- | --- | --- | --- | --- |
| Climate_SSP245 | cov_from | sst=sst_ssp245 | 2025 | 2045 |  | CMIP6 (CESM2 + ACCESS-ESM1-5) SST delta projection |
| Climate_SSP245 | cov_from | npp_pelagic_index=npp_pelagic_index_ssp245 | 2025 | 2045 |  | CMIP6 integrated NPP delta projection |
| Climate_SSP245 | cov_set | dhw | 2032 | 2032 | 10 | Bleaching year (PLACEHOLDER frequency/magnitude) |
| Climate_SSP245 | cov_set | dhw | 2041 | 2041 | 10 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_from | sst=sst_ssp585 | 2025 | 2045 |  | CMIP6 SST delta projection |
| Climate_SSP585 | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2025 | 2045 |  | CMIP6 integrated NPP delta projection |
| Climate_SSP585 | cov_set | dhw | 2028 | 2028 | 12 | Bleaching year (PLACEHOLDER frequency/magnitude) |
| Climate_SSP585 | cov_set | dhw | 2033 | 2033 | 14 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_set | dhw | 2038 | 2038 | 14 | Bleaching year (PLACEHOLDER) |
| Climate_SSP585 | cov_set | dhw | 2043 | 2043 | 16 | Bleaching year (PLACEHOLDER) |
| Major_hurricane_2030 | disturbance | major_hurricane | 2030 | 2030 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Major_hurricane_2030 | disturbance | major_hurricane_other_gears | 2030 | 2030 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Trap_effort_plus30 | effort_mult | trap | 2025 | 2045 | 1.3 | Unmanaged trap effort surge |
| Trap_reduction_minus25 | effort_mult | trap | 2025 | 2045 | 0.75 | Trap reduction program (cf. St. Thomas) |
| Coral_disease_SCTLD | coral_disease | coral_reef | 2025 | 2032 | 0.08 | Continued SCTLD-driven coral loss (PLACEHOLDER rate) |
| Combined_stress | cov_from | sst=sst_ssp585 | 2025 | 2045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2025 | 2045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_set | dhw | 2030 | 2030 | 12 | Bleaching year (PLACEHOLDER magnitude) |
| Combined_stress | disturbance | major_hurricane | 2033 | 2033 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | disturbance | major_hurricane_other_gears | 2033 | 2033 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | effort_mult | trap | 2025 | 2045 | 1.3 | Trap effort x1.3 (hypothetical) |
| MPA_expansion | closed_fraction | coral_reef | 2026 | 2045 | 0.4 | No-take reef area raised to 40% (from 25%) |
| MPA_expansion | closed_fraction | colonized_pavement | 2026 | 2045 | 0.3 | No-take pavement raised to 30% (from 15%) |
| Open_access_effort | effort_response | all | 2025 | 2045 | 0.5 | Effort follows catch rate (elasticity 0.5; Smith 1969 open-access dynamics) |
| Parrotfish_harvest_plus50 | effort_mult | dive | 2025 | 2045 | 1.5 | Dive effort (main parrotfish gear) +50%: tests herbivory-coral feedback |
| Seagrass_loss_Halophila | area_trend | seagrass | 2025 | 2045 | -0.02 | Native seagrass loss 2%/yr (invasive Halophila stipulacea displacement; PLACEHOLDER rate) |

### landings.csv (summary: mean 2022-2024, lb; PLACEHOLDER)

| group | gear | mean_landings_lb_2022_2024 |
| --- | --- | --- |
| angelfishes | dive | 64 |
| angelfishes | trap | 564 |
| boxfishes | trap | 856 |
| goatfishes | dive | 238 |
| goatfishes | trap | 991 |
| groupers_shallow | dive | 1384 |
| groupers_shallow | hook_line | 1980 |
| groupers_shallow | trap | 3197 |
| grunts | dive | 224 |
| grunts | hook_line | 456 |
| grunts | trap | 1582 |
| jacks | dive | 292 |
| jacks | hook_line | 2018 |
| jacks | trap | 567 |
| parrotfish_2 | dive | 11942 |
| parrotfish_2 | trap | 14797 |
| pelagics | hook_line | 41712 |
| porgies | hook_line | 72 |
| porgies | trap | 168 |
| queen_conch | dive | 31532 |
| queen_triggerfish | dive | 3955 |
| queen_triggerfish | hook_line | 265 |
| queen_triggerfish | other | 627 |
| queen_triggerfish | trap | 923 |
| snappers_deep | hook_line | 10021 |
| snappers_shallow | dive | 1238 |
| snappers_shallow | hook_line | 2524 |
| snappers_shallow | trap | 2491 |
| spiny_lobster | dive | 32573 |
| spiny_lobster | trap | 2758 |
| squirrelfishes | hook_line | 207 |
| squirrelfishes | trap | 482 |
| surgeonfishes | dive | 1373 |
| surgeonfishes | trap | 2106 |
| wrasses_hogfish | dive | 65 |
| wrasses_hogfish | trap | 28 |
| yellowtail_snapper | dive | 194 |
| yellowtail_snapper | hook_line | 2773 |
| yellowtail_snapper | trap | 769 |

### effort.csv (summary: mean 2022-2024, trips; PLACEHOLDER)

| gear | effort |
| --- | --- |
| dive | 509 |
| hook_line | 343 |
| other | 216 |
| trap | 151 |

### env_covariates.csv

| year | variable | value | units | data_status |
| --- | --- | --- | --- | --- |
| 1983 | sst | 27.218 | degC | PLACEHOLDER |
| 1984 | sst | 27.227 | degC | PLACEHOLDER |
| 1985 | sst | 27.169 | degC | PLACEHOLDER |
| 1986 | sst | 27.306 | degC | PLACEHOLDER |
| 1987 | sst | 27.322 | degC | PLACEHOLDER |
| 1988 | sst | 27.526 | degC | PLACEHOLDER |
| 1989 | sst | 27.398 | degC | PLACEHOLDER |
| 1990 | sst | 27.608 | degC | PLACEHOLDER |
| 1991 | sst | 27.375 | degC | PLACEHOLDER |
| 1992 | sst | 27.286 | degC | PLACEHOLDER |
| 1993 | sst | 27.33 | degC | PLACEHOLDER |
| 1994 | sst | 27.486 | degC | PLACEHOLDER |
| 1995 | sst | 27.226 | degC | PLACEHOLDER |
| 1996 | sst | 27.733 | degC | PLACEHOLDER |
| 1997 | sst | 27.566 | degC | PLACEHOLDER |
| 1998 | sst | 27.686 | degC | PLACEHOLDER |
| 1999 | sst | 27.388 | degC | PLACEHOLDER |
| 2000 | sst | 27.737 | degC | PLACEHOLDER |
| 2001 | sst | 27.73 | degC | PLACEHOLDER |
| 2002 | sst | 27.574 | degC | PLACEHOLDER |
| 2003 | sst | 27.711 | degC | PLACEHOLDER |
| 2004 | sst | 27.631 | degC | PLACEHOLDER |
| 2005 | sst | 28.353 | degC | PLACEHOLDER |
| 2006 | sst | 27.593 | degC | PLACEHOLDER |
| 2007 | sst | 27.451 | degC | PLACEHOLDER |
| 2008 | sst | 27.739 | degC | PLACEHOLDER |
| 2009 | sst | 27.93 | degC | PLACEHOLDER |
| 2010 | sst | 28.095 | degC | PLACEHOLDER |
| 2011 | sst | 27.824 | degC | PLACEHOLDER |
| 2012 | sst | 27.91 | degC | PLACEHOLDER |
| 2013 | sst | 27.909 | degC | PLACEHOLDER |
| 2014 | sst | 27.767 | degC | PLACEHOLDER |
| 2015 | sst | 27.792 | degC | PLACEHOLDER |
| 2016 | sst | 27.889 | degC | PLACEHOLDER |
| 2017 | sst | 28.102 | degC | PLACEHOLDER |
| 2018 | sst | 28.033 | degC | PLACEHOLDER |
| 2019 | sst | 28.223 | degC | PLACEHOLDER |
| 2020 | sst | 28.057 | degC | PLACEHOLDER |
| 2021 | sst | 28.106 | degC | PLACEHOLDER |
| 2022 | sst | 28.04 | degC | PLACEHOLDER |
| 2023 | sst | 28.891 | degC | PLACEHOLDER |
| 2024 | sst | 28.63 | degC | PLACEHOLDER |
| 1983 | dhw | 1.1 | degC-weeks | PLACEHOLDER |
| 1984 | dhw | 0.76 | degC-weeks | PLACEHOLDER |
| 1985 | dhw | 1.85 | degC-weeks | PLACEHOLDER |
| 1986 | dhw | 0.75 | degC-weeks | PLACEHOLDER |
| 1987 | dhw | 1.72 | degC-weeks | PLACEHOLDER |
| 1988 | dhw | 1.58 | degC-weeks | PLACEHOLDER |
| 1989 | dhw | 1.3 | degC-weeks | PLACEHOLDER |
| 1990 | dhw | 0.96 | degC-weeks | PLACEHOLDER |
| 1991 | dhw | 0.38 | degC-weeks | PLACEHOLDER |
| 1992 | dhw | 0.59 | degC-weeks | PLACEHOLDER |
| 1993 | dhw | 1.78 | degC-weeks | PLACEHOLDER |
| 1994 | dhw | 1.73 | degC-weeks | PLACEHOLDER |
| 1995 | dhw | 0.41 | degC-weeks | PLACEHOLDER |
| 1996 | dhw | 2.26 | degC-weeks | PLACEHOLDER |
| 1997 | dhw | 0.38 | degC-weeks | PLACEHOLDER |
| 1998 | dhw | 0 | degC-weeks | PLACEHOLDER |
| 1999 | dhw | 0 | degC-weeks | PLACEHOLDER |
| 2000 | dhw | 0.26 | degC-weeks | PLACEHOLDER |
| 2001 | dhw | 1.16 | degC-weeks | PLACEHOLDER |
| 2002 | dhw | 1.28 | degC-weeks | PLACEHOLDER |
| 2003 | dhw | 1.25 | degC-weeks | PLACEHOLDER |
| 2004 | dhw | 0.64 | degC-weeks | PLACEHOLDER |
| 2005 | dhw | 12 | degC-weeks | PLACEHOLDER |
| 2006 | dhw | 1.83 | degC-weeks | PLACEHOLDER |
| 2007 | dhw | 1.28 | degC-weeks | PLACEHOLDER |
| 2008 | dhw | 0.5 | degC-weeks | PLACEHOLDER |
| 2009 | dhw | 1.71 | degC-weeks | PLACEHOLDER |
| 2010 | dhw | 6 | degC-weeks | PLACEHOLDER |
| 2011 | dhw | 0.59 | degC-weeks | PLACEHOLDER |
| 2012 | dhw | 0 | degC-weeks | PLACEHOLDER |
| 2013 | dhw | 0.74 | degC-weeks | PLACEHOLDER |
| 2014 | dhw | 0 | degC-weeks | PLACEHOLDER |
| 2015 | dhw | 1.69 | degC-weeks | PLACEHOLDER |
| 2016 | dhw | 1.78 | degC-weeks | PLACEHOLDER |
| 2017 | dhw | 3 | degC-weeks | PLACEHOLDER |
| 2018 | dhw | 0.33 | degC-weeks | PLACEHOLDER |
| 2019 | dhw | 6 | degC-weeks | PLACEHOLDER |
| 2020 | dhw | 4 | degC-weeks | PLACEHOLDER |
| 2021 | dhw | 1.95 | degC-weeks | PLACEHOLDER |
| 2022 | dhw | 1.79 | degC-weeks | PLACEHOLDER |
| 2023 | dhw | 16 | degC-weeks | PLACEHOLDER |
| 2024 | dhw | 10 | degC-weeks | PLACEHOLDER |
| 1983 | npp_pelagic_index | 0.966 | relative | PLACEHOLDER |
| 1984 | npp_pelagic_index | 1.006 | relative | PLACEHOLDER |
| 1985 | npp_pelagic_index | 0.961 | relative | PLACEHOLDER |
| 1986 | npp_pelagic_index | 0.999 | relative | PLACEHOLDER |
| 1987 | npp_pelagic_index | 0.992 | relative | PLACEHOLDER |
| 1988 | npp_pelagic_index | 1.141 | relative | PLACEHOLDER |
| 1989 | npp_pelagic_index | 0.896 | relative | PLACEHOLDER |
| 1990 | npp_pelagic_index | 1.051 | relative | PLACEHOLDER |
| 1991 | npp_pelagic_index | 1.02 | relative | PLACEHOLDER |
| 1992 | npp_pelagic_index | 0.949 | relative | PLACEHOLDER |
| 1993 | npp_pelagic_index | 0.965 | relative | PLACEHOLDER |
| 1994 | npp_pelagic_index | 1.081 | relative | PLACEHOLDER |
| 1995 | npp_pelagic_index | 1 | relative | PLACEHOLDER |
| 1996 | npp_pelagic_index | 1.066 | relative | PLACEHOLDER |
| 1997 | npp_pelagic_index | 1.008 | relative | PLACEHOLDER |
| 1998 | npp_pelagic_index | 0.889 | relative | PLACEHOLDER |
| 1999 | npp_pelagic_index | 0.986 | relative | PLACEHOLDER |
| 2000 | npp_pelagic_index | 1.182 | relative | PLACEHOLDER |
| 2001 | npp_pelagic_index | 0.919 | relative | PLACEHOLDER |
| 2002 | npp_pelagic_index | 1.128 | relative | PLACEHOLDER |
| 2003 | npp_pelagic_index | 1.071 | relative | PLACEHOLDER |
| 2004 | npp_pelagic_index | 1.054 | relative | PLACEHOLDER |
| 2005 | npp_pelagic_index | 1.019 | relative | PLACEHOLDER |
| 2006 | npp_pelagic_index | 1.081 | relative | PLACEHOLDER |
| 2007 | npp_pelagic_index | 1.035 | relative | PLACEHOLDER |
| 2008 | npp_pelagic_index | 1.062 | relative | PLACEHOLDER |
| 2009 | npp_pelagic_index | 1.35 | relative | PLACEHOLDER |
| 2010 | npp_pelagic_index | 0.935 | relative | PLACEHOLDER |
| 2011 | npp_pelagic_index | 1.068 | relative | PLACEHOLDER |
| 2012 | npp_pelagic_index | 0.915 | relative | PLACEHOLDER |
| 2013 | npp_pelagic_index | 0.982 | relative | PLACEHOLDER |
| 2014 | npp_pelagic_index | 1.18 | relative | PLACEHOLDER |
| 2015 | npp_pelagic_index | 0.959 | relative | PLACEHOLDER |
| 2016 | npp_pelagic_index | 1.014 | relative | PLACEHOLDER |
| 2017 | npp_pelagic_index | 1.227 | relative | PLACEHOLDER |
| 2018 | npp_pelagic_index | 1.188 | relative | PLACEHOLDER |
| 2019 | npp_pelagic_index | 0.935 | relative | PLACEHOLDER |
| 2020 | npp_pelagic_index | 0.984 | relative | PLACEHOLDER |
| 2021 | npp_pelagic_index | 1.3 | relative | PLACEHOLDER |
| 2022 | npp_pelagic_index | 1.052 | relative | PLACEHOLDER |
| 2023 | npp_pelagic_index | 0.944 | relative | PLACEHOLDER |
| 2024 | npp_pelagic_index | 0.981 | relative | PLACEHOLDER |
| 1983 | coral_cover | 0.22 | proportion | PLACEHOLDER |
| 1989 | coral_cover | 0.2 | proportion | PLACEHOLDER |
| 1990 | coral_cover | 0.16 | proportion | PLACEHOLDER |
| 1995 | coral_cover | 0.15 | proportion | PLACEHOLDER |
| 1996 | coral_cover | 0.13 | proportion | PLACEHOLDER |
| 2000 | coral_cover | 0.15 | proportion | approximate |
| 2004 | coral_cover | 0.14 | proportion | approximate |
| 2006 | coral_cover | 0.1 | proportion | approximate |
| 2009 | coral_cover | 0.1 | proportion | approximate |
| 2013 | coral_cover | 0.08 | proportion | approximate |
| 2015 | coral_cover | 0.075 | proportion | approximate |
| 2017 | coral_cover | 0.0653 | proportion | published (NCRMP) |
| 2019 | coral_cover | 0.0603 | proportion | published (NCRMP) |
| 2021 | coral_cover | 0.0538 | proportion | published (NCRMP) |
| 2023 | coral_cover | 0.0481 | proportion | ASSUMPTION (extrapolation) |
| 2024 | coral_cover | 0.0452 | proportion | ASSUMPTION (extrapolation) |
| 1983 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1984 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1985 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1986 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1987 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1988 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1989 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1990 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1991 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1992 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1993 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1994 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1995 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1996 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1997 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1998 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 1999 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2000 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2001 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2002 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2003 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2004 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2005 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2006 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2007 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2008 | lionfish | 0 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2009 | lionfish | 0.2 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2010 | lionfish | 0.5 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2011 | lionfish | 0.8 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2012 | lionfish | 1 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2013 | lionfish | 1 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2014 | lionfish | 1 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010) |
| 2015 | lionfish | 0.869 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2016 | lionfish | 1.032 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2017 | lionfish | 1.195 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2018 | lionfish | 1.066 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2019 | lionfish | 0.937 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2020 | lionfish | 0.614 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2021 | lionfish | 0.292 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2022 | lionfish | 0.292 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 2023 | lionfish | 0.292 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 2024 | lionfish | 0.292 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 1983 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1984 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1985 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1986 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1987 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1988 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1989 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1990 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1991 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1992 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1993 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1994 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1995 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1996 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1997 | light_seagrass | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1998 | light_seagrass | 1.0067 | relative bottom light (1998-2024 mean = 1) | derived |
| 1999 | light_seagrass | 1.0189 | relative bottom light (1998-2024 mean = 1) | derived |
| 2000 | light_seagrass | 1.0059 | relative bottom light (1998-2024 mean = 1) | derived |
| 2001 | light_seagrass | 1.0119 | relative bottom light (1998-2024 mean = 1) | derived |
| 2002 | light_seagrass | 0.9994 | relative bottom light (1998-2024 mean = 1) | derived |
| 2003 | light_seagrass | 0.9937 | relative bottom light (1998-2024 mean = 1) | derived |
| 2004 | light_seagrass | 0.9903 | relative bottom light (1998-2024 mean = 1) | derived |
| 2005 | light_seagrass | 0.997 | relative bottom light (1998-2024 mean = 1) | derived |
| 2006 | light_seagrass | 0.9944 | relative bottom light (1998-2024 mean = 1) | derived |
| 2007 | light_seagrass | 0.9941 | relative bottom light (1998-2024 mean = 1) | derived |
| 2008 | light_seagrass | 0.9957 | relative bottom light (1998-2024 mean = 1) | derived |
| 2009 | light_seagrass | 0.9818 | relative bottom light (1998-2024 mean = 1) | derived |
| 2010 | light_seagrass | 0.9797 | relative bottom light (1998-2024 mean = 1) | derived |
| 2011 | light_seagrass | 0.995 | relative bottom light (1998-2024 mean = 1) | derived |
| 2012 | light_seagrass | 1.0056 | relative bottom light (1998-2024 mean = 1) | derived |
| 2013 | light_seagrass | 1.0019 | relative bottom light (1998-2024 mean = 1) | derived |
| 2014 | light_seagrass | 1.0083 | relative bottom light (1998-2024 mean = 1) | derived |
| 2015 | light_seagrass | 1.003 | relative bottom light (1998-2024 mean = 1) | derived |
| 2016 | light_seagrass | 1.0044 | relative bottom light (1998-2024 mean = 1) | derived |
| 2017 | light_seagrass | 0.9958 | relative bottom light (1998-2024 mean = 1) | derived |
| 2018 | light_seagrass | 0.9861 | relative bottom light (1998-2024 mean = 1) | derived |
| 2019 | light_seagrass | 1.0041 | relative bottom light (1998-2024 mean = 1) | derived |
| 2020 | light_seagrass | 1.0087 | relative bottom light (1998-2024 mean = 1) | derived |
| 2021 | light_seagrass | 0.9954 | relative bottom light (1998-2024 mean = 1) | derived |
| 2022 | light_seagrass | 1.0001 | relative bottom light (1998-2024 mean = 1) | derived |
| 2023 | light_seagrass | 1.0076 | relative bottom light (1998-2024 mean = 1) | derived |
| 2024 | light_seagrass | 1.0143 | relative bottom light (1998-2024 mean = 1) | derived |
| 1983 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1984 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1985 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1986 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1987 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1988 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1989 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1990 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1991 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1992 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1993 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1994 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1995 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1996 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1997 | light_macroalgae | 1 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION |
| 1998 | light_macroalgae | 1.0134 | relative bottom light (1998-2024 mean = 1) | derived |
| 1999 | light_macroalgae | 1.038 | relative bottom light (1998-2024 mean = 1) | derived |
| 2000 | light_macroalgae | 1.0117 | relative bottom light (1998-2024 mean = 1) | derived |
| 2001 | light_macroalgae | 1.0238 | relative bottom light (1998-2024 mean = 1) | derived |
| 2002 | light_macroalgae | 0.9987 | relative bottom light (1998-2024 mean = 1) | derived |
| 2003 | light_macroalgae | 0.9873 | relative bottom light (1998-2024 mean = 1) | derived |
| 2004 | light_macroalgae | 0.9807 | relative bottom light (1998-2024 mean = 1) | derived |
| 2005 | light_macroalgae | 0.9939 | relative bottom light (1998-2024 mean = 1) | derived |
| 2006 | light_macroalgae | 0.9887 | relative bottom light (1998-2024 mean = 1) | derived |
| 2007 | light_macroalgae | 0.9882 | relative bottom light (1998-2024 mean = 1) | derived |
| 2008 | light_macroalgae | 0.9914 | relative bottom light (1998-2024 mean = 1) | derived |
| 2009 | light_macroalgae | 0.9639 | relative bottom light (1998-2024 mean = 1) | derived |
| 2010 | light_macroalgae | 0.9598 | relative bottom light (1998-2024 mean = 1) | derived |
| 2011 | light_macroalgae | 0.99 | relative bottom light (1998-2024 mean = 1) | derived |
| 2012 | light_macroalgae | 1.0111 | relative bottom light (1998-2024 mean = 1) | derived |
| 2013 | light_macroalgae | 1.0038 | relative bottom light (1998-2024 mean = 1) | derived |
| 2014 | light_macroalgae | 1.0166 | relative bottom light (1998-2024 mean = 1) | derived |
| 2015 | light_macroalgae | 1.006 | relative bottom light (1998-2024 mean = 1) | derived |
| 2016 | light_macroalgae | 1.0088 | relative bottom light (1998-2024 mean = 1) | derived |
| 2017 | light_macroalgae | 0.9915 | relative bottom light (1998-2024 mean = 1) | derived |
| 2018 | light_macroalgae | 0.9723 | relative bottom light (1998-2024 mean = 1) | derived |
| 2019 | light_macroalgae | 1.0082 | relative bottom light (1998-2024 mean = 1) | derived |
| 2020 | light_macroalgae | 1.0174 | relative bottom light (1998-2024 mean = 1) | derived |
| 2021 | light_macroalgae | 0.9908 | relative bottom light (1998-2024 mean = 1) | derived |
| 2022 | light_macroalgae | 1.0001 | relative bottom light (1998-2024 mean = 1) | derived |
| 2023 | light_macroalgae | 1.0153 | relative bottom light (1998-2024 mean = 1) | derived |
| 2024 | light_macroalgae | 1.0288 | relative bottom light (1998-2024 mean = 1) | derived |

### indices.csv

| year | index | group | value | cv | lambda | data_status |
| --- | --- | --- | --- | --- | --- | --- |
| 2001 | RVC_QT_standardized | queen_triggerfish | 0.5 | 0.4836 | 1 | published |
| 2002 | RVC_QT_standardized | queen_triggerfish | 0.7631 | 0.2948 | 1 | published |
| 2003 | RVC_QT_standardized | queen_triggerfish | 0.4814 | 0.2 | 1 | published |
| 2004 | RVC_QT_standardized | queen_triggerfish | 0.2571 | 0.2 | 1 | published |
| 2005 | RVC_QT_standardized | queen_triggerfish | 0.5393 | 0.2522 | 1 | published |
| 2006 | RVC_QT_standardized | queen_triggerfish | 0.9398 | 0.2083 | 1 | published |
| 2007 | RVC_QT_standardized | queen_triggerfish | 0.4882 | 0.2 | 1 | published |
| 2008 | RVC_QT_standardized | queen_triggerfish | 0.7061 | 0.2 | 1 | published |
| 2009 | RVC_QT_standardized | queen_triggerfish | 0.5157 | 0.2 | 1 | published |
| 2010 | RVC_QT_standardized | queen_triggerfish | 0.823 | 0.2 | 1 | published |
| 2011 | RVC_QT_standardized | queen_triggerfish | 1.0315 | 0.4017 | 1 | published |
| 2012 | RVC_QT_standardized | queen_triggerfish | 0.7747 | 0.2 | 1 | published |
| 2015 | RVC_QT_standardized | queen_triggerfish | 0.6459 | 0.2 | 1 | published |
| 2017 | RVC_QT_standardized | queen_triggerfish | 0.5307 | 0.2 | 1 | published |
| 2019 | RVC_QT_standardized | queen_triggerfish | 0.7358 | 0.2 | 1 | published |
| 1998 | CPUE_QT_nominal | queen_triggerfish | 12.295 | 0.3 | 1 | published (nominal, unstandardized) |
| 1999 | CPUE_QT_nominal | queen_triggerfish | 13.353 | 0.3 | 1 | published (nominal, unstandardized) |
| 2000 | CPUE_QT_nominal | queen_triggerfish | 12.259 | 0.3 | 1 | published (nominal, unstandardized) |
| 2001 | CPUE_QT_nominal | queen_triggerfish | 13.003 | 0.3 | 1 | published (nominal, unstandardized) |
| 2002 | CPUE_QT_nominal | queen_triggerfish | 13.13 | 0.3 | 1 | published (nominal, unstandardized) |
| 2003 | CPUE_QT_nominal | queen_triggerfish | 12.463 | 0.3 | 1 | published (nominal, unstandardized) |
| 2004 | CPUE_QT_nominal | queen_triggerfish | 11.897 | 0.3 | 1 | published (nominal, unstandardized) |
| 2005 | CPUE_QT_nominal | queen_triggerfish | 12.046 | 0.3 | 1 | published (nominal, unstandardized) |
| 2006 | CPUE_QT_nominal | queen_triggerfish | 12.233 | 0.3 | 1 | published (nominal, unstandardized) |
| 2007 | CPUE_QT_nominal | queen_triggerfish | 12.49 | 0.3 | 1 | published (nominal, unstandardized) |
| 2008 | CPUE_QT_nominal | queen_triggerfish | 13.659 | 0.3 | 1 | published (nominal, unstandardized) |
| 2009 | CPUE_QT_nominal | queen_triggerfish | 13.477 | 0.3 | 1 | published (nominal, unstandardized) |
| 2010 | CPUE_QT_nominal | queen_triggerfish | 14.215 | 0.3 | 1 | published (nominal, unstandardized) |
| 2011 | CPUE_QT_nominal | queen_triggerfish | 14.325 | 0.3 | 1 | published (nominal, unstandardized) |
| 2012 | CPUE_QT_nominal | queen_triggerfish | 13.962 | 0.3 | 1 | published (nominal, unstandardized) |
| 2013 | CPUE_QT_nominal | queen_triggerfish | 12.996 | 0.3 | 1 | published (nominal, unstandardized) |
| 2014 | CPUE_QT_nominal | queen_triggerfish | 13.403 | 0.3 | 1 | published (nominal, unstandardized) |
| 2015 | CPUE_QT_nominal | queen_triggerfish | 15.678 | 0.3 | 1 | published (nominal, unstandardized) |
| 2016 | CPUE_QT_nominal | queen_triggerfish | 15.788 | 0.3 | 1 | published (nominal, unstandardized) |
| 2017 | CPUE_QT_nominal | queen_triggerfish | 16.948 | 0.3 | 1 | published (nominal, unstandardized) |
| 2018 | CPUE_QT_nominal | queen_triggerfish | 19.335 | 0.3 | 1 | published (nominal, unstandardized) |
| 2019 | CPUE_QT_nominal | queen_triggerfish | 14.198 | 0.3 | 1 | published (nominal, unstandardized) |
| 1990 | CPUE_lobster_nominal | spiny_lobster | 34.342 | 0.3 | 1 | published (nominal, unstandardized) |
| 1991 | CPUE_lobster_nominal | spiny_lobster | 34.487 | 0.3 | 1 | published (nominal, unstandardized) |
| 1992 | CPUE_lobster_nominal | spiny_lobster | 30.146 | 0.3 | 1 | published (nominal, unstandardized) |
| 1993 | CPUE_lobster_nominal | spiny_lobster | 30.801 | 0.3 | 1 | published (nominal, unstandardized) |
| 1994 | CPUE_lobster_nominal | spiny_lobster | 31.758 | 0.3 | 1 | published (nominal, unstandardized) |
| 1995 | CPUE_lobster_nominal | spiny_lobster | 25.333 | 0.3 | 1 | published (nominal, unstandardized) |
| 1996 | CPUE_lobster_nominal | spiny_lobster | 25.036 | 0.3 | 1 | published (nominal, unstandardized) |
| 1997 | CPUE_lobster_nominal | spiny_lobster | 25.936 | 0.3 | 1 | published (nominal, unstandardized) |
| 1998 | CPUE_lobster_nominal | spiny_lobster | 28.171 | 0.3 | 1 | published (nominal, unstandardized) |
| 1999 | CPUE_lobster_nominal | spiny_lobster | 32.201 | 0.3 | 1 | published (nominal, unstandardized) |
| 2000 | CPUE_lobster_nominal | spiny_lobster | 34.694 | 0.3 | 1 | published (nominal, unstandardized) |
| 2001 | CPUE_lobster_nominal | spiny_lobster | 35.491 | 0.3 | 1 | published (nominal, unstandardized) |
| 2002 | CPUE_lobster_nominal | spiny_lobster | 33.86 | 0.3 | 1 | published (nominal, unstandardized) |
| 2003 | CPUE_lobster_nominal | spiny_lobster | 31.949 | 0.3 | 1 | published (nominal, unstandardized) |
| 2004 | CPUE_lobster_nominal | spiny_lobster | 34.934 | 0.3 | 1 | published (nominal, unstandardized) |
| 2005 | CPUE_lobster_nominal | spiny_lobster | 33.903 | 0.3 | 1 | published (nominal, unstandardized) |
| 2006 | CPUE_lobster_nominal | spiny_lobster | 35.806 | 0.3 | 1 | published (nominal, unstandardized) |
| 2007 | CPUE_lobster_nominal | spiny_lobster | 37.548 | 0.3 | 1 | published (nominal, unstandardized) |
| 2008 | CPUE_lobster_nominal | spiny_lobster | 40.054 | 0.3 | 1 | published (nominal, unstandardized) |
| 2009 | CPUE_lobster_nominal | spiny_lobster | 38.993 | 0.3 | 1 | published (nominal, unstandardized) |
| 2010 | CPUE_lobster_nominal | spiny_lobster | 39.47 | 0.3 | 1 | published (nominal, unstandardized) |
| 2011 | CPUE_lobster_nominal | spiny_lobster | 43.568 | 0.3 | 1 | published (nominal, unstandardized) |
| 2012 | CPUE_lobster_nominal | spiny_lobster | 42.579 | 0.3 | 1 | published (nominal, unstandardized) |
| 2013 | CPUE_lobster_nominal | spiny_lobster | 37.498 | 0.3 | 1 | published (nominal, unstandardized) |
| 2014 | CPUE_lobster_nominal | spiny_lobster | 37.16 | 0.3 | 1 | published (nominal, unstandardized) |
| 2015 | CPUE_lobster_nominal | spiny_lobster | 44.605 | 0.3 | 1 | published (nominal, unstandardized) |
| 2016 | CPUE_lobster_nominal | spiny_lobster | 37.868 | 0.3 | 1 | published (nominal, unstandardized) |
| 2017 | CPUE_lobster_nominal | spiny_lobster | 36.996 | 0.3 | 1 | published (nominal, unstandardized) |
| 2018 | CPUE_lobster_nominal | spiny_lobster | 35.048 | 0.3 | 1 | published (nominal, unstandardized) |
| 2019 | CPUE_lobster_nominal | spiny_lobster | 39.8 | 0.3 | 1 | published (nominal, unstandardized) |
| 2020 | CPUE_lobster_nominal | spiny_lobster | 49.915 | 0.3 | 1 | published (nominal, unstandardized) |
| 2021 | CPUE_lobster_nominal | spiny_lobster | 43.008 | 0.3 | 1 | published (nominal, unstandardized) |
| 2022 | CPUE_lobster_nominal | spiny_lobster | 43.33 | 0.3 | 1 | published (nominal, unstandardized) |
| 2023 | CPUE_lobster_nominal | spiny_lobster | 44.828 | 0.3 | 1 | published (nominal, unstandardized) |
| 2015 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 878.817 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_surgeonfishes | surgeonfishes | 818.193 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 327.355 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_grunts | grunts | 127.38 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_snappers_shallow | snappers_shallow | 133.177 | 0.36 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_groupers_shallow | groupers_shallow | 303.798 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_squirrelfishes | squirrelfishes | 174.588 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_goatfishes | goatfishes | 44.901 | 0.481 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_boxfishes | boxfishes | 9.084 | 0.302 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_angelfishes | angelfishes | 49.748 | 0.207 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 21.217 | 0.266 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 1469.394 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_surgeonfishes | surgeonfishes | 860.826 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 638.662 | 0.258 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_grunts | grunts | 170.588 | 0.355 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_snappers_shallow | snappers_shallow | 95.612 | 0.305 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_groupers_shallow | groupers_shallow | 480.855 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_squirrelfishes | squirrelfishes | 302.399 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_goatfishes | goatfishes | 42.1 | 0.301 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_boxfishes | boxfishes | 33.032 | 0.337 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_angelfishes | angelfishes | 76.767 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 21.77 | 0.262 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_porgies | porgies | 0.617 | 0.688 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 771.797 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_surgeonfishes | surgeonfishes | 970.408 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 452.616 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_grunts | grunts | 125.125 | 0.249 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_snappers_shallow | snappers_shallow | 154.527 | 0.371 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_groupers_shallow | groupers_shallow | 479.493 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_squirrelfishes | squirrelfishes | 360.518 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_goatfishes | goatfishes | 61.108 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_boxfishes | boxfishes | 19.319 | 0.298 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_angelfishes | angelfishes | 64.61 | 0.252 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 26.915 | 0.219 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_porgies | porgies | 4.125 | 0.511 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 603.054 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_surgeonfishes | surgeonfishes | 733.7 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 892.46 | 0.38 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_grunts | grunts | 48.61 | 0.382 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_snappers_shallow | snappers_shallow | 68.599 | 0.397 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_groupers_shallow | groupers_shallow | 374.825 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_squirrelfishes | squirrelfishes | 295.268 | 0.488 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_goatfishes | goatfishes | 24.642 | 0.2 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_boxfishes | boxfishes | 4.46 | 0.488 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_angelfishes | angelfishes | 28.138 | 0.259 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 18.616 | 0.248 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_porgies | porgies | 8.073 | 0.723 | 1 | published: NCRMP St. Croix RVC (NCEI 0224406/0176080/0216069/0270582), stratified biomass |



# Appendix D. Code and report review {-}



**Scope.** This review covered:

* the CaribTTM R package (`R/`, 16 files);
* the St. Croix project inputs (`Projects/StThomas_Trap/data`, `data-raw`);
* the documentation (`docs/`).

**Methods:**

* Line-by-line reading of the simulator, likelihoods, sampler and decision tools.
* Unit tests: 124 expectations, 0 failures. New tests cover each corrected mechanism.
* An automated audit matching every author–year citation in the docs, code and input CSVs against `references.md`.
* A provenance audit of every input row (`data_status` and `reference`).
* Spot verification of high-impact citations against the published record.

### 1. Findings and resolutions

Severity: **High** = could change a management-relevant number or mislead a reviewer; **Medium** = could bias a diagnostic or report; **Low** = clarity.

| # | Area | Finding | Severity | Resolution |
|---|---|---|---|---|
| 1 | Theory | MMSY and K used Ecopath P/B (= Z = M + F for an exploited system) where Gulland's form needs natural mortality. | High | Fixed: `m_nat` gives K = P/M and MMSY = x·M·K. P/B keeps its role as the production share. |
| 2 | Theory | x = 0.5 for every group, which is an upper bound under age-structured theory. | High | Fixed: per-recruit priors (x = 0.17–0.32) built from FishBase/SEDAR traits. |
| 3 | Theory | Schaefer dynamics force B_MSY = K/2, while the per-recruit analysis implies B_MSY/B₀ ≈ 0.29–0.38, so status calls were inconsistent with the yield theory. | High | Fixed: exact Pella–Tomlinson integrator with group `bmsy_k`. B/B_MSY uses it. Variant `schaefer_shape` kept. |
| 4 | Sampler | Adaptive proposals were fitted with the joint importance correction, which injects noise from other groups and stalled adaptation. | High | Fixed: per-group marginal correction. Raw ESS rose 2.6× in the pilot at the same budget. |
| 5 | Sampler | Pareto smoothing with a degenerate tail fit (k = 352) flattened the top weights and inflated ESS from 5 to 80. | High | Fixed: when k ≥ 0.7, truncated importance sampling (Ionides 2008) is used and flagged (`weight_method`). |
| 6 | Diagnostics | Self-test truths, global sensitivity, value of information, posterior shrinkage, the "prior" curve in fig08 and `prior_reference_points()` all treated proposal-mixture draws as prior draws. | Medium | Fixed: prior/proposal importance ratios (resampling or weights) are applied throughout. |
| 7 | MSE | The summary statistic was the mean share of years with any group overfished, but it was labelled as a probability. | Medium | Fixed: `P_any_focus_overfished` (any year) and `annual_P_any_focus_overfished` reported separately. |
| 8 | Reports | Hand-copied St. Croix value tables in the input dictionary were stale (lobster P/B 0.8 and x 0.5; deep shelf 388 km² with placeholder NPP). | High | Fixed: tables are generated from the project files by `docs/build_input_tables.R`. |
| 9 | Citations | "Renchen et al. 2014, Mar. Pollut. Bull." was cited but no such paper exists. | High | Fixed: replaced by Renchen et al. (2010, GCFI), Clark et al. (2012, NOAA TM NOS NCCOS 147) and Arthur et al. (2014, Mar. Pollut. Bull.). |
| 10 | Citations | The two Juman (2005) papers (mangrove; *Thalassia*) were merged into one reference. The seagrass NPP source was ambiguous. | Medium | Fixed: split into 2005a/2005b. Seagrass value (4.2 g DW m⁻² d⁻¹) confirmed in Juman 2005a and flagged as the high end of the CARICOMP range (an assumption for St. Croix). |
| 11 | Citations | Reef NPP range attributed to "Caribbean" values from Nair & Pillai (1972), which are Indian Ocean reefs. | Low | Fixed: labelled as Indian Ocean bracketing values. |
| 12 | Citations | Nine primary sources cited in code or data were missing from the reference list: Eppley 1972, Forsythe 1995, Gower 2013, Ionides 2008, Morel & Berthon 1989, Wang & Hu 2016, Zhang & Stephens 2009, Allen 1971, Pella & Tomlinson 1969. Also missing: Fletcher 1978, Christensen & Walters 2004, Link & Watson 2019, Duarte 1991, Thorson et al. 2012 and SeaLifeBase. | Medium | Fixed: added. The audit now finds no missing author–year pairs other than false positives. |
| 13 | Citations | Ryther thresholds were marked "verify". | Low | Verified: about 1 t km⁻² yr⁻¹ is the practical not-to-exceed level (range 0.3–1.1) and 3 is extreme (Link & Watson 2019). |
| 14 | Provenance | `habitat_preference.csv` and `diet.csv` had no status or source columns. Eleven settings and eight scenario rows had no note. One group was sourced only as "literature-typical". | Medium | Fixed: every row now states its basis. Expert-judgement rows are labelled `ASSUMPTION`. |
| 15 | Provenance | Placeholder process parameters (nursery, open recruitment) were hidden behind group-level "derived" flags. | Medium | Fixed: `data_status` lists every placeholder component of each row. |
| 16 | Reports | No single place listed the assumptions. | High | Added `docs/assumptions.md`: 49 assumptions with value, basis, type (theory / data / literature / expert / placeholder / convention) and how each is tested. |
| 17 | Calibration | OFLs are used as observations of MMSY, but an OFL is F_MSY × current B. | Medium (conceptual) | Documented as assumption C1 with CV 0.4. Leave-one-benchmark-out quantifies the consequence. |
| 18 | Code | Doc comment referred to non-existent settings `ryther_thresholds` and `fogarty_thresholds`. | Low | Fixed. |
| 19 | Performance | Stage 3 (all scenarios for retained draws) ran on one core with 13 scenarios. | Low | Parallelized (reproducible per-draw RNG streams; tests pass). |

### 2. Elements that existing data can support, now added

| Element | Data | Status |
|---|---|---|
| Spiny lobster and queen conch thermal performance | SeaLifeBase / AquaMaps temperature preference (*P. argus* 23.7 / 26.7 / 28.0 °C; *A. gigas* 25.3 / 27.0 / 28.0 °C) | Added. Removes the earlier assumption that lobster is climate-insensitive. |
| Chronic ghost fishing | ≈10% of traps lost per year (Clark et al. 2012) | Added, alongside storm losses |
| Water clarity → benthic production | OC-CCI Kd490 1998–2024 (API) | Added for seagrass and macroalgae |
| B_MSY/B₀ consistent with life history | FishBase growth, maturity and selectivity via the per-recruit model | Added (Pella–Tomlinson shape) |
| Sargassum index | USF AFAI on NOAA AOML ERDDAP (API) | Added (previous review round) |
| Natural mortality | FishBase (Then et al. 2015); SEDAR 57 for lobster | Added (previous review round) |

**Still blocked or needing data:**

* NCRMP fish surveys: NCEI returns 404/503. The absolute-biomass index model is ready.
* An MPA GIS overlay: polygon service not identified.
* TIP length compositions: confidential.
* SEDAR 57/80 CPUE series: to be transcribed from the reports.
* A larval-connectivity index for lobster.

### 3. Report quality

| Criterion | Assessment after review |
|---|---|
| Every parameter has a value, unit and source | Yes. The input dictionary has the units and definitions. `stthomas_input_values.md` and the generated dictionary tables carry `data_status` and `reference` for every row. |
| Every process has an equation and citation | Yes. Model description §§3–20, with citations for each process, plus the ecological review for the rationale. |
| Assumptions are labelled as such | Yes. `ASSUMPTION` and `PLACEHOLDER` appear in input rows and settings notes, and the assumptions register lists all of them with their type. |
| Citations resolve to the reference list | Yes, by automated audit (`scratchpad` script; re-run before release). |
| Citations verified against the published record | **Partly.** See §4. |
| Numbers in reports match outputs | The case study, review-readiness page and deck are regenerated after each full run. The deck reads numbers directly from output tables. |

### 4. Citation verification status

Verified against the published record during this review (abstract, record page or full text):

* Link & Watson (2019): thresholds.
* Clark et al. (2012): memorandum number and trap-loss figures.
* Arthur et al. (2014).
* Renchen et al. (2010): GCFI paper; page range still to confirm.
* Juman (2005a, b).
* Hu et al. (2015) and the AFAI product.
* SeaLifeBase and FishBase v24.07 fields.
* Then et al. (2015).
* Kough, Paris & Butler (2013).

Entered from standard bibliographic knowledge and **not yet checked line by line**:

* the remaining NPP sources (Adey & Steneck 1985; Naumann et al. 2013; Wanders 1976; Gattuso et al. 1998; Nair & Pillai 1972);
* the theory references (Beddington & Cooke 1983; Clark 1991; Zhou et al. 2012; Pella & Tomlinson 1969; Fletcher 1978; Allen 1971);
* the ecological effect references (Mumby et al. 2004, 2006, 2007; Nagelkerken et al. 2002; Albins & Hixon 2008; Green et al. 2012; van Tussenbroek et al. 2017).

Before submission to a CIE panel, each should be checked against the PDF for the specific value it supports. The Juman case shows why: the value was correct but the reference entry was not.

### 5. Residual risks a reviewer may still raise

1. Most fishery-dependent inputs (landings, effort, CPUE) are placeholders, so absolute results are illustrative (data needs A1–A6, B1–B3).
2. Several ecological process magnitudes are expert placeholders: nursery ν, herbivory γ, lionfish and Sargassum effects, ghost efficiency, MPA fractions. Each is isolated as a structural-ensemble variant, and each should go through structured expert elicitation (Ecological Review §5).
3. The model has no age or size structure. Growth overfishing enters only through the per-recruit priors.
4. Importance sampling can still be weight-limited for 13 constrained groups. Pareto k and the raw ESS are reported, and k ≥ 0.7 triggers truncation and a flag.


# Appendix F. Data requirements, sources and model sensitivity {-}



This document lists every data requirement of CaribTTM for the St. Croix trap fishery. For each Fishery Management Plan (FMP) unit it gives the likely **public** and **private (confidential or unpublished)** sources, the **current status** of the input in the model, and the model's **sensitivity** to it. The tables are generated from the project inputs and the model outputs by `docs/data_requirements/build_data_requirements.R`.

**How sensitivity is measured.** Two complementary formal analyses are reported:

1. **Global (prior) sensitivity: Sobol' total-order index (ST).** This is the share of the variance of log reference-year MMSY that a data source's uncertainty explains, including its interactions with other inputs (Saltelli et al. 2010; Jansen 1999). It comes from a grouped Saltelli design with one factor per data source, and 90% bootstrap intervals are shown in parentheses. Values range from 0 (no influence) to 1 (all variance). ST answers the question: **how much uncertainty would remain if we learned everything except this data source?**
2. **Posterior data influence (leave-one-source-out).** Each likelihood component of the calibrated model is removed in turn: the two assessment MSY proxies and each group's catch-feasibility constraint. The posterior is re-weighted, and the shift of the posterior median MMSY and the change in interval width are reported. This answers: **how much does this data source currently drive the calibrated answer?** NCRMP surveys are not likelihood terms. They set each surveyed group's biomass inside every draw (survey-anchored partitioning), so their influence is measured by the Sobol' `biomass surveys` factor.

The two measures can disagree, and that is informative. A data source can matter a great deal in the prior (large ST) yet already be well constrained in the posterior by another source, or the reverse.

Sobol' runs and settings: `Projects/StThomas_Trap/run_sobol.R`; methods: Technical Memorandum, chapter "Uncertainty, calibration, validation and robustness", and Model Description §21–22.

### Complete list of data requirements

Every input the model uses, grouped by area, with its input file and field, its status in the St. Croix configuration, and the Sobol' factor through which its uncertainty is propagated (total-order index on total trap-focus MMSY). Benchmarks and validation indices enter only the calibration or validation, not the prior.

| # | Area | Data requirement | Model input | Status (St. Croix) | Sobol' ST on total MMSY |
|---|---|---|---|---|---|
| 1 | Fishery-dependent | Commercial landings by year, FMP unit and gear (1983–present) | `landings.csv` | Published: lobster (SEDAR91-DW-09) and QT (SEDAR80-WP-10) by gear; other units 2012–2024 from NOAA ACL monitoring; earlier years reconstructed (assumption) | 0.04 (0.02–0.06) |
| 2 | Fishery-dependent | Reporting expansion factor (unreported share of removals) | `settings.csv: catch_expansion, catch_expansion_cv` | Published: St. Croix 1974–2002 (SEDAR80-RD17), 1.41 ± 32% | 0.04 (0.02–0.06) |
| 3 | Fishery-dependent | Fishing effort by gear (trips; ideally trap hauls, soak days, dive hours) | `effort.csv` | Published 1998–2019 (all species, by gear); other years derived | 0.04 (0.02–0.06) |
| 4 | Fishery-dependent | Gear split of each unit's landings | `landings.csv: gear` | Published for lobster and QT; expert shares for other units | 0.04 (0.02–0.06) |
| 5 | Fishery-dependent | Recreational and subsistence removals | `landings.csv (gear = recreational)` | Not available | posterior only / not modelled |
| 6 | Fishery-dependent | Length compositions of the catch (TIP) | `data-raw/life_history (selectivity)` | QT published (SEDAR80-WP-06); others not used | 0.09 (0.06–0.11) |
| 7 | Fishery-independent and assessment | Fishery-independent biomass density by unit and habitat stratum (with survey frame) | `indices.csv (type = absolute, role = anchor)` | NCRMP 2015–2021 for 12 reef-fish units (2021 held out); none for lobster, conch, deepwater snappers, pelagics | 0.36 (0.29–0.43) |
| 8 | Fishery-independent and assessment | Survey detectability / availability (share of the stock on the survey frame) | `indices.csv: q_prior, q_cv` | Prior from habitat-use share (CV 0.5) | 0.36 (0.29–0.43) |
| 9 | Fishery-independent and assessment | Assessment benchmarks (equilibrium MSY or proxy, OFL, ABC, ACL) | `benchmarks.csv` | Lobster and QT equilibrium MSY proxies; ACLs for others (comparison only) | posterior only / not modelled |
| 10 | Fishery-independent and assessment | Standardized CPUE and survey indices (for validation) | `indices.csv (role = validate)` | QT survey index, QT and lobster CPUE (held out) | posterior only / not modelled |
| 11 | Fishery-independent and assessment | No-take area extent by habitat | `habitats.csv: closed_fraction` | NCRMP sample frame (East End MP no-take share assumed 0.3) | posterior only / not modelled |
| 12 | Fishery-independent and assessment | Annual abundance series for recruitment variability (survey trends; recruit or puerulus surveys) | `indices.csv (role = anchor or trend); settings: rec_sd, rec_ar1` | NCRMP 2015–2019 and the QT visual survey 2001–2019 condition the recruitment deviations of 12 groups; none for lobster, conch or deepwater snappers | 0.44 (0.37–0.52) |
| 13 | Life history and ecology | Natural mortality (M) | `groups.csv: m_nat, m_nat_cv` | Assessments (lobster, QT); FishBase (Then et al. 2015) for others | 0.20 (0.16–0.25) |
| 14 | Life history and ecology | Growth, length–weight and maturity (per-recruit MSY fraction x) | `groups.csv: x_msy, bmsy_k` | FishBase / assessments; per-recruit priors | 0.09 (0.06–0.11) |
| 15 | Life history and ecology | Gear selectivity (L50 by unit) | `build_life_history_priors.R` | Assumed 15 cm TL; lobster legal minimum | 0.09 (0.06–0.11) |
| 16 | Life history and ecology | Production-to-biomass ratio (P/B) | `groups.csv: pb, pb_cv` | Opitz (1996) and FishBase | 0.04 (0.02–0.08) |
| 17 | Life history and ecology | Diet composition by trophic pool | `diet.csv` | Opitz (1996); Randall (1967); FishBase TL | 0.01 (0.00–0.01) |
| 18 | Life history and ecology | Habitat use (preference matrix) | `habitat_preference.csv` | Expert-informed (CV 0.2) | 0.01 (0.01–0.01) |
| 19 | Life history and ecology | Larval supply / open-recruitment share and immigration | `groups.csv: open_recruitment, immigration_t` | Literature magnitudes (Kough et al. 2013; Antoni 2017) | 0.00 (0.00–0.00) |
| 20 | Habitat and production | Habitat areas (benthic map, bathymetry) | `habitats.csv: area_km2` | NCCOS benthic map; ETOPO 2022 (API) | 0.01 (0.00–0.01) |
| 21 | Habitat and production | Benthic net primary production by habitat | `habitats.csv: npp_value, npp_cv` | Literature rates; deep shelf from light (API) | 0.04 (0.02–0.07) |
| 22 | Habitat and production | Pelagic net primary production | `habitats.csv (pelagic); env_covariates: npp_pelagic_index` | Satellite NPP ensemble (API) | 0.02 (0.00–0.04) |
| 23 | Habitat and production | Food-web fraction of NPP | `habitats.csv: food_web_fraction` | Expert judgement (0.2–0.5) | 0.03 (0.01–0.06) |
| 24 | Habitat and production | Trophic transfer efficiency | `habitats.csv: tte` | 0.15 ± 20% | 0.04 (0.02–0.07) |
| 25 | Habitat and production | Biomass of non-fishery competitor groups | `groups.csv (group_type = competitor)` | Opitz (1996) | 0.03 (0.02–0.05) |
| 26 | Environment and disturbance | Sea-surface temperature, degree heating weeks, light attenuation | `env_covariates.csv` | Public APIs (Coral Reef Watch, OC-CCI, Pathfinder) | 0.02 (0.01–0.04) |
| 27 | Environment and disturbance | Coral cover, bleaching mortality, coral growth | `env_covariates.csv: coral_cover; settings` | NCRMP 2017–2021; earlier approximate; rates literature-typical | 0.00 (0.00–0.00) |
| 28 | Environment and disturbance | Sargassum and lionfish indices | `env_covariates.csv; env_response.csv` | AFAI (API); NCRMP lionfish densities | 0.02 (0.01–0.04) |
| 29 | Environment and disturbance | Hurricane tracks, intensity and damage (NPP, coral, traps) | `disturbances.csv` | HURDAT2 (API); loss magnitudes assumed | 0.02 (0.00–0.04) |
| 30 | Environment and disturbance | Initial (1983) depletion | `groups.csv: init_depletion` | Expert judgement | 0.00 (0.00–0.01) |

### 1. Overall ranking: which data sources matter most for total trap-fishery MMSY

| Rank | Data source (Sobol' factor) | First-order S1 (90% CI) | Total-order ST (90% CI) |
|---|---|---|---|
| 1 | recruitment variability | 0.34 (0.26–0.42) | 0.44 (0.37–0.52) |
| 2 | biomass surveys | 0.31 (0.24–0.38) | 0.36 (0.29–0.43) |
| 3 | natural mortality | 0.17 (0.10–0.25) | 0.20 (0.16–0.25) |
| 4 | life history x | 0.04 (0.00–0.10) | 0.09 (0.06–0.11) |
| 5 | production biomass | 0.03 (0.00–0.07) | 0.04 (0.02–0.08) |
| 6 | transfer efficiency | 0.06 (0.02–0.10) | 0.04 (0.02–0.07) |
| 7 | benthic npp | 0.03 (0.00–0.09) | 0.04 (0.02–0.07) |
| 8 | landings | 0.04 (0.00–0.09) | 0.04 (0.02–0.06) |
| 9 | biomass competitors | 0.02 (0.00–0.04) | 0.03 (0.02–0.05) |
| 10 | food web fraction | 0.00 (0.00–0.04) | 0.03 (0.01–0.06) |
| 11 | disturbance | 0.02 (0.00–0.06) | 0.02 (0.00–0.04) |
| 12 | environment | 0.00 (0.00–0.03) | 0.02 (0.01–0.04) |
| 13 | carbon conversion | 0.02 (0.00–0.06) | 0.02 (0.00–0.05) |
| 14 | pelagic npp | 0.02 (0.00–0.06) | 0.02 (0.00–0.04) |
| 15 | habitat areas | 0.00 (0.00–0.02) | 0.01 (0.00–0.01) |
| 16 | habitat preference | 0.01 (0.00–0.02) | 0.01 (0.01–0.01) |
| 17 | process error | 0.00 (0.00–0.02) | 0.01 (0.00–0.01) |
| 18 | diet | 0.00 (0.00–0.01) | 0.01 (0.00–0.01) |
| 19 | initial depletion | 0.00 (0.00–0.00) | 0.00 (0.00–0.01) |
| 20 | recruitment supply | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 21 | coral herbivory | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |

Design: N = 300 base samples × (21 factors + 2) = 6,900 model evaluations, each with survey anchoring. Output: log of summed 2022–2024 MMSY of the 13 trap-focus groups. Bootstrap: 300 replicates.

### Key findings

1. **Fishery-independent surveys are the most valuable data, through two routes.** Together they explain 79% of the variance of total trap-fishery MMSY.
   * **Survey biomass level** (ST 0.36): NCRMP sampling error and detectability, or the biomass prior where no survey exists. For surveyed units the detectability prior dominates by construction. Its CV is 0.5, against a sampling-error CV of 0.13–0.19 for the three-survey mean, and it expresses what share of each unit's stock lies on the hard-bottom survey frame and is seen by divers.
   * **Recruitment variability in the survey years** (ST 0.44). Surveys anchor productivity, so an unknown recruitment pulse in the survey years changes the productivity the model infers from them. This factor is large for every surveyed unit (ST 0.30–0.51) and near zero for units without surveys. Longer and more frequent survey series, which the calibration already uses to condition the deviations, reduce it directly.

   One of these two factors is the top-ranked source for 16 of 18 FMP and model units.
2. **Life history is next.** Natural mortality (ST 0.20) and the per-recruit MSY fraction x, which depends on growth, maturity and selectivity (ST 0.09), together explain about a quarter to a third of the variance. MMSY = x·M·K, so these scale yield directly once surveys fix biomass.
3. **For units without a survey, the energy budget matters.** Benthic NPP, transfer efficiency, food-web fraction, P/B and competitor biomass have a combined ST above 0.3 for: Spiny lobster; Snapper 6; Snapper 1, 2 (deep); Dolphinfish and wahoo and Non-FMP: jacks. For these units, primary-production and food-web studies (or a biomass survey) would reduce uncertainty most.
4. **Landings data matter where catch is large relative to the stock.** For Triggerfish (queen triggerfish); Snapper 3, 4, 5 (shallow); Grouper 3–6 and Angelfish, the historical landings and expansion factor have ST > 0.1: catch is large relative to these stocks, so the landings record shapes the biomass path the surveys are matched against. Except for queen triggerfish (published from 1998), their pre-2012 landings are reconstructed from all-species totals and 2012–2016 composition (an assumption). Species-level confidential landings (SEFSC CCL) would resolve this.
5. **Not priorities for MMSY:** coral herbivory, recruitment supply, initial depletion (ST < 0.005). Recruitment supply here means the open-recruitment share and immigration, not year-to-year recruitment variability. Coral–herbivory and recruitment supply act only in projections or leave MMSY = x·M·K unchanged by construction. They still matter for projected status and scenario results.
6. **In the calibrated posterior, the assessment MSY proxies dominate for the two assessed stocks.** Removing a stock's proxy changes it substantially: Spiny lobster (median +74%, interval ×7.2); Triggerfish (queen triggerfish) (median +146%, interval ×7.0). Each catch-feasibility constraint shifts its unit's median by at most 7%.
7. **Surveys and the assessment disagree on queen triggerfish scale.** With its MSY proxy withheld, the survey-anchored model predicts 68,700 lb (90% 28,200–166,200) against the assessment's 22,025 lb, about 3.1× higher. Lobster, which has no survey, is predicted at 242,000 lb against 127,000 lb, inside its wide interval. Either NCRMP detectability for queen triggerfish is higher than the habitat-use prior assumes (more of the stock is counted), or the per-recruit yield fraction is lower than the SAR life history implies. A detectability calibration would resolve this directly.

**Recommended data priorities** (by expected variance reduction and feasibility):

1. **More frequent surveys and survey detectability.** Annual rather than biennial NCRMP surveys would pin down the recruitment state in the survey years (the top Sobol' factor). Calibrate diver counts against an absolute method (paired trap–visual or video surveys), and extend surveys to the 30–100 m shelf and Lang Bank.
2. **Biomass surveys for unsurveyed units.** Lobster and conch density surveys (DPNR/UVI, SEAMAP-C), and deepwater snapper and pelagic indices.
3. **Life history.** St. Croix otolith ages (SEFSC) and TIP lengths for growth, M and selectivity of the reef-fish units, especially parrotfish, surgeonfish, squirrelfish and goatfish (life-history ST 0.1–0.4).
4. **Species-level landings.** Confidential SEFSC Caribbean Commercial Landings by species and gear, 1983–2011, to replace the composition reconstruction for snappers, angelfishes and groupers.
5. **Energy-budget studies.** St. Croix benthic production, transfer efficiency and competitor biomass, which matter mainly for lobster, yellowtail and deepwater snappers, jacks and pelagics.

### 2. Ecosystem-level data requirements

| Data requirement | Public sources | Private / unpublished sources | Sobol' ST on total MMSY (90% CI) | Rank |
|---|---|---|---|---|
| Benthic primary production by habitat | Literature rates (Adey & Steneck 1985 St. Croix; Naumann et al. 2013; Juman 2005a; Wanders 1976; Gattuso et al. 1998); deeper shelf from ETOPO 2022 + OC-CCI Kd490 + SeaWiFS/MODIS PAR (APIs) | St. Croix-specific benthic metabolism measurements (UVI, NPS Buck Island; unpublished) | 0.04 (0.02–0.07) | #7 of 21 |
| Pelagic primary production | Satellite NPP ensemble (MODIS VGPM, VIIRS; NOAA PFEG ERDDAP); computed VGPM/Eppley (OC-CCI, CRW, PAR); CMIP6 projections | — | 0.02 (0.00–0.04) | #14 of 21 |
| Trophic transfer efficiency | Literature (Pauly & Christensen 1995; SEDAR103-DW-20); Ecopath models (Opitz 1996) | Site-specific Ecopath/EwE updates (unpublished) | 0.04 (0.02–0.07) | #6 of 21 |
| Food-web (detrital) fraction of NPP | Ecopath detritus flows (Opitz 1996); literature | — | 0.03 (0.01–0.06) | #10 of 21 |
| Habitat areas and quality (coral cover) | NOAA NCCOS 2002 USVI benthic habitat map (ArcGIS REST); NCRMP sample frame (NTOT); NCRMP benthic surveys (coral cover 2017–2021); ETOPO 2022 | Higher-resolution habitat maps (NCCOS 2017 for STT/STJ only; St. Croix update needed) | 0.01 (0.00–0.01) | #15 of 21 |
| Biomass of non-fishery competitors | Opitz (1996) balanced model; NCRMP RVC (small reef fish); literature on invertebrate densities | UVI/DPNR invertebrate surveys (unpublished) | 0.36 (0.29–0.43) | #2 of 21 |
| Diet composition | Randall (1967); Opitz (1996); FishBase trophic levels; stable-isotope studies | Gut-content and isotope data (UVI theses) | 0.01 (0.00–0.01) | #18 of 21 |
| Habitat use (preferences) | NCRMP occupancy by stratum (public data); FishBase/SeaLifeBase habitat fields | Telemetry (e.g., SEDAR80-RD03 QT home range, St. Croix) | 0.01 (0.01–0.01) | #16 of 21 |
| Environmental drivers (SST, DHW, Kd490, Sargassum, lionfish) | Coral Reef Watch, Pathfinder, OC-CCI, USF AFAI (NOAA ERDDAP APIs); NCRMP lionfish density (NCEI) | TCRMP temperature loggers (UVI, by request) | 0.02 (0.01–0.04) | #12 of 21 |
| Hurricanes, trap losses and ghost fishing | NHC HURDAT2 (API); Clark et al. 2012 (NOAA TM NOS NCCOS 147, trap loss); Renchen et al. 2010; Arthur et al. 2014 | DPNR trap-loss reports after hurricanes; disaster-assistance records | 0.02 (0.00–0.04) | #11 of 21 |
| Coral growth, bleaching and herbivory | NCRMP benthic surveys (NCEI); Mumby et al. 2006, 2007 | TCRMP benthic time series (UVI, by request) | 0.00 (0.00–0.00) | — |
| Larval supply / connectivity | Kough, Paris & Butler 2013; Antoni 2017 (QT genetics); biophysical connectivity models | CARICOOS/biophysical model output (by request) | 0.00 (0.00–0.00) | — |
| Initial (1983) depletion | SEDAR assessments (relative biomass trajectories); historical CPUE | — | 0.00 (0.00–0.01) | — |
| Reporting expansion factor | SEDAR80-RD17 (St. Croix expansion factors 1974–2002) | DPNR license and compliance records | 0.04 (0.02–0.06) | #8 of 21 |

### 3. Data requirements and sources by FMP unit

Sensitivity columns give the Sobol' total-order index of **that unit's** log MMSY to each data source (90% bootstrap interval) and its rank among the 21 data-source factors. For groups without a survey, the `biomass surveys` factor is the uncertainty of the biomass prior that a survey would replace. The last column gives the posterior effect of removing the unit's own catch-feasibility constraint or assessment benchmark from the calibration.

#### Spiny lobster

Species: *Panulirus argus*. Model group: `spiny_lobster`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | SEDAR91-DW-09 (St. Croix lobster landings by gear 1975–2023); NOAA ACL monitoring (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real (published); gear split published | 0.00 (0.00–0.00) | — | -1% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | none routinely (NCRMP counts fish only); SEAMAP-Caribbean and UVI studies (episodic) | DPNR/UVI survey data (unpublished) | not available (prior only) | 0.28 (0.24–0.32) | #1 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | SEDAR 57 (M 0.34, growth, maturity, selectivity); SeaLifeBase (AquaMaps thermal range) | SEFSC Caribbean Fisheries Branch otolith ageing data | assessment values | 0.18 (0.15–0.21) | #5 of 21 | — |
| Assessment reference points / benchmarks | SEDAR 57 St. Croix update (SEDAR91-RD20): MSY proxy 127,000 lb (used in calibration); OFL/ABC/ACL (Federal Register 2024-09227) | — | real (calibration anchor) | not in prior (posterior only) |  | +74% median; interval ×7.18 |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.05 (0.04–0.06) | #8 of 21 | — |
| Length compositions (catch) | SEDAR 57 / SEDAR 91 data-workshop length data | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.06 (0.05–0.07) | #7 of 21 | — |

#### Queen conch

Species: *Aliger gigas*. Model group: `queen_conch`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring, Queen Conch FMP (2012–2019) and St. Croix FMP (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | DPNR/UVI conch abundance surveys (reports); SEAMAP-Caribbean conch surveys | DPNR/UVI survey data (unpublished) | not available (prior only) | 0.55 (0.48–0.63) | #1 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | SeaLifeBase; Stoner & Ray-Culp 2000 (Allee threshold); SEDAR 14 (2007, not accepted) | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.12 (0.10–0.15) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.03 (0.03–0.04) | #7 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.05 (0.04–0.06) | #5 of 21 | — |

#### Triggerfish (queen triggerfish)

Species: *Balistes vetula*. Model group: `queen_triggerfish`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | SEDAR80-WP-10 (QT landings and trips by gear 1998–2019); NOAA ACL monitoring (2012–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real (published); gear split published | 0.14 (0.03–0.26) | #5 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.14 (0.03–0.26) | #5 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.56 (0.46–0.68) | #1 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | St. Croix QT SAR 2024 (M 0.18, K 0.15, Linf 43 cm, L50 21.4 cm); SEDAR80-RD02 (USVI age and growth) | SEFSC Caribbean Fisheries Branch otolith ageing data | assessment values | 0.39 (0.20–0.59) | #3 of 21 | — |
| Assessment reference points / benchmarks | St. Croix QT SAR 2024: long-term yield at F_SPR40% 22,025 lb (used in calibration); OFL 22,773 lb | — | real (calibration anchor) | not in prior (posterior only) |  | +146% median; interval ×7.00 |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.03 (0.01–0.07) | #14 of 21 | — |
| Length compositions (catch) | SEDAR80-WP-06 (St. Croix TIP lengths) | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.19 (0.10–0.27) | #3 of 21 | — |

#### Parrotfish 2

Species: princess, queen, redband, redfin, redtail, stoplight, striped parrotfish. Model group: `parrotfish_2`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.06 (0.04–0.09) | #5 of 21 | -1% median; interval ×1.01 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.06 (0.04–0.09) | #5 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.38 (0.32–0.47) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.37 (0.29–0.47) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.00) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.10 (0.08–0.14) | #4 of 21 | — |

#### Parrotfish 1 (harvest prohibited)

Species: blue, midnight, rainbow parrotfish. Model group: `parrotfish_1`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | none (harvest prohibited) | — | zero (prohibited) | n/a |  | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | n/a |  | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rare in counts); NCEI 0172377 parrotfish 2001–2016 | TCRMP fish data (UVI, by request) | not available (prior only) | n/a |  | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | n/a |  | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | n/a |  | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | n/a |  | — |

#### Surgeonfish

Species: blue tang, doctorfish, ocean surgeonfish. Model group: `surgeonfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.03 (0.00–0.05) | #5 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.03 (0.00–0.05) | #5 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.29 (0.25–0.34) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.24 (0.18–0.31) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.00) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.07 (0.05–0.08) | #4 of 21 | — |

#### Grunts

Species: bluestriped, white grunt. Model group: `grunts`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.08 (0.05–0.13) | #4 of 21 | +0% median; interval ×1.01 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.08 (0.05–0.13) | #4 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.31 (0.26–0.37) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.26 (0.19–0.35) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.01) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.07 (0.04–0.10) | #5 of 21 | — |

#### Snapper 3, 4, 5 (shallow)

Species: gray, lane, mutton snapper, schoolmaster. Model group: `snappers_shallow`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.20 (0.17–0.23) | #3 of 21 | +0% median; interval ×0.98 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.20 (0.17–0.23) | #3 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.20 (0.16–0.24) | #4 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.33 (0.23–0.45) | #2 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.01–0.03) | #13 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.09 (0.05–0.16) | #5 of 21 | — |

#### Snapper 6

Species: yellowtail snapper. Model group: `yellowtail_snapper`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.21 (0.18–0.26) | #2 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.23 (0.19–0.28) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.01–0.02) | #11 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.05 (0.04–0.06) | #5 of 21 | — |

#### Snapper 1, 2 (deep)

Species: black, blackfin, silk, vermilion, queen snapper. Model group: `snappers_deep`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.37 (0.31–0.43) | #1 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.09 (0.07–0.11) | #4 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.01–0.02) | #9 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.03 (0.03–0.04) | #5 of 21 | — |

#### Grouper 3–6

Species: coney, graysby, red hind, rock hind, black, red, tiger, yellowfin, misty grouper. Model group: `groupers_shallow`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.10 (0.08–0.14) | #4 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.10 (0.08–0.14) | #4 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.40 (0.34–0.48) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.32 (0.23–0.43) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.04 (0.01–0.08) | #13 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.08 (0.05–0.11) | #5 of 21 | — |

#### Squirrelfish

Species: longspine squirrelfish. Model group: `squirrelfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.04 (0.01–0.08) | #5 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.04 (0.01–0.08) | #5 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.28 (0.24–0.33) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.27 (0.20–0.35) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.00–0.04) | #13 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.13 (0.10–0.18) | #3 of 21 | — |

#### Angelfish

Species: French, gray, queen angelfish. Model group: `angelfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and St. Croix FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.24 (0.19–0.31) | #3 of 21 | -0% median; interval ×0.96 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.24 (0.19–0.31) | #3 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.21 (0.16–0.27) | #4 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.33 (0.25–0.42) | #2 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.00–0.02) | #8 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.06 (0.05–0.08) | #5 of 21 | — |

#### Dolphinfish and wahoo

Species: *Coryphaena hippurus*, *Acanthocybium solandri*. Model group: `pelagics`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring, St. Croix FMP (dolphinfish, wahoo 2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | none (highly migratory); ICCAT/regional CPUE | TCRMP fish data (UVI, by request) | not available (prior only) | 0.35 (0.29–0.42) | #1 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.21 (0.17–0.25) | #3 of 21 | — |
| Assessment reference points / benchmarks | ACL only (Federal Register 2022-19409); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.01–0.01) | #10 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.03 (0.02–0.03) | #5 of 21 | — |

#### Non-FMP trap bycatch: boxfishes

Species: trunkfishes, cowfishes. Model group: `boxfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.05 (0.03–0.08) | #5 of 21 | -5% median; interval ×0.94 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.05 (0.03–0.08) | #5 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.29 (0.24–0.34) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.30 (0.23–0.37) | #3 of 21 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.00) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.15 (0.11–0.20) | #3 of 21 | — |

#### Non-FMP trap bycatch: goatfishes

Species: spotted, yellow goatfish. Model group: `goatfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.01 (0.00–0.01) | #8 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.01 (0.00–0.01) | #8 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.40 (0.34–0.46) | #2 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.32 (0.25–0.40) | #3 of 21 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.00) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.09 (0.06–0.12) | #4 of 21 | — |

#### Non-FMP trap bycatch: wrasses

Species: hogfish and other wrasses. Model group: `wrasses_hogfish`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.04 (0.00–0.10) | #8 of 21 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.04 (0.00–0.10) | #8 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.39 (0.34–0.44) | #1 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.34 (0.24–0.48) | #3 of 21 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.00–0.01) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.11 (0.06–0.19) | #4 of 21 | — |

#### Non-FMP: jacks

Species: bar, horse-eye, crevalle jack and others. Model group: `jacks`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.13 (0.11–0.15) | #3 of 21 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.24 (0.20–0.29) | #2 of 21 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.01–0.02) | #11 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.04 (0.03–0.05) | #5 of 21 | — |

#### Non-FMP trap bycatch: porgies

Species: jolthead, saucereye porgy and others. Model group: `porgies`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019); not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.08 (0.05–0.11) | #4 of 21 | -7% median; interval ×0.98 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 8 (all-species trips by gear, 1998–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 1998–2019 (all species); other years derived from landings (assumption) | 0.08 (0.05–0.11) | #4 of 21 | — |
| Fishery-independent abundance / biomass | NCRMP St. Croix reef visual census (NCEI 0224406, 0176080, 0216069, 0270582; biennial 2015–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012 (NCEI 0206670) | TCRMP fish data (UVI, by request) | real: NCRMP 2015–2019 anchor the energy share; 2021 held out for validation | 0.44 (0.36–0.54) | #1 of 21 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.30 (0.22–0.41) | #3 of 21 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.03 (0.00–0.06) | #11 of 21 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.07 (0.05–0.11) | #5 of 21 | — |

### 4. Summary matrix: Sobol' total-order index by FMP unit and data type

| FMP unit | Biomass surveys | Life history (x, M, P/B) | Landings and expansion | Habitat use and diet | Primary production and transfer |
|---|---|---|---|---|---|
| Spiny lobster | 0.28 (0.24–0.32) | 0.18 (0.15–0.21) | 0.00 (0.00–0.00) | 0.05 (0.04–0.06) | 0.32 (0.26–0.38) |
| Queen conch | 0.55 (0.48–0.63) | 0.12 (0.10–0.15) | 0.00 (0.00–0.00) | 0.03 (0.03–0.04) | 0.11 (0.10–0.14) |
| Triggerfish (queen triggerfish) | 0.56 (0.46–0.68) | 0.39 (0.20–0.59) | 0.14 (0.03–0.26) | 0.03 (0.01–0.07) | 0.25 (0.03–0.53) |
| Parrotfish 2 | 0.38 (0.32–0.47) | 0.37 (0.29–0.47) | 0.06 (0.04–0.09) | 0.00 (0.00–0.00) | 0.04 (0.00–0.11) |
| Parrotfish 1 (harvest prohibited) | n/a | n/a | n/a | n/a | n/a |
| Surgeonfish | 0.29 (0.25–0.34) | 0.24 (0.18–0.31) | 0.03 (0.00–0.05) | 0.00 (0.00–0.00) | 0.02 (0.00–0.05) |
| Grunts | 0.31 (0.26–0.37) | 0.26 (0.19–0.35) | 0.08 (0.05–0.13) | 0.00 (0.00–0.01) | 0.03 (0.00–0.07) |
| Snapper 3, 4, 5 (shallow) | 0.20 (0.16–0.24) | 0.33 (0.23–0.45) | 0.20 (0.17–0.23) | 0.02 (0.01–0.03) | 0.04 (0.02–0.08) |
| Snapper 6 | 0.21 (0.18–0.26) | 0.23 (0.19–0.28) | 0.00 (0.00–0.00) | 0.02 (0.01–0.02) | 0.41 (0.35–0.48) |
| Snapper 1, 2 (deep) | 0.37 (0.31–0.43) | 0.09 (0.07–0.11) | 0.00 (0.00–0.00) | 0.01 (0.01–0.02) | 0.33 (0.28–0.39) |
| Grouper 3–6 | 0.40 (0.34–0.48) | 0.32 (0.23–0.43) | 0.10 (0.08–0.14) | 0.04 (0.01–0.08) | 0.09 (0.03–0.19) |
| Squirrelfish | 0.28 (0.24–0.33) | 0.27 (0.20–0.35) | 0.04 (0.01–0.08) | 0.02 (0.00–0.04) | 0.08 (0.00–0.18) |
| Angelfish | 0.21 (0.16–0.27) | 0.33 (0.25–0.42) | 0.24 (0.19–0.31) | 0.01 (0.00–0.02) | 0.01 (0.00–0.02) |
| Dolphinfish and wahoo | 0.35 (0.29–0.42) | 0.21 (0.17–0.25) | 0.00 (0.00–0.00) | 0.01 (0.01–0.01) | 0.39 (0.34–0.46) |
| Non-FMP trap bycatch: boxfishes | 0.29 (0.24–0.34) | 0.30 (0.23–0.37) | 0.05 (0.03–0.08) | 0.00 (0.00–0.00) | 0.03 (0.00–0.09) |
| Non-FMP trap bycatch: goatfishes | 0.40 (0.34–0.46) | 0.32 (0.25–0.40) | 0.01 (0.00–0.01) | 0.00 (0.00–0.00) | 0.01 (0.00–0.04) |
| Non-FMP trap bycatch: wrasses | 0.39 (0.34–0.44) | 0.34 (0.24–0.48) | 0.04 (0.00–0.10) | 0.01 (0.00–0.01) | 0.12 (0.00–0.29) |
| Non-FMP: jacks | 0.13 (0.11–0.15) | 0.24 (0.20–0.29) | 0.00 (0.00–0.00) | 0.01 (0.01–0.02) | 0.43 (0.37–0.52) |
| Non-FMP trap bycatch: porgies | 0.44 (0.36–0.54) | 0.30 (0.22–0.41) | 0.08 (0.05–0.11) | 0.03 (0.00–0.06) | 0.03 (0.00–0.08) |

Notes: indices of grouped factors are summed (an upper bound on their joint total effect). Groups outside the trap focus (queen conch, yellowtail, deepwater snappers, jacks, pelagics) are carried in the food web but not calibrated, so their sensitivities describe prior uncertainty only.



# Appendix G. Software and reproducibility {-}

CaribTTM is an R package. Its source files and exported functions are listed below.

* `acquire.R`: domain_bbox, annualize_grid, erddap_griddap_url, parse_erddap_csv, fetch_erddap_series, erddap_info, erddap_time_coverage, erddap_lat_descending, ocean_source_catalog, fetch_npp_ensemble, fetch_opendap_series, fetch_copernicus_series, fetch_nccos_habitat_areas, nccos_class_map, map_habitat_classes, fetch_hurdat2, parse_hurdat2, hurricane_disturbances, acquire_project_data
* `acquire_sources.R`: erddap_meta, fetch_erddap_timeseries, vgpm_npp, day_length, fetch_vgpm_ensemble, cmip6_catalog, fetch_cmip6_series, cmip6_delta_projection, fetch_bathymetry, light_limited_npp, fetch_afai_index
* `decision.R`: catch_msy, method_comparison, value_of_information, mp_status_quo, mp_fixed, mp_spf_ceiling, mp_cpue_hcr, default_mps, run_mse
* `example.R`: ttm_example_project, write_ttm_templates
* `forcing.R`: scenario_names, build_covariates, build_drivers, env_multipliers, aggregate_gridded_covariate, read_gridded_netcdf
* `inputs.R`: ttm_pools, ttm_default_settings, read_ttm_project, validate_ttm_project, print.ttm_project
* `life_history.R`: lm_from_linf, per_recruit_xmsy, life_history_xmsy, pt_shape
* `ncrmp.R`: read_ncrmp_fish, ncrmp_stratified_biomass, ncrmp_to_inputs
* `parameters.R`: rlnorm_cv, rbeta_cv, draw_parameters, group_trophic_level
* `plots.R`: ttm_palette, ttm_status_palette, plot_energy_budget, plot_reference_points, plot_scenario_status, plot_trajectories, plot_effort_ceilings, plot_habitat_drivers, plot_sir, save_standard_plots, plot_environment, plot_disturbances, plot_sensitivity, plot_validation, plot_loo_benchmarks, plot_eco_indices, plot_ensemble, plot_method_comparison, plot_voi, plot_mse, plot_sobol
* `psis.R`: psis_smooth
* `recruitment.R`: draw_rec_devs, condition_rec_devs
* `robustness.R`: sensitivity_analysis, sir_diagnostics, self_test, ecosystem_overfishing_indices, run_structural_ensemble, default_structural_variants
* `run.R`: run_ttm, focus_groups, has_driver_uncertainty, index_nll, benchmark_nll, catch_feasibility_nll, apply_sir, prior_results, prior_reference_points, print.ttm_results, regenerate_pars
* `simulate.R`: simulate_ttm
* `sobol.R`: sobol_factors, sobol_analysis, sobol_estimate, data_influence
* `summaries.R`: get_metric, summarize_timeseries, reference_points, aggregate_mmsy, gear_allocation, ecosystem_indicators, benchmark_comparison, write_spf_inputs, process_diagnostics
* `units.R`: productivity_units, convert_productivity, t_to_lb, lb_to_t
* `validation.R`: validate_out_of_sample, loo_benchmarks, retrospective_peel

To reproduce the St. Croix results, run from the repository root:

```
Rscript -e 'devtools::load_all("."); acquire_project_data("Projects/StThomas_Trap")'   # optional: refresh API data
Rscript Projects/StThomas_Trap/run_stthomas.R            # main run, robustness, validation, MSE
Rscript Projects/StThomas_Trap/run_structural_ensemble.R 1500 4
Rscript docs/build_input_tables.R
Rscript docs/technical_memo/build_memo.R
```

Unit tests: `devtools::test()`. Acquired data are stored in `Projects/StThomas_Trap/data/acquired/` with an acquisition log. Data-raw scripts (`Projects/StThomas_Trap/data-raw/`) regenerate:

* the Opitz and FishBase priors;
* the life-history x and B_MSY/K priors;
* the light index;
* the placeholder time series.


