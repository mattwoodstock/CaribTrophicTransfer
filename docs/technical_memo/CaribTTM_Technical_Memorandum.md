---
title: "CaribTTM: A Habitat-Resolved Trophic Transfer Model for Multispecies Sustainable Yield in U.S. Caribbean Fisheries"
subtitle: "Model description, data, uncertainty and validation, with application to the St. Thomas trap fishery (St. Thomas/St. John district)"
author: "Technical Memorandum: draft for internal and Center for Independent Experts review"
date: "Draft of December 2026"
lang: en-US
---

**Suggested citation.** [Authors]. 2026. CaribTTM: a habitat-resolved trophic transfer model for multispecies sustainable yield in U.S. Caribbean fisheries. Model description, data, uncertainty and validation, with application to the St. Thomas trap fishery (St. Thomas/St. John district). Draft technical memorandum, SEDAR 103 supporting document.

**Status of this document.** This is a working draft. The model structure, data pipeline, uncertainty framework and diagnostics are complete and tested. The application is to the St. Thomas trap fishery, modelled as the St. Thomas/St. John (STT/STJ) management district because landings, assessments, surveys and the FMP report the two islands together. It uses public fishery and survey data:

* landings, effort and the expansion factor from SEDAR documents and NOAA ACL monitoring;
* NCRMP reef-fish and benthic surveys of St. Thomas/St. John;
* the SEDAR 91 STT/STJ spiny lobster MSY proxy.

The run uses the complete input set in `Projects/StThomas_Trap/data_assumed/`. The directory `Projects/StThomas_Trap/data/` holds only publicly available values, and `data/input_inventory.xlsx` lists the inputs that exist and those still to be gathered.

The remaining assumptions are flagged in the input files and listed in Section 13 and Appendix B: pre-2012 landings composition, reef-fish gear splits, survey detectability and several ecological process magnitudes. A formal sensitivity analysis ranks the data sources (Section 10; Appendix F). **The results are not management advice.**

**Reproducibility.** The tables in this memorandum are generated from the project input files and the model outputs by `docs/technical_memo/build_memo.R`. Text and numbers therefore come from the same model run. The run reported here took 163.0 min.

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

The St. Thomas trap fishery case study (St. Thomas/St. John district) covers 1983–2045. It applies the model to 19 Fishery Management Plan complexes and 10 competitor groups across seven benthic habitats and the shelf pelagic zone. The trap-relevant complexes and the assessed stocks (spiny lobster, SEDAR 91; queen triggerfish, SEDAR 80) form the calibration focus.

# Executive summary {-}


**Purpose.** CaribTTM estimates how much yield each functional group, guild and gear in the St. Thomas/St. John trap fishery can sustain, given:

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
  - the St. Thomas/St. John reporting expansion factor (1.49 ± 32%);
  - NCRMP stratified biomass for 12 reef-fish groups, 2013–2021;
  - the SEDAR 91 equilibrium MSY proxy for spiny lobster, and the queen triggerfish OFLs for comparison.
* **Two input sets:** `data/` holds only publicly documented values, with an inventory of what exists and what must still be gathered; `data_assumed/` fills the gaps with listed assumptions so the model runs.
* **Full uncertainty propagation.** NCRMP surveys anchor the energy partition of each surveyed group in every draw, and the survey trends condition annual recruitment deviations. Adaptive importance sampling then conditions on the lobster MSY proxy and on the feasibility of historical landings.
* **A review toolkit:**
  - a formal Sobol' sensitivity analysis by data source;
  - leave-one-source-out posterior influence;
  - out-of-sample validation against real held-out data;
  - a simulation self-test;
  - a structural ensemble of nine pooled variants plus nine optional-process variants;
  - an independent catch-only comparator;
  - closed-loop management strategy evaluation.

**Main St. Thomas/St. John findings.**

1. **Spiny lobster is the binding constraint.** Expanded lobster landings (121,000 lb yr⁻¹) are 81% of the median MMSY of 148,800 lb (90% 94,800–211,000) and close to the SEDAR 91 MSY proxy of 129,918 lb. P(overfishing) at current catch is 0.31.
2. **Lobster chokes every gear that lands it.** The median trap effort ceiling is 1.17× current effort (90% 0.79–2.08), so traps have little room to grow. Hook-and-line, which does not land lobster, could grow about 5× before queen triggerfish binds.
3. **The finfish complexes are lightly exploited.** All 12 calibrated finfish groups are fished at under 20% of median MMSY, at 1.3–3.4× B_MSY. Queen triggerfish MMSY (209,000 lb) lies between the 2025 and 2024 OFLs (193,378 and 283,918 lb). The finfish intervals are wide because survey biomass must be expanded from the NCRMP frame to a shelf that is only partly mapped.
4. **Validation is mixed.**
   * Held-out lobster CPUE is well predicted (anomaly correlation 0.77), and the held-out 2021 NCRMP survey falls inside the 90% interval for 12 of 13 groups.
   * Boxfishes are far outside: their landings are large for their survey biomass.
   * Queen triggerfish CPUE levels are reproduced, but not their year-to-year changes.
5. **Climate is the largest projected stressor.** By 2043–2045 under SSP5-8.5, MMSY falls by about 20% for lobster and queen triggerfish, 25% for shallow groupers and 29% in total. Open-access effort raises lobster P(overfishing) to 0.36; a 25% trap reduction lowers it to 0.11.
6. **Status must be judged against a dynamic baseline.** In closed-loop simulation the static 0.5 B_MSY criterion flags about half of all futures, because short-lived groups dip below it without fishing. Against a dynamic B₀, the fishing-attributable risk is 0.03–0.07, rising to 0.19 if the assessment is 50% optimistic.
7. **The ecosystem is not overfished** by Link & Watson's (2019) criteria. The Ryther index is 0.13–0.14 t km⁻² yr⁻¹ and the Fogarty ratio 0.20–0.22‰ in 2022–2024.
8. **What would most improve the estimates.** The formal Sobol' analysis ranks the data sources:
   * Life history comes first: natural mortality, per-recruit x and B_MSY/K together explain 51% of the variance in total trap-fishery MMSY.
   * Fishery-independent surveys come next, through recruitment variability in the survey years (36%) and survey biomass and detectability (26%).
   * Transfer efficiency and benthic production matter for lobster and for the units without surveys.
   * Landings matter for boxfishes, porgies and queen triggerfish.

   Sources by FMP unit, public and private, with each unit's sensitivity, are in *Data Requirements, Sources and Model Sensitivity*.

**Status.** The model, data pipeline and diagnostics are complete and tested. Every assumption is listed in a register with its basis and how it is tested. Remaining assumptions are flagged: pre-2012 landings composition, gear splits carried over from St. Croix, no-take shares, survey detectability and expert-informed process magnitudes. The results are not yet management advice.



# Introduction

## Management context

Federal fisheries in the U.S. Caribbean are managed by the Caribbean Fishery Management Council (CFMC) under island-based Fishery Management Plans (FMPs) for Puerto Rico, St. Thomas/St. John and St. Croix. The island-based FMPs, including the St. Thomas and St. John FMP, took effect in 2022. Under these plans, annual catch limits (ACLs) are set for species complexes defined mostly by taxonomy and catch composition. Only a handful of stocks have full or data-limited assessments:

* Caribbean spiny lobster (SEDAR 57 and its update);
* queen triggerfish (SEDAR 80);
* yellowtail snapper and stoplight parrotfish in some islands.

Every other complex relies on landings-based catch limits. These limits do not account for the productive capacity of the ecosystem, for interactions among species caught together, or for changing environmental conditions.

SEDAR 103 develops an **integrated trophic frontier framework** to fill this gap (SEDAR103-DW-20). It has three linked steps:

1. A **trophic transfer model** estimates the multispecies maximum sustainable yield (MMSY) that the ecosystem's primary production can support for each functional group and guild.
2. A **stochastic production frontier** (SPF) relates landings to effort, gear and environmental inputs, and identifies the frontier of efficient production.
3. A **management framework** aligns harvest caps with ecological capacity through effort ceilings, choke-group constraints and harvest control rules.

This memorandum documents the first component, the CaribTTM package. It describes how the model was built for, and applied to, the St. Thomas trap fishery (the St. Thomas/St. John management district; the model was first configured for St. Croix). The SPF is being developed separately by collaborators, and CaribTTM provides it with tables of group, guild and gear MMSY and effort ceilings. The SPF itself is outside the scope of this memorandum.

## Why a trophic-transfer approach

Single-species assessment needs long, contrast-rich time series of catch and abundance. Most Caribbean complexes lack these. Ecosystem models such as Ecopath with Ecosim (Christensen & Walters 2004) represent food-web interactions explicitly, but they need detailed diet, consumption and biomass data for every group, and their yield estimates are sensitive to poorly known vulnerability parameters.

The trophic transfer approach sits between these extremes. It accepts that the absolute production of a reef system is bounded by:

* the primary production of its habitats;
* the efficiency with which that production is transferred up the food web.

It then asks how that bounded production is shared among exploited and unexploited consumers, and what fraction of each group's production can be harvested sustainably. Ecosystem-level fishing limits were developed on the same logic (Link & Watson 2019), and "energy-to-fish" approaches of this kind have been used to set ecosystem-level fishing caps elsewhere.

The approach is attractive for St. Thomas/St. John for four reasons:

1. **Habitat data are good.** NOAA's National Centers for Coastal Ocean Science (NCCOS) benthic habitat map covers the shelf, and satellite products give the pelagic and deeper-shelf production.
2. **Anchors exist.** The SEDAR 91 lobster MSY proxy and NCRMP surveys of 12 reef-fish groups fix the absolute scale; the queen triggerfish assessment provides a survey trend and OFLs for comparison.
3. **The gear is non-selective.** Fish and lobster traps catch dozens of species at once, so effort-based controls informed by multispecies caps fit the fishery better than species-by-species ACLs.
4. **Conditions are changing.** Coral loss, warming, hurricanes, invasive lionfish and *Sargassum* inundations are documented and can be represented as forcing on production, habitat quality and survival.

## Objectives of this work

The work had six objectives:

1. **Upgrade the model.** Extend the proof-of-concept TTM in SEDAR103-DW-20 so that it estimates group- and guild-level MMSY under prevailing perturbations and oceanographic, habitat and fisheries conditions, with defensible theory for each process.
2. **Automate data acquisition.** Acquire every input that has a public API automatically (sea-surface temperature, degree heating weeks, chlorophyll, water clarity, primary production, climate projections, habitat areas, bathymetry, hurricanes, species traits). The user must always be able to override.
3. **Propagate uncertainty.** Carry input and observation uncertainty through to outputs, and condition outputs on assessment benchmarks and on historical landings.
4. **Validate and stress-test the model** to the standard expected of a Center for Independent Experts (CIE) review: out-of-sample validation, simulation self-tests, sensitivity and structural uncertainty, independent comparators, and closed-loop management strategy evaluation.
5. **Apply the model to the St. Thomas trap fishery** as a case study, from the start of the commercial landings series used in assessments (1983) to 2045, under climate, hurricane, disease, effort and management scenarios.
6. **Document everything** so that each parameter, process and assumption is traceable to data, literature or explicit expert judgement.

## Structure of this memorandum

* **Section 2** describes the study area and the fishery.
* **Sections 3–7** describe the model: overview, primary production, trophic transfer, carrying capacity and ecological modifiers, and population dynamics and reference points.
* **Section 8** describes the data and how each parameter was obtained.
* **Section 9** describes the uncertainty, calibration, validation and robustness methods.
* **Section 10** reports the St. Thomas results.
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

## The St. Thomas/St. John shelf

St. Thomas (18.34° N, 64.93° W) and St. John lie at the eastern end of the Puerto Rico–Virgin Islands platform, a broad shallow shelf shared with Puerto Rico and the British Virgin Islands. Unlike St. Croix, the two islands are not isolated: the shelf continues west to Puerto Rico and east into BVI waters. Landings, the SEDAR assessments, the NCRMP surveys and the Fishery Management Plan all report **St. Thomas and St. John together** as one district, so the case study models the St. Thomas/St. John (STT/STJ) district. "St. Thomas trap fishery" in this memorandum means the trap fishery of that district.

The model domain is bounded by 65.10–64.62° W and 18.15–18.45° N. It takes in:

* the north and south shelves of St. Thomas and St. John;
* the Hind Bank Marine Conservation District (MCD) and Grammanik Bank on the shelf edge south of St. Thomas;
* the Virgin Islands Coral Reef National Monument and the Virgin Islands National Park (St. John);
* the St. Thomas East End Reserves (STEER).

East of about 64.70° W the box includes some British Virgin Islands waters, which the depth-band areas below include.

**Benthic habitats** come from the NOAA NCCOS 2002 benthic habitat map of the U.S. Virgin Islands, acquired through its ArcGIS REST service and aggregated into model habitats (Section 8):

* coral reef (≈29 km²);
* colonized pavement and other colonized hard bottom (≈35 km²);
* seagrass (≈24 km²);
* macroalgae (≈64 km²);
* sand and mud (≈12 km²);
* mangrove (≈0.8 km²).

The NCCOS map covers the nearshore shelf only. The **deeper shelf** is derived from ETOPO 2022 bathymetry as the 30–100 m band (≈788 km², median depth 42 m), with light-limited production computed from satellite water clarity and surface irradiance (Section 4). The 0–30 m band covers ≈456 km², much more than the 165 km² the NCCOS map classifies, so mapped shallow habitat is a lower bound.

**The pelagic domain** is set to 1,500 km² (shelf plus buffer). This value is a placeholder carried over from the earlier configuration and should be replaced with a GIS measure of the fished pelagic zone.

## Ecosystem change since 1983

The St. Thomas/St. John reef ecosystem changed profoundly over the modelled period:

* **Coral cover** declined after white-band disease, the 2005 bleaching event, hurricanes and, since 2019, stony coral tissue loss disease (SCTLD, first detected in the USVI off St. Thomas in January 2019). NCRMP stratified cover fell from 7.0% (2017) to 6.2% (2019) and 4.8% (2021).
* **Hurricanes**: Irma and Maria (2017) were the strongest storms of the record, followed by Hugo (1989) and Marilyn (1995), whose eye crossed St. Thomas.
* **Sea-surface temperature** has risen by about 1–1.5 °C. Degree heating weeks reached record values in 2023–2024.
* **Lionfish** (*Pterois volitans/miles*) were first recorded in the U.S. Virgin Islands in 2008–2009 (Schofield 2010). NCRMP counts on St. Thomas/St. John peaked in 2017.
* **Pelagic *Sargassum*** inundations began in 2011 with the formation of the Great Atlantic *Sargassum* Belt (Gower et al. 2013; Wang et al. 2019).

These changes alter primary production, habitat quality and the survival of reef-associated fishes. They are represented as model forcing (Section 6).

## The trap fishery

The St. Thomas/St. John commercial fishery is small-scale and dominated by traps. In 2000–2019 fish and lobster traps took most of the reported landings (SEDAR80-WP-10). Diving and hook-and-line (bottom handline, rod and reel, and troll for pelagics) make up the rest. Spiny lobster is now the largest single landing (about 118,000 lb a year in 2022–2024), followed by the grouper complex, queen triggerfish, yellowtail snapper and jacks.

Traps are non-selective and catch, among others:

* spiny lobster;
* queen triggerfish;
* parrotfishes;
* surgeonfishes;
* grunts;
* snappers;
* groupers;
* angelfishes;
* hogfish;
* porgies;
* squirrelfishes and boxfishes (landed but outside the FMP).

Hurricanes repeatedly destroyed large numbers of traps. Even in ordinary years about 650 of roughly 6,500 St. Thomas/St. John traps (10%) are lost (Clark et al. 2012). Derelict traps continue to catch fish (Renchen et al. 2010; Arthur et al. 2014).

Management measures relevant to the trap fishery:

* complex-level ACLs under the St. Thomas and St. John FMP;
* prohibited stocks in federal waters: queen conch, Nassau grouper, goliath grouper and the large parrotfishes (Parrotfish 1: midnight, blue and rainbow parrotfish);
* minimum sizes (e.g., spiny lobster carapace length);
* the Hind Bank MCD (41 km², no take since 1999) and the seasonal Grammanik Bank closure;
* no-take areas within the VI Coral Reef National Monument and parts of STEER.

## Assessed stocks used as anchors

* **Caribbean spiny lobster** (*Panulirus argus*), St. Thomas/St. John: MSY proxy at SPR30% of 58.93 t (129,918 lb whole weight), SEDAR 91 STT/STJ SAR (2025) Table 8.4; current ACL 133,207 lb. This is the only equilibrium yield anchor in the calibration.
* **Queen triggerfish** (*Balistes vetula*), St. Thomas/St. John: OFL 283,918 lb (2024) and 193,378 lb (2025) from the STT/STJ QT SAR (SEFSC 2024) Table 10; ABC 97,809 lb; ACL 92,919 lb. The projected OFLs decline to 148,223 lb by 2027, so they are not an equilibrium yield and are used for comparison only. The SAR's standardized NCRMP index (2002–2019) enters the calibration as a trend.

NCRMP reef-fish surveys (2013–2021) anchor the biomass of 12 trap groups. Published ACLs for the other complexes are used only for comparison, because ACLs include management buffers.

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

* **FMP groups:** 19 FMP complexes or sub-complexes (St. Thomas/St. John FMP units plus landed non-FMP groups); queen conch and Parrotfish 1 are not harvested.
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

### Benthic rates used for St. Thomas/St. John

The values (Appendix C) are literature rates, each recorded with its source and uncertainty:

| Habitat | Rate and source |
|---|---|
| Coral reef | 1,500 t C km⁻² yr⁻¹. This is within the 986–4,108 t C km⁻² yr⁻¹ measured on St. Croix reefs by Adey & Steneck (1985), and bracketed by the Indian Ocean range of Nair & Pillai (1972). CV 0.5. |
| Colonized pavement | 181 mmol O₂ m⁻² d⁻¹, the lagoon-wide net production of turf- and macroalgae-dominated hard bottom (Naumann et al. 2013). |
| Seagrass | 4.2 g DW m⁻² d⁻¹, the annual mean *Thalassia testudinum* productivity in Bon Accord Lagoon, Tobago (Juman 2005a). That lagoon is nutrient-enriched, so the value is at the high end of the CARICOMP range (van Tussenbroek et al. 2014). Applying it to St. Thomas/St. John is an assumption; CV 0.5. |
| Macroalgae | 582 mmol O₂ m⁻² d⁻¹ (Wanders 1976, Curaçao). |
| Sand and mud | 7 mmol O₂ m⁻² d⁻¹ of microphytobenthic production (Naumann et al. 2013). |
| Mangrove | 400 mmol O₂ m⁻² d⁻¹ (Gattuso et al. 1998). Only the exported litter fraction enters the food web ($f$ = 0.2). |

These rates are the largest single source of uncertainty in absolute scale. They are sampled with CVs of 0.3–0.6, and their contribution to MMSY variance is reported by the value-of-information analysis (Section 9).

### Water-clarity index for light-limited habitats

Seagrass and macroalgal production is light-limited. Interannual changes in water clarity are represented with a bottom-light index derived from the ESA Ocean Colour Climate Change Initiative diffuse attenuation coefficient at 490 nm (Kd490, 1998–2024), as follows:

1. The PAR attenuation coefficient is Kd(PAR) = 0.0864 + 0.884 Kd490 (Morel et al. 2007).
2. Bottom light is exp(−Kd(PAR) z), at representative depths z = 4 m (seagrass) and 8 m (macroalgae). These depths are assumptions.
3. The index is expressed relative to its 1998–2024 mean, with an assumed elasticity of production to bottom light of 1 (light limitation; Duarte 1991).

Before 1998 the index is held at 1, with an uncertainty equal to its interannual standard deviation. Virgin Islands shelf waters are clear, so the index varies by only about ±2% between years. That small effect is itself informative: water-clarity variation is not a major driver of benthic production at the shelf scale.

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

Each group's diet is a vector of fractions over the eight pools (B_TL1–4, P_TL1–4). Its trophic level follows as TL$_i$ = 1 + Σ$_k$ D$_{ik}$ TL$_k$. For St. Thomas/St. John:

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

**Demand weights.** These follow the partition method recorded in each group's input row. Every St. Thomas group uses the `biomass` method, with demand weight $w_i$ = biomass density × P/B. This is the group's production density, as in an Ecopath mass balance:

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

and capacity scales as $N_i^{\nu_i}$. The case study carries these elasticities, all placeholders:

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
| angelfishes | 4.000 | 0.284 | 15.0 | 0.191 | 0.180 | 0.141 | 0.249 | 0.573 | 0.362 |
| goatfishes | 2.000 | 0.541 | 15.0 | 0.213 | 0.185 | 0.157 | 0.286 | 0.689 | 0.344 |
| groupers_shallow | 8.000 | 0.236 | 15.0 | 0.173 | 0.148 | 0.132 | 0.219 | 0.495 | 0.351 |
| grunts | 10.0 | 0.400 | 15.0 | 0.219 | 0.180 | 0.162 | 0.286 | 0.816 | 0.360 |
| jacks | 11.0 | 0.275 | 59.2 | 0.259 | 0.161 | 0.190 | 0.329 | 2.676 | 0.378 |
| parrotfish_1 | 3.000 | 0.339 | 15.0 | 0.179 | 0.146 | 0.140 | 0.228 | 0.515 | 0.346 |
| parrotfish_2 | 8.000 | 0.730 | 15.0 | 0.226 | 0.294 | 0.153 | 0.351 | 0.684 | 0.328 |
| pelagics | 2.000 | 0.438 | 111.7 | 0.309 | 0.224 | 0.213 | 0.432 | 1.242 | 0.290 |
| porgies | 4.000 | 0.334 | 15.0 | 0.202 | 0.185 | 0.145 | 0.268 | 0.627 | 0.356 |
| queen_triggerfish | 1.000 | 0.180 | 15.0 | 0.259 | 0.125 | 0.211 | 0.319 | 0.969 | 0.336 |
| snappers_deep | 6.000 | 0.374 | 39.1 | 0.268 | 0.194 | 0.195 | 0.365 | 1.393 | 0.342 |
| snappers_shallow | 7.000 | 0.206 | 15.0 | 0.176 | 0.156 | 0.135 | 0.223 | 0.506 | 0.355 |
| spiny_lobster | 1.000 | 0.340 | 8.900 | 0.356 | 0.049 | 0.327 | 0.385 | 3.171 | 0.339 |
| squirrelfishes | 4.000 | 0.973 | 15.0 | 0.273 | 0.316 | 0.171 | 0.437 | 0.971 | 0.319 |
| surgeonfishes | 4.000 | 0.780 | 15.0 | 0.215 | 0.279 | 0.119 | 0.299 | 0.817 | 0.355 |
| wrasses_hogfish | 3.000 | 0.284 | 15.0 | 0.196 | 0.178 | 0.143 | 0.256 | 0.605 | 0.356 |
| yellowtail_snapper | 1.000 | 0.268 | 47.0 | 0.254 | 0.155 | 0.190 | 0.320 | 1.159 | 0.348 |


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

St. Thomas/St. John derives the shares for reef and pavement from the NCRMP sample frame: the VI Coral Reef National Monument is entirely no-take, the St. Thomas East End Reserves no-take share is assumed to be 0.3, and the VI National Park is treated as open (reef 7.3%, pavement 4.3%). The deeper shelf uses the Hind Bank MCD (41 of 788 km², 5.2%) (Appendix C). When a stock cannot supply its landings, the shortfall is recorded. The largest annual shortfall enters the calibration as a catch-feasibility likelihood (Section 9).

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
| `erddap` | Gridded time series from any ERDDAP server (spatial mean and SD over the domain, aggregated to annual values). For St. Thomas/St. John: Coral Reef Watch CoralTemp monthly SST (1985–), AVHRR Pathfinder 5.3 SST (1983–84 fill), Coral Reef Watch degree heating weeks (annual maximum), and ESA OC-CCI v6 chlorophyll and Kd490 (1998–), all from the NOAA PIFSC OceanWatch server. |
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
| sst | erddap | TRUE | key=crw_sst_monthly;fill_key=pathfinder_sst_monthly;stride_space=2;stride_time=1;scale=1;offset=0 | Coral Reef Watch CoralTemp monthly SST 1985- (PIFSC OceanWatch ERDDAP); AVHRR Pathfinder 5.3 fills 1983-1984 |
| dhw | erddap | TRUE | key=crw_dhw_max_pifsc;stride_time=7;stride_space=3;scale=1;offset=0 | Coral Reef Watch Degree Heating Weeks annual maximum 1985- (PIFSC OceanWatch ERDDAP) |
| kd490 | erddap | TRUE | key=occci_kd490_monthly;years=1998:2024;stride_time=1;stride_space=1;scale=1;offset=0 | ESA OC-CCI v6 Kd490 water clarity 1998- (optional covariate) |
| chla | erddap | TRUE | key=occci_chla_monthly;years=1998:2024;bbox=-65.3;17.95;-64.4;18.65;stride_time=1;stride_space=1;scale=1;offset=0 | ESA OC-CCI v6 chlorophyll-a over shelf + buffer (optional covariate) |
| npp_pelagic_index | vgpm_ensemble | TRUE | bbox=-65.3;17.95;-64.4;18.65;years=1998:2024;habitat=pelagic | Pelagic NPP computed with VGPM + Eppley-VGPM from OC-CCI chl + CRW SST + SeaWiFS/MODIS PAR (PIFSC OceanWatch) |
| npp_pelagic_index_pfeg | npp_ensemble | TRUE | bbox=-65.3;17.95;-64.4;18.65;stride_space=2;habitat=pelagic;fallback_key=viirs_chla;keys=modis_vgpm_npp/viirs_snpp_npp/viirs_noaa20_npp | Alternative: pre-computed MODIS/VIIRS NPP ensemble (PFEG ERDDAP) |
| habitat_areas | nccos_habitat | TRUE | layer=6;group_field=DESCRIPTOR;class_map=nccos_class_map.csv | NCCOS USVI 2002 benthic habitat map (ArcGIS REST) |
| hurricanes | hurdat2 | TRUE | template=major_hurricane;template_other=major_hurricane_other_gears;radius_km=200;core_km=50;decay_km=60;intensity_cv=0.3 | NHC HURDAT2 Atlantic best tracks |
| sst_cmip6 | cmip6_delta | TRUE | obs_variable=sst;cmip_var=tos;type=additive;experiments=ssp245/ssp585;models=cesm2/access-esm1-5;baseline=2005:2014;scale=1 | CMIP6 SST projections (delta method) -> variables sst_ssp245 / sst_ssp585 (PIFSC OceanWatch) |
| npp_cmip6 | cmip6_delta | TRUE | obs_variable=npp_pelagic_index;cmip_var=intpp;type=ratio;experiments=ssp245/ssp585;models=cesm2/access-esm1-5;baseline=2005:2014;scale=1 | CMIP6 integrated NPP projections (delta method) -> npp_pelagic_index_ssp245 / _ssp585 |
| bottom_temp | copernicus | FALSE | dataset_id=cmems_mod_glo_phy_my_0.083deg_P1M-m;variable=bottomT;units=degC | GLORYS12 bottom temperature (needs copernicusmarine CLI + free account) |
| sst_mom6_hindcast | opendap | FALSE | url=REPLACE_WITH_CEFI_OPENDAP_URL;variable=tos;lon_name=lon;lat_name=lat;units=degC | MOM6-NWA12 (NOAA CEFI; PSL THREDDS rate-limited from the development container) |
| deep_shelf | deep_shelf_light | TRUE | depth_min=30;depth_max=100;npp_ref=793;z_ref=10;ik=4;area_cv=0.3;habitat=deep_hardbottom;stride=1;cell_arcsec=15;kd490_cv=0.25;par0_cv=0.1;ik_cv=0.4 | Deeper-shelf area from ETOPO 2022 bathymetry (PIFSC) and light-limited NPP from OC-CCI Kd490 + PAR (run after kd490 and npp_pelagic_index) |
| sargassum | sargassum_afai | TRUE | bbox=-65.5;17.85;-64.2;18.75;threshold=0.0005;stride_space=3 | Pelagic Sargassum index: fraction of AFAI-positive pixels (USF AFAI 7-day composites, NOAA AOML ERDDAP) 2016-; 2011-2015 relative magnitudes from Wang et al. 2019 (placeholder); 0 before 2011 |


![Figure (fig09). Environmental drivers acquired from public APIs, 1983–2024.](../../Projects/StThomas_Trap/output/figures/fig09_environment.png){width=100%}


![Figure (fig10). Hurricane intensity at St. Thomas (HURDAT2).](../../Projects/StThomas_Trap/output/figures/fig10_hurricanes.png){width=100%}


## Habitats

**Table. Habitat inputs (St. Thomas/St. John; areas merged from API acquisition).**

| Habitat | Type | Area (km²) | Area CV | NPP as entered | NPP (t C km⁻² yr⁻¹) | NPP CV | Food-web fraction | TTE | No-take share |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| coral_reef | benthic | 29.1 | 0.150 | 1500 t C km2 yr | 1,500 | 0.500 | 0.350 | 0.150 | 0.073 |
| colonized_pavement | benthic | 34.6 | 0.150 | 181 mmol O2 m2 d | 792.8 | 0.400 | 0.350 | 0.150 | 0.043 |
| seagrass | benthic | 24.3 | 0.150 | 4.2 g DW m2 d | 521.2 | 0.500 | 0.350 | 0.150 | 0.100 |
| macroalgae | benthic | 63.7 | 0.250 | 582 mmol O2 m2 d | 2,549 | 0.500 | 0.250 | 0.150 | 0.150 |
| sand | benthic | 12.4 | 0.254 | 7 mmol O2 m2 d | 30.7 | 0.600 | 0.500 | 0.150 | 0.200 |
| mangrove | benthic | 0.822 | 0.200 | 400 mmol O2 m2 d | 1,752 | 0.300 | 0.200 | 0.150 | 0.000 |
| deep_hardbottom | benthic | 788.0 | 0.300 | 260.4 t C km2 yr | 260.4 | 0.578 | 0.350 | 0.150 | 0.052 |
| pelagic | pelagic | 1,500 | 0.200 | 121.93 g C m2 yr | 121.9 | 0.183 | 0.400 | 0.150 | 0.000 |


Sources and status by habitat:

| Habitat | Status | Source |
| --- | --- | --- |
| coral_reef | area from NCCOS API; NPP published; closed_fraction derived: NCRMP STT/STJ frame (VI Coral Reef NM no-take, data; STEER no-take share 0.3 and VI National Park 0 = ASSUMPTION) | NPP: Caribbean reef net production 986-4108 t C (Adey & Steneck 1985, measured at St. Croix); 1200-3000 for Indian Ocean reefs (Nair & Pillai 1972) |
| colonized_pavement | area from NCCOS API; NPP published; closed_fraction derived: NCRMP STT/STJ frame (VI Coral Reef NM no-take, data; STEER no-take share 0.3 and VI National Park 0 = ASSUMPTION) | Turf/macroalgae-dominated hardbottom; lagoon-wide Pn 181 +/- 28 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| seagrass | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Thalassia production 4.2 g DW m-2 d-1, annual mean of 3.9-4.9 (Juman 2005a, Tobago; nutrient-enriched lagoon, so the high end of the CARICOMP range - ASSUMPTION that it applies to St. Thomas/St. John; CV 0.5); CARICOMP <200->2000 g DW m-2 yr-1 (van Tussenbroek et al. 2014); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| macroalgae | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Caribbean macroalgal beds Pn 582 mmol O2 m-2 d-1 (Wanders 1976 via Naumann et al. 2013); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| sand | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Microphytobenthos Pn 7 +/- 4 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| mangrove | area from NCCOS API; NPP published | Caribbean mangrove Pn 400 +/- 83 mmol O2 m-2 d-1 (Gattuso et al. 1998); food_web_fraction = litter export |
| deep_hardbottom | API: area from ETOPO 30-100 m; NPP light-limited from Kd490 + PAR; closed_fraction derived: Hind Bank Marine Conservation District (no-take since 1999, 41 km2; Nemeth 2005, Smith et al. 2010) / 30-100 m shelf area (assumes the MCD lies in that band). Grammanik Bank seasonal closure (Feb-Apr) not counted | Mesophotic hardbottom 30-100 m (incl. Hind Bank MCD and Grammanik Bank). NPP = colonized pavement NPP scaled by light at depth (Morel et al. 2007 KdPAR; tanh P-I curve) |
| pelagic | area PLACEHOLDER (shelf + 10 km buffer); NPP API: satellite NPP ensemble (MODIS VGPM + VIIRS SNPP/NOAA-20, PFEG ERDDAP) | Domain mean of the pre-computed satellite NPP ensemble (102 g C m-2 yr-1, CV 0.21); SEDAR103-DW-20 regional value 85 lies within the range; annual index from VGPM/Eppley-VGPM |


## Functional groups

**Table. FMP functional-group parameters (St. Thomas).**

| Group | Complex | Guild | Tier | Trap | Harvest | P/B | M | x | B_MSY/K | Partition (t km⁻²) | Partition CV | Init. depletion | Refuge | Open rec. | Nursery |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Spiny lobster | Invertivores | 1.000 | yes | yes | 1.000 | 0.340 | 0.356 | 0.339 | 3.270 | 0.500 | 0.500 | 0.000 |  | 0.000 |
| queen_conch | Queen conch | Herbivores | 2.000 |  | no | 0.600 | 0.400 | 0.281 | 0.415 | 3.000 | 1.000 | 0.400 | 0.000 |  | 0.000 |
| parrotfish_1 | Parrotfish 1 (blue midnight rainbow) | Herbivores | 3.000 | yes | no | 0.360 | 0.339 | 0.179 | 0.346 | 18.0 | 0.500 | 0.800 | 0.000 |  | 0.000 |
| parrotfish_2 | Parrotfish 2 | Herbivores | 2.000 | yes | yes | 0.926 | 0.730 | 0.226 | 0.328 | 7.620 | 0.500 | 0.600 | 0.000 |  | 0.000 |
| surgeonfishes | Surgeonfish | Herbivores | 3.000 | yes | yes | 0.790 | 0.780 | 0.215 | 0.355 | 2.940 | 0.500 | 0.700 | 0.000 |  | 0.000 |
| queen_triggerfish | Triggerfish (queen triggerfish) | Invertivores | 1.000 | yes | yes | 0.442 | 0.180 | 0.259 | 0.336 | 0.219 | 0.500 | 0.600 | 0.000 |  | 0.000 |
| grunts | Grunts | Invertivores | 3.000 | yes | yes | 0.677 | 0.400 | 0.219 | 0.360 | 6.400 | 0.500 | 0.600 | 0.000 |  | 0.000 |
| snappers_shallow | Snapper 3 (lane gray mutton schoolmaster) | Mesopredators | 3.000 | yes | yes | 0.378 | 0.206 | 0.176 | 0.355 | 6.040 | 0.500 | 0.500 | 0.000 |  | 0.000 |
| yellowtail_snapper | Snapper 4 (yellowtail) | Mesopredators | 2.000 |  | yes | 0.414 | 0.268 | 0.254 | 0.348 | 6.040 | 0.500 | 0.600 | 0.000 |  | 0.000 |
| snappers_deep | Snapper 1 & 2 (deepwater) | Piscivores | 3.000 |  | yes | 0.402 | 0.374 | 0.268 | 0.342 | 2.000 | 1.000 | 0.500 | 0.000 |  | 0.000 |
| groupers_shallow | Groupers (red hind coney graysby) | Piscivores | 2.000 | yes | yes | 0.314 | 0.236 | 0.173 | 0.351 | 2.080 | 0.500 | 0.400 | 0.000 |  | 0.000 |
| squirrelfishes | Squirrelfish | Invertivores | 3.000 | yes | yes | 1.030 | 0.973 | 0.273 | 0.319 | 0.666 | 0.500 | 0.700 | 0.000 |  | 0.000 |
| goatfishes | Goatfish | Invertivores | 3.000 | yes | yes | 0.699 | 0.541 | 0.213 | 0.344 | 0.528 | 0.500 | 0.700 | 0.000 |  | 0.000 |
| boxfishes | Boxfish | Invertivores | 3.000 | yes | yes | 0.800 | 0.800 | 0.219 | 0.348 | 0.708 | 0.500 | 0.700 | 0.000 |  | 0.000 |
| angelfishes | Angelfish | Invertivores | 3.000 | yes | yes | 0.411 | 0.284 | 0.191 | 0.362 | 3.540 | 0.500 | 0.700 | 0.000 |  | 0.000 |
| wrasses_hogfish | Wrasses (hogfish) | Invertivores | 3.000 | yes | yes | 0.515 | 0.284 | 0.196 | 0.356 | 0.048 | 1.000 | 0.500 | 0.000 |  | 0.000 |
| jacks | Jacks | Piscivores | 3.000 |  | yes | 0.481 | 0.275 | 0.259 | 0.378 | 7.890 | 0.500 | 0.600 | 0.000 |  | 0.000 |
| porgies | Porgies | Invertivores | 3.000 | yes | yes | 0.527 | 0.334 | 0.202 | 0.356 | 0.061 | 1.000 | 0.700 | 0.000 |  | 0.000 |
| pelagics | Pelagics (dolphinfish wahoo) | Pelagic piscivores | 3.000 |  | yes | 0.841 | 0.438 | 0.309 | 0.290 | 0.300 | 1.000 | 0.700 | 0.000 |  | 0.000 |


Biomass densities (partition values) and P/B ratios were derived from the Opitz (1996) Virgin Islands Ecopath model:

* **Biomass.** For FMP fishes, the species biomasses in Opitz Table 3.6 were summed into FMP complexes and multiplied by 0.239. That factor is the ratio the balanced 50-box model (Table 3.22) applied to the raw survey biomass.
* **P/B.** The geometric mean of the Opitz P/B and the FishBase M estimate. Its CV is the larger of 0.25 and half the absolute log ratio, so disagreement between sources widens the prior.
* **Groups with no direct data.** Queen conch, pelagics, deepwater snappers, wrasses and porgies have partition CV 1.0.

Natural mortality, x and B_MSY/K come from the life-history analysis (Section 7). Nursery and open-recruitment parameters are placeholders (Section 6). The source and status of every group are listed below.

| Group | Status | Source |
| --- | --- | --- |
| spiny_lobster | derived: Opitz (1996) balanced model; nursery_dependence PLACEHOLDER; open_recruitment PLACEHOLDER magnitude; x_msy/M derived (life-history) | Opitz 1996 Table 3.22 Lobsters (B 3.27 g/m2, P/B 1.0); SEDAR 57/91 M 0.34; SEDAR 91 St. Thomas/St. John L50 91-92 mm CL and STT/STJ TIP female length-weight (b 2.138); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); open recruitment 0.8 (larval supply largely from upstream; Kough, Paris & Butler 2013); x blends per-recruit h=0.99 (open) and h=0.75 (local); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| queen_conch | derived: SEDAR 14 life history and meat-weight conversion; no conch survey anchor for STT/STJ; Allee threshold and maturity length ASSUMPTION; nursery_dependence PLACEHOLDER; harvest prohibited in STT/STJ federal waters (NOAA Fisheries ACL monitoring page, St. Thomas and St. John FMP) | Per-recruit x and B_MSY/B0 from SEDAR 14 St. Croix growth (L_inf 241.7 mm, K 0.42; Berg 1976), meat weight log10(MW)=-1.510+2.804 log10(L), M 0.4 (adult M 0.52 at 4.25 yr, Appeldoorn 1988b), legal size 22.9 cm, maturity ~22 cm; landings x1.5 from 2004 (cleaned -> uncleaned meat, SEDAR 14); depensation threshold 0.2 K (mating ceases < ~50 adults/ha, Stoner & Ray-Culp 2000) |
| parrotfish_1 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 75.31 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.38, FishBase M_Then 0.34); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 3 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| parrotfish_2 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 31.93 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.05, FishBase M_Then 0.82); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 11 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| surgeonfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 12.30 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.71, FishBase M_Then 0.88); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 6 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| queen_triggerfish | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history); open_recruitment PLACEHOLDER magnitude | Opitz 1996 Table 3.6 (raw 0.92 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.60, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; M, growth, maturity from the St. Thomas and St. John QT SAR (SEFSC 2024; same values as St. Croix); open recruitment 0.5 (regional connectivity, Antoni 2017; SAR steepness 0.99) |
| grunts | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 26.80 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.46); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 10 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| snappers_shallow | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.32 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.22); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 14 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| yellowtail_snapper | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.33 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.27); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| snappers_deep | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Hook-and-line fishery; minor trap bycatch; P/B = geomean(Opitz 0.40, FishBase M_Then 0.40); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 9 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| groupers_shallow | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 8.72 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.46, FishBase M_Then 0.21); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 19 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| squirrelfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.79 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.90, FishBase M_Then 1.19); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| goatfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.21 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.49); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 3 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv |
| boxfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/bmsy_k ASSUMPTION (median of other groups); m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.6 (raw 2.97 g/m2) x 0.239 (Table 3.22 balance); x_msy: median per-recruit prior of other groups (no FishBase growth data) |
| angelfishes | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 14.85 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.70, FishBase M_Then 0.24); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| wrasses_hogfish | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.20 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 |
| jacks | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 33.05 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.23); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| porgies | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.26 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.35); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| pelagics | PLACEHOLDER; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Highly migratory; immigration term represents regional supply (Greater Caribbean model); P/B = geomean(Opitz 1.50, FishBase M_Then 0.47); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 |
| zooplankton | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_grazers | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_detritivores_filter | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| small_reef_fish | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| small_pelagics | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| other_reef_predators | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| sharks_apex | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| benthic_predatory_inverts | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |
| other_invertivore_fishes | ASSUMPTION (no matched Opitz group; wide prior); m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Pufferfishes, mojarras, small wrasses, flounders (non-FMP). B = 8 t/km2 and P/B = 1.2 are assumed values within the range of Opitz (1996) small invertivore fish groups; partition CV 0.5 |
| squids_pelagic_predators | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) |


**Table. Non-fishery competitor groups.**

| Group | Guild | P/B | Partition (t km⁻²) | Partition CV | Status |
| --- | --- | --- | --- | --- | --- |
| zooplankton | Non-fishery | 40.0 | 32.0 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| benthic_grazers | Non-fishery | 1.260 | 209.0 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| benthic_detritivores_filter | Non-fishery | 1.740 | 1,160 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| small_reef_fish | Non-fishery | 2.020 | 12.0 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| small_pelagics | Non-fishery | 3.200 | 14.6 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| other_reef_predators | Non-fishery | 0.380 | 2.520 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| sharks_apex | Non-fishery | 0.298 | 0.714 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| benthic_predatory_inverts | Non-fishery | 1.390 | 62.4 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| other_invertivore_fishes | Non-fishery | 1.200 | 8.000 | 0.500 | ASSUMPTION (no matched Opitz group; wide prior); m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |
| squids_pelagic_predators | Non-fishery | 1.300 | 1.500 | 0.500 | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) |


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
| chla | 1998–2024 | 0.186 | 0.154 | 0.242 | mg m-3 | API |
| coral_cover | 1983–2024 | 0.111 | 0.045 | 0.220 | proportion | PLACEHOLDER; approximate; published (NCRMP); ASSUMPTION (extrapolation) |
| dhw | 1985–2024 | 2.320 | 0.000 | 20.4 | degC-weeks | API |
| kd490 | 1998–2024 | 0.045 | 0.041 | 0.050 | m-1 | API |
| light_macroalgae | 1983–2024 | 1.000 | 0.960 | 1.023 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION; derived |
| light_seagrass | 1983–2024 | 1.000 | 0.980 | 1.012 | relative bottom light (1998-2024 mean = 1) | ASSUMPTION; derived |
| lionfish | 1983–2024 | 0.342 | 0.000 | 1.562 | relative invasion stage (0 = absent, 1 = established) | PLACEHOLDER (timeline from first USVI records 2008-2009; Schofield 2010); published (NCRMP); derived (interpolation); ASSUMPTION |
| none | 1983–2024 | 1.000 | 1.000 | 1.000 | index | constant |
| npp_pelagic_index | 1998–2024 | 1.000 | 0.847 | 1.254 | relative | API (computed) |
| npp_pelagic_index_abs | 1998–2024 | 254.2 | 213.9 | 321.1 | g C m-2 yr-1 | API (computed) |
| npp_pelagic_index_pfeg | 2003–2024 | 1.000 | 0.850 | 1.173 | relative | API |
| npp_pelagic_index_pfeg_abs | 2003–2024 | 121.9 | 103.7 | 143.0 | g C m-2 yr-1 | API |
| npp_pelagic_index_ssp245 | 1998–2045 | 0.995 | 0.847 | 1.254 |  | API; API (CMIP6) |
| npp_pelagic_index_ssp585 | 1998–2045 | 1.009 | 0.847 | 1.254 |  | API; API (CMIP6) |
| sargassum | 1983–2024 | 0.274 | 0.000 | 1.445 | relative (fraction of AFAI-positive pixels / product-period mean) | literature: no basin-scale blooms before 2011; PLACEHOLDER; API |
| sst | 1983–2024 | 27.5 | 26.6 | 28.7 | degC | API |
| sst_ssp245 | 1983–2045 | 27.8 | 26.6 | 28.7 |  | API; API (CMIP6) |
| sst_ssp585 | 1983–2045 | 27.8 | 26.6 | 28.7 |  | API; API (CMIP6) |


**Table. Environmental responses.**

| Group | Variable | Type | Target | Sensitivity | Sens. CV | T_opt | T width | Status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| angelfishes | sst | thermal_performance | production |  | 0.000 | 27.0 | 2.040 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| boxfishes | sst | thermal_performance | production |  | 0.000 | 25.7 | 2.530 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| goatfishes | sst | thermal_performance | production |  | 0.000 | 26.6 | 2.370 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| groupers_shallow | sst | thermal_performance | production |  | 0.000 | 27.0 | 1.760 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| grunts | sst | thermal_performance | production |  | 0.000 | 26.9 | 1.550 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| jacks | sst | thermal_performance | production |  | 0.000 | 26.8 | 2.440 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| parrotfish_1 | sst | thermal_performance | production |  | 0.000 | 27.3 | 2.200 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| parrotfish_2 | sst | thermal_performance | production |  | 0.000 | 27.4 | 1.030 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| pelagics | sst | thermal_performance | production |  | 0.000 | 26.1 | 5.100 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| porgies | sst | thermal_performance | production |  | 0.000 | 26.4 | 2.470 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| queen_triggerfish | sst | thermal_performance | production |  | 0.000 | 25.9 | 2.750 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| snappers_shallow | sst | thermal_performance | production |  | 0.000 | 25.9 | 2.720 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| squirrelfishes | sst | thermal_performance | production |  | 0.000 | 27.3 | 2.110 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| surgeonfishes | sst | thermal_performance | production |  | 0.000 | 27.2 | 1.960 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| wrasses_hogfish | sst | thermal_performance | production |  | 0.000 | 26.8 | 2.160 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| yellowtail_snapper | sst | thermal_performance | production |  | 0.000 | 25.9 | 3.100 | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| spiny_lobster | sst | thermal_performance | production |  | 0.000 | 26.7 | 2.150 | derived: SeaLifeBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |
| queen_conch | sst | thermal_performance | production |  | 0.000 | 27.0 | 1.350 | derived: SeaLifeBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst |


## Fishery data

**Landings and effort** by year, gear and complex for 1983–2024 come from published sources:

* spiny lobster landings by gear, 1975–2023 (SEDAR91-DW-08);
* queen triggerfish landings and trips by gear, and all-species landings and trips by gear, 2000–2019 (SEDAR80-WP-10 Tables 3–5, Martinez-Rivera et al. 2022);
* landings by FMP unit, 2012–2024 (NOAA ACL monitoring under the historical Reef Fish FMP and the St. Thomas and St. John FMP);
* all-species totals for 1983–1999, scaled from the STT/STJ reported totals in SEDAR80-RD17 by the 2000–2002 ratio to SEDAR80-WP-10.

The gear classes are those of the USVI logbooks: trap, dive, hook and line, other. Three steps are assumptions, flagged row by row in `data_status`:

* unit composition before 2012 is set to the 2012–2016 shares;
* the gear split of reef-fish units other than lobster and queen triggerfish uses expert shares carried over from the St. Croix configuration;
* boxfishes, goatfishes and squirrelfishes (outside the STT/STJ FMP) are held at their 2016–2019 mean after 2019;
* effort outside 2000–2019 is derived from landings per trip.

Queen conch has no landings: harvest is prohibited in STT/STJ federal waters.

The reporting expansion factor is 1.49 ± 32%, the mean of the STT/STJ factors for 1983–2002 (SEDAR80-RD17). Species-level confidential landings (SEFSC Caribbean Commercial Landings) would replace the composition assumption (Section 13; Appendix F).

**Table. Mean annual landings 2022–2024 by group and gear (lb; sources and assumptions in data_status).**

| group | gear | landings_lb |
| --- | --- | --- |
| angelfishes | dive | 933.0 |
| angelfishes | trap | 8,239 |
| boxfishes | trap | 7,446 |
| groupers_shallow | dive | 7,068 |
| groupers_shallow | hook_line | 10,114 |
| groupers_shallow | trap | 16,331 |
| grunts | dive | 876.0 |
| grunts | hook_line | 1,784 |
| grunts | trap | 6,192 |
| jacks | dive | 1,486 |
| jacks | hook_line | 10,275 |
| jacks | trap | 2,885 |
| parrotfish_2 | dive | 3,087 |
| parrotfish_2 | trap | 3,825 |
| pelagics | hook_line | 6,786 |
| porgies | hook_line | 1,094 |
| porgies | trap | 2,544 |
| queen_triggerfish | dive | 32.0 |
| queen_triggerfish | hook_line | 328.0 |
| queen_triggerfish | trap | 29,746 |
| snappers_deep | hook_line | 3,610 |
| snappers_shallow | dive | 711.0 |
| snappers_shallow | hook_line | 1,450 |
| snappers_shallow | trap | 1,431 |
| spiny_lobster | dive | 4,443 |
| spiny_lobster | other | 1,118 |
| spiny_lobster | trap | 112,874 |
| squirrelfishes | hook_line | 1,962 |
| squirrelfishes | trap | 4,564 |
| surgeonfishes | dive | 1,896 |
| surgeonfishes | trap | 2,908 |
| wrasses_hogfish | dive | 2,428 |
| wrasses_hogfish | trap | 1,055 |
| yellowtail_snapper | dive | 995.0 |
| yellowtail_snapper | hook_line | 14,223 |
| yellowtail_snapper | trap | 3,946 |


**Abundance indices.** NCRMP stratified biomass for 12 reef-fish groups (2015, 2017, 2019) anchors the energy partition of each surveyed group (role = anchor). The 2021 survey is held out for validation. The standardized queen triggerfish visual survey (SEDAR80-WP-08, 2001–2019) and the NCRMP 2015–2019 anomalies condition the annual recruitment deviations (role = trend or anchor). Two fishery-dependent series are held out: queen triggerfish nominal CPUE and lobster nominal CPUE.

**Table. Abundance indices (role: anchor = calibrates the energy partition; validate = held out).**

| index | group | role | data_status | year |
| --- | --- | --- | --- | --- |
| RVC_QT_standardized | queen_triggerfish | trend | published | 2002–2019 |
| CPUE_QT_nominal | queen_triggerfish | validate | published (nominal, unstandardized) | 2000–2019 |
| CPUE_lobster_nominal | spiny_lobster | validate | published (nominal, unstandardized) | 1990–2023 |
| NCRMP_abs_angelfishes | angelfishes | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_boxfishes | boxfishes | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_goatfishes | goatfishes | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_groupers_shallow | groupers_shallow | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_grunts | grunts | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_porgies | porgies | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_snappers_shallow | snappers_shallow | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_squirrelfishes | squirrelfishes | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_surgeonfishes | surgeonfishes | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | anchor | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2013–2019 |
| NCRMP_abs_angelfishes | angelfishes | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_boxfishes | boxfishes | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_goatfishes | goatfishes | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_groupers_shallow | groupers_shallow | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_grunts | grunts | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_porgies | porgies | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_snappers_shallow | snappers_shallow | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_squirrelfishes | squirrelfishes | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_surgeonfishes | surgeonfishes | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | validate | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass | 2021–2021 |


**Management benchmarks.**

**Table. Management benchmarks.**

| group | metric | value_lb | basis | use_in_sir | sir_cv | year | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | MSY_proxy | 129,918 | model | TRUE | 0.250 | 2,023 | published | SEDAR 91 St. Thomas/St. John SAR (2025) Table 8.4: base-model MSY proxy (SPR30%) 58.93 t, SD 5.68 t; lb whole weight |
| spiny_lobster | ACL | 133,207 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| queen_triggerfish | OFL | 283,918 | model | FALSE |  | 2,024 | published | STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model (M x1.0, initial catch x1.0) |
| queen_triggerfish | OFL | 193,378 | model | FALSE |  | 2,025 | published | STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model |
| queen_triggerfish | ABC | 97,809 | model | FALSE |  | 2,025 | published | CFMC SSC April 2024 meeting summary (SEDAR 80, Tier 3b) |
| queen_triggerfish | ACL | 92,919 | model | FALSE |  | 2,026 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP; Framework Action 3 final rule (2026) |
| parrotfish_2 | ACL | 60,026 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| surgeonfishes | ACL | 22,630 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| grunts | ACL | 32,900 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Grunts 1 + Grunts 2) |
| groupers_shallow | ACL | 67,674 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Grouper 3 + 4 + 5) |
| snappers_shallow | ACL | 30,784 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 3) |
| yellowtail_snapper | ACL | 88,952 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 4) |
| snappers_deep | ACL | 20,658 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 1 + Snapper 2) |
| angelfishes | ACL | 18,297 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| jacks | ACL | 44,665 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (blue runner) |
| porgies | ACL | 29,039 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| wrasses_hogfish | ACL | 2,951 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (hogfish) |
| pelagics | ACL | 16,657 | model | FALSE |  | 2,024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (dolphin + wahoo) |


## Disturbances and scenarios

**Table. Hurricanes affecting St. Thomas (NHC HURDAT2, 1983–2024).**

| year | event | intensity | intensity_cv | notes |
| --- | --- | --- | --- | --- |
| 1,996 | Hurricane Bertha (AL021996) | 0.398 | 0.300 | closest approach 34 km; max wind 75 kt |
| 2,001 | Hurricane Dean (AL052001) | 0.072 | 0.300 | closest approach 74 km; max wind 45 kt |
| 2,019 | Hurricane Dorian (AL052019) | 0.350 | 0.300 | closest approach 28 km; max wind 70 kt |
| 2,024 | Hurricane Ernesto (AL052024) | 0.204 | 0.300 | closest approach 12 km; max wind 55 kt |
| 1,998 | Hurricane Georges (AL071998) | 0.480 | 0.300 | closest approach 58 km; max wind 90 kt |
| 2,000 | Hurricane Debby (AL072000) | 0.284 | 0.300 | closest approach 53 km; max wind 65 kt |
| 2,010 | Hurricane Earl (AL072010) | 0.318 | 0.300 | closest approach 104 km; max wind 115 kt |
| 2,014 | Hurricane Gonzalo (AL082014) | 0.151 | 0.300 | closest approach 127 km; max wind 90 kt |
| 2,011 | Hurricane Irene (AL092011) | 0.252 | 0.300 | closest approach 47 km; max wind 60 kt |
| 1,989 | Hurricane Hugo (AL111989) | 0.629 | 0.300 | closest approach 67 km; max wind 120 kt |
| 2,004 | Hurricane Jeanne (AL112004) | 0.116 | 0.300 | closest approach 97 km; max wind 60 kt |
| 2,017 | Hurricane Irma (AL112017) | 1.000 | 0.300 | closest approach 37 km; max wind 155 kt |
| 2,019 | Hurricane Karen (AL122019) | 0.058 | 0.300 | closest approach 42 km; max wind 40 kt |
| 1,995 | Hurricane Luis (AL131995) | 0.184 | 0.300 | closest approach 141 km; max wind 120 kt |
| 1,999 | Hurricane Jose (AL141999) | 0.252 | 0.300 | closest approach 23 km; max wind 60 kt |
| 1,995 | Hurricane Marilyn (AL151995) | 0.592 | 0.300 | closest approach 42 km; max wind 95 kt |
| 2,008 | Hurricane Omar (AL152008) | 0.331 | 0.300 | closest approach 102 km; max wind 115 kt |
| 2,017 | Hurricane Maria (AL152017) | 0.588 | 0.300 | closest approach 82 km; max wind 140 kt |
| 1,999 | Hurricane Lenny (AL161999) | 0.424 | 0.300 | closest approach 100 km; max wind 135 kt |
| 1,984 | Hurricane Klaus (AL181984) | 0.155 | 0.300 | closest approach 42 km; max wind 50 kt |
| 1,996 | Hurricane Bertha (AL021996) (other gears) | 0.398 | 0.300 | closest approach 34 km; max wind 75 kt |
| 2,001 | Hurricane Dean (AL052001) (other gears) | 0.072 | 0.300 | closest approach 74 km; max wind 45 kt |
| 2,019 | Hurricane Dorian (AL052019) (other gears) | 0.350 | 0.300 | closest approach 28 km; max wind 70 kt |
| 2,024 | Hurricane Ernesto (AL052024) (other gears) | 0.204 | 0.300 | closest approach 12 km; max wind 55 kt |
| 1,998 | Hurricane Georges (AL071998) (other gears) | 0.480 | 0.300 | closest approach 58 km; max wind 90 kt |
| 2,000 | Hurricane Debby (AL072000) (other gears) | 0.284 | 0.300 | closest approach 53 km; max wind 65 kt |
| 2,010 | Hurricane Earl (AL072010) (other gears) | 0.318 | 0.300 | closest approach 104 km; max wind 115 kt |
| 2,014 | Hurricane Gonzalo (AL082014) (other gears) | 0.151 | 0.300 | closest approach 127 km; max wind 90 kt |
| 2,011 | Hurricane Irene (AL092011) (other gears) | 0.252 | 0.300 | closest approach 47 km; max wind 60 kt |
| 1,989 | Hurricane Hugo (AL111989) (other gears) | 0.629 | 0.300 | closest approach 67 km; max wind 120 kt |
| 2,004 | Hurricane Jeanne (AL112004) (other gears) | 0.116 | 0.300 | closest approach 97 km; max wind 60 kt |
| 2,017 | Hurricane Irma (AL112017) (other gears) | 1.000 | 0.300 | closest approach 37 km; max wind 155 kt |
| 2,019 | Hurricane Karen (AL122019) (other gears) | 0.058 | 0.300 | closest approach 42 km; max wind 40 kt |
| 1,995 | Hurricane Luis (AL131995) (other gears) | 0.184 | 0.300 | closest approach 141 km; max wind 120 kt |
| 1,999 | Hurricane Jose (AL141999) (other gears) | 0.252 | 0.300 | closest approach 23 km; max wind 60 kt |
| 1,995 | Hurricane Marilyn (AL151995) (other gears) | 0.592 | 0.300 | closest approach 42 km; max wind 95 kt |
| 2,008 | Hurricane Omar (AL152008) (other gears) | 0.331 | 0.300 | closest approach 102 km; max wind 115 kt |
| 2,017 | Hurricane Maria (AL152017) (other gears) | 0.588 | 0.300 | closest approach 82 km; max wind 140 kt |
| 1,999 | Hurricane Lenny (AL161999) (other gears) | 0.424 | 0.300 | closest approach 100 km; max wind 135 kt |
| 1,984 | Hurricane Klaus (AL181984) (other gears) | 0.155 | 0.300 | closest approach 42 km; max wind 50 kt |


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
| Trap_reduction_minus25 | effort_mult | trap | 2,025 | 2,045 | 0.750 | Trap reduction program (hypothetical; 25% fewer trap trips) |
| Coral_disease_SCTLD | coral_disease | coral_reef | 2,025 | 2,032 | 0.080 | Continued SCTLD-driven coral loss (PLACEHOLDER rate) |
| Combined_stress | cov_from | sst=sst_ssp585 | 2,025 | 2,045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2,025 | 2,045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_set | dhw | 2,030 | 2,030 | 12.0 | Bleaching year (PLACEHOLDER magnitude) |
| Combined_stress | disturbance | major_hurricane | 2,033 | 2,033 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | disturbance | major_hurricane_other_gears | 2,033 | 2,033 | 1.000 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | effort_mult | trap | 2,025 | 2,045 | 1.300 | Trap effort x1.3 (hypothetical) |
| MPA_expansion | closed_fraction | coral_reef | 2,026 | 2,045 | 0.400 | No-take reef area raised to 40% (from 7.3%) |
| MPA_expansion | closed_fraction | colonized_pavement | 2,026 | 2,045 | 0.300 | No-take pavement raised to 30% (from 4.3%) |
| Open_access_effort | effort_response | all | 2,025 | 2,045 | 0.500 | Effort follows catch rate (elasticity 0.5; Smith 1969 open-access dynamics) |
| Parrotfish_harvest_plus50 | effort_mult | dive | 2,025 | 2,045 | 1.500 | Dive effort (main parrotfish gear) +50%: tests herbivory-coral feedback |
| Seagrass_loss_Halophila | area_trend | seagrass | 2,025 | 2,045 | -0.020 | Native seagrass loss 2%/yr (invasive Halophila stipulacea displacement; PLACEHOLDER rate) |


## Settings

**Table. Model settings (St. Thomas).**

| key | value | notes |
| --- | --- | --- |
| project_name | St. Thomas trap fishery case study | Shown in outputs |
| hist_start | 1983 | First historical year: SEDAR80-RD17 reported totals for St. Thomas/St. John from 1974; WP-10 logbook series 2000-2019; public satellite SST from 1981 (Pathfinder) / 1985 (CRW) |
| hist_end | 2024 | Last historical year; reference points use the final ref_years |
| proj_end | 2045 | Final projection year (effort-driven) |
| ref_years | 3 | Years averaged for reference points (2022-2024) |
| substeps | 12 | Monthly Euler steps for biomass dynamics |
| c_to_ww | 9 | g wet weight per g C (Pauly & Christensen 1995) |
| c_to_ww_cv | 0.1 | ASSUMPTION: 10% uncertainty on the C:WW conversion |
| n_draws | 6000 | Monte Carlo draws per sampling round (prior + adaptive rounds) |
| seed | 103 | Random seed (SEDAR 103) |
| diet_concentration | 40 | Dirichlet concentration for diet uncertainty |
| catch_expansion | 1.49 | Mean St. Thomas/St. John expansion factor EF1 1983-2002 = 1.49 (SEDAR80-RD17 Table 21; EF1 understates non-reporting) |
| catch_expansion_cv | 0.32 | CV of annual EF1 1983-2002, St. Thomas/St. John (SEDAR80-RD17) |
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
| domain_lon_min | -65.10 | St. Thomas/St. John shelf bounding box (west; excludes the Puerto Rico shelf) |
| domain_lon_max | -64.62 | St. Thomas/St. John shelf bounding box (east; St. John east end) |
| domain_lat_min | 18.15 | St. Thomas/St. John shelf bounding box (south; includes Hind Bank MCD and Grammanik Bank) |
| domain_lat_max | 18.45 | St. Thomas/St. John shelf bounding box (north) |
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
| sir_feasibility_groups | trap | Calibration covers the trap fishery (trap-relevant groups and assessed stocks). Queen conch is not in the St. Thomas/St. John FMP (federal harvest closed) and has no published landings series for the district |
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
| eu_safe | 0.6 | safe energy-utilization threshold |
| eu_caution | 0.9 | caution energy-utilization threshold |
| use_acquired_disturbances | TRUE | controls merging acquired disturbances |
| process_allee | FALSE | Optional process (off): depensation below a critical biomass (queen conch). Threshold has no local estimate; see R/processes.R |
| process_open_recruitment | FALSE | Optional process (off): recruitment imported from outside St. Thomas/St. John (lobster, queen triggerfish). Share cannot be measured locally |
| process_nursery | FALSE | Optional process (off): capacity tied to nursery-habitat area x quality. Dependence strengths are expert values |
| process_habitat_refuge | FALSE | Optional process (off): capacity tied to coral cover. Exponents are expert values; reference cover unsourced |
| process_coral_dynamics | FALSE | Optional process (off): coral cover growth, bleaching and disease. Growth and bleaching mortality are expert values |
| process_herbivory_feedback | FALSE | Optional process (off): coral growth scaled by herbivore grazing (needs process_coral_dynamics). Placeholder elasticity |
| process_ghost_fishing | FALSE | Optional process (off): mortality from lost traps. Lost-trap catch rate and decay are placeholders |
| process_disturbances | FALSE | Optional process (off): hurricane losses to production, habitat and effort. Event timing is documented (HURDAT2) but loss magnitudes are placeholders |
| process_immigration | FALSE | Optional process (off): fixed biomass immigration (pelagics 25 t/yr). No source |
| process_error | FALSE | Optional process (off): extra white-noise process error (process_sd). AR(1) recruitment deviations (Thorson et al. 2014) carry inter-annual variability |
| process_placeholder_env | FALSE | Optional process (off): environmental responses with placeholder magnitudes (lionfish, Sargassum, pelagic NPP index) |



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

1. **Assessment benchmarks.** The model's 2022–2024 MMSY for spiny lobster is compared with the stock's equilibrium MSY proxy under lognormal error with CV 0.25: 129,918 lb whole weight (58.93 t at SPR30%), SEDAR 91 STT/STJ SAR (2025) Table 8.4. The STT/STJ queen triggerfish assessment gives projected OFLs that decline from 283,918 lb (2024) to 148,223 lb (2027); they are not at equilibrium and are used for comparison only.

   Equilibrium proxies replace the OFLs used in earlier versions. An OFL is the catch at F_MSY given *current* biomass, so it equals MSY only near B_MSY. OFLs are kept for comparison only (Appendix B).
2. **Catch feasibility.** This is stock-reduction-analysis logic (Kimura & Tagart 1982; Walters et al. 2006; Martell & Froese 2013). For each focus group, the largest annual shortfall between expanded landings and the catch the simulated stock could supply is penalized as 0.5·(log(1 − shortfall)/0.25)². This bounds productivity from below: a draw whose stock collapses under the observed landings is implausible.
3. **Indices.** These are fitted with the observation model $I_t = q\,(1+c)^{t-t_0}\,B_t^{\beta}$:
   * catchability creep $c$ is 2% per year for fishery-dependent CPUE (Palomares & Pauly 2019);
   * $\beta$ allows hyperstability (Harley et al. 2001);
   * $q$ is profiled analytically for relative indices;
   * absolute survey indices (density × area) use a lognormal detectability prior on $q$.

   In the St. Thomas configuration the fishery-dependent CPUE series (QT 2000–2019, lobster 1990–2023) are held out for validation. The standardized QT NCRMP index (STT/STJ QT SAR Table 4) is used as a trend to condition recruitment deviations.

### Survey-anchored partitioning

The St. Thomas run uses 12 NCRMP absolute biomass series (2013, 2015, 2017, 2019; 2021 held out). Weighting the joint prior by all of them at once is degenerate: the effective sample size is 1–2, because almost no prior draw matches 12 independent surveys at the same time. CaribTTM therefore treats absolute surveys as **anchors** for the energy partition of the surveyed groups, not as likelihood terms.

For each draw and each anchored group:

1. **Draw the survey's detectability and sampling error.** Detectability is $q \sim \text{lognormal}(q_{prior}, 0.5)$, where $q_{prior}$ is the group's habitat-use share on the hard-bottom survey frame. Survey error is drawn from the index's CV.
2. **Compute the biomass target.** The target is $B^* = \text{geomean}(I)/q$.
3. **Solve for the partition value.** The group's log partition value is solved so that the model's mean biomass over the survey years equals $B^*$. Each iteration takes a secant step, safeguarded by a bracket that narrows every iteration, with bisection whenever a step leaves the bracket. Steps are capped at ×10, and the solver runs up to 12 iterations. The bracket is needed because survey-year biomass responds very non-linearly to the partition near the collapse threshold set by the observed landings. A plain fixed-point update oscillated between a collapsed stock and an overshoot. The best iterate is kept, with its own misfit.

Every draw therefore carries survey uncertainty, both sampling error and detectability, into the group's productivity. The anchored groups' partition values are not adapted. The remaining likelihood (the MSY proxies and catch feasibility) then weights the draws as usual.

Some draws cannot reach the survey target at all: under the observed landings, the stock is already collapsed by the survey years whatever its partition. For these, the residual misfit $r$ is penalized as survey misfit, $0.5\,(r/0.1)^2$ (`settings$anchor_misfit_sd`). Without this penalty, about 5% of retained draws were collapsed stocks that still supplied every year's landings, and those draws produced spurious collapses in the management strategy evaluation.

Calibration covers the trap fishery: the trap-relevant groups and the assessed stocks. Queen conch is not harvested in STT/STJ federal waters and has no district survey, so it stays in the food web as an uncalibrated group.

### Recruitment variability conditioned on survey trends

The biomass-dynamic core damps inter-annual change. Environmental effects act on carrying capacity, and biomass relaxes toward it at the population growth rate (about 4xM). Recruitment variability is therefore added explicitly. Annual log recruitment deviations follow an AR(1) process: SD 0.6, autocorrelation 0.4 (Thorson et al. 2014). Each year's deviation scales the recruitment that replaces natural deaths, so biomass is multiplied by $1 + \min(1, M_i)\,(e^{d_{i,t}-\sigma^2/2}-1)$, and short-lived groups fluctuate more.

In every draw, the deviations of each surveyed group are conditioned on its survey trends:

* the NCRMP 2013–2019 anomalies;
* for queen triggerfish, also the standardized NCRMP index of 2002–2019 (STT/STJ QT SAR Table 4).

The log residuals relative to the deterministic path are linearized in the deviations through numerically computed impulse responses. The survey level is removed by within-series contrasts. Observation error is the survey CV plus an availability SD of 0.2. The deviations are sampled from their Gaussian conditional distribution, and the marginal likelihood enters the importance weights. The 2021 NCRMP survey and the two fishery-dependent CPUE series remain held out to test whether the conditioned dynamics predict data they have not seen.

### Adaptive importance sampling

Plain sampling-importance-resampling (SIR) from wide priors fails when many groups must be feasible at once. A draw must satisfy every focus group simultaneously, so the joint acceptance probability is the product of the per-group probabilities. CaribTTM therefore uses **adaptive factorized importance sampling**:

1. The first round samples the prior.
2. After each round, every group whose own likelihood components conflict with its prior gets a new lognormal proposal for its partition value. The new proposal is fitted to that group's importance-weighted posterior, with the variance inflated by 1.5.
3. Each group's adaptation uses its own **marginal** prior-to-proposal ratio, so noise from other groups' corrections does not enter.
4. The final weights use the joint likelihood and the exact deterministic-mixture correction for all proposals used (Owen & Zhou 2000). The posterior is therefore the same as plain SIR; only the efficiency differs.

The number of rounds and draws per round for the St. Thomas main run is given in the results chapter.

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
* **Structural ensemble.** Nine variants of the model structure, each calibrated separately, with group MMSY pooled at equal weight:
  - `base`;
  - `gulland_PB`: the original x = 0.5 on P/B with Schaefer dynamics;
  - `schaefer_shape`;
  - `x_msy_low` (−25%);
  - `tte_0.10` and `tte_0.20`;
  - `no_thermal`;
  - `fwf_low` and `fwf_high`.

  The optional processes that are off in the baseline run as nine further variants that are reported but not pooled: `with_allee`, `with_open_recruitment`, `with_nursery`, `with_habitat_refuge`, `with_ghost_fishing`, `with_disturbances`, `with_immigration`, `with_placeholder_env` and `all_optional`.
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


# Results: St. Thomas trap fishery

All values are in lb yr⁻¹ unless stated, for the Baseline scenario and the 2022–2024 reference years. Landings are expanded by 1.49 (St. Thomas/St. John). The run uses the `data_assumed/` input set with every optional process switched off. Absolute values for surveyed groups depend on the survey detectability prior; those for unsurveyed groups depend on the energy-budget priors (Section 13; Appendix F).


## Summary of results

**Data.** This run uses public St. Thomas/St. John data:

* landings by gear: lobster from SEDAR91-DW-08 (1975–2023), queen triggerfish from SEDAR80-WP-10 (2000–2019), and NOAA ACL monitoring for every FMP unit (2012–2024);
* the RD17 expansion factor for St. Thomas/St. John (1.49 ± 32%);
* NCRMP stratified biomass for 12 reef-fish groups (2013–2019 anchor the energy partition; 2021 is held out);
* the queen triggerfish standardized visual survey (2002–2019) as a trend index;
* the equilibrium MSY proxy for spiny lobster from SEDAR 91 (129,918 lb).

The 2024 queen triggerfish assessment reports OFLs (283,918 lb in 2024; 193,378 lb in 2025) but no equilibrium MSY, because the stock is not at equilibrium. Lobster is therefore the only MSY anchor, and queen triggerfish is calibrated by its survey and its landings.

**Calibration.**

* The run used 18,000 prior draws in three adaptive rounds of 6,000 and took 163 minutes on four cores.
* The joint importance ESS rose from 11 after the first round to 20 after the second.
* The final weights have a very heavy tail (Pareto k̂ = 7.0), so they are truncated (Ionides 2008). This gives ESS 89 and 158 unique draws among 2,000 resamples, with a largest weight of 1.5%.
* The medians are usable. The tails of the posterior rest on few draws, and a longer run or narrower priors would sharpen them.

**Assessed stocks.**

* **Spiny lobster:** median MMSY 148,810 lb (90% interval 94,812–211,048), 1.15× the MSY proxy and 1.12× the 2024 ACL (133,207 lb). Expanded catch is 120,936 lb, 81% of the median MMSY. B/B_MSY is 2.14, and P(overfishing) is 0.31.
* **Queen triggerfish:** median MMSY 208,644 lb (103,950–441,685), between the 2025 OFL (193,378 lb) and the 2024 OFL (283,918 lb). Expanded catch is 31,119 lb, B/B_MSY 2.84, P(overfishing) < 0.001.

**Trap finfish groups.** Every calibrated finfish group is lightly exploited in 2022–2024:

* B/B_MSY is 1.34 (boxfishes) to 3.41 (squirrelfishes), and P(overfishing) is zero for all of them.
* Catch is below 20% of median MMSY for every finfish group. The highest ratios of catch to MMSY are boxfishes (7,540 against 31,343 lb), shallow groupers (34,951 against 222,773) and queen triggerfish (31,119 against 208,644).
* Finfish MMSYs are wide (p95/p05 of 4–26), because they rest on how NCRMP biomass is expanded from the surveyed hard-bottom frame to the whole shelf.

The ACLs (for example Parrotfish 2, 60,026 lb; surgeonfishes, 22,630 lb) are set from average landings, not from production, so MMSY several times an ACL does not by itself mean the ACL is too low.

Queen conch and Parrotfish 1 are prohibited in STT/STJ federal waters and are modelled unharvested and uncalibrated. Yellowtail, deepwater snappers, jacks and pelagics are reported without a status.

**Gears.** Effort ceilings, as multipliers of 2022–2024 effort:

| Gear | Ceiling at median MMSY (90%) | Ceiling at P* target | Choke group |
|---|---|---|---|
| Traps | 1.17 (0.79–2.08) | 1.09 | spiny lobster (99.8% of draws) |
| Dive | 1.17 (0.79–2.08) | 1.09 | spiny lobster (99.9%) |
| Hook and line | 5.23 (2.89–9.11) | 4.77 | queen triggerfish (46%) |
| Other | 1.17 (0.79–2.08) | 1.09 | spiny lobster (100%) |

Spiny lobster binds every gear that lands it. Trap effort could rise by about 10–17% before median lobster catch reaches MMSY. The lower bound (0.79) means that, in the less productive draws, current effort is already above the ceiling.

**Processes.** Every optional process (hurricanes, ghost fishing, nursery habitat, herbivory–coral feedback, lionfish, *Sargassum*, effort dynamics) is switched off in this run. No-take areas (the Virgin Islands Coral Reef National Monument, STEER and the Hind Bank Marine Conservation District; some shares are placeholders) leave 90–96% of each focus group's biomass fishable.

**Scenarios** (2043–2045, against Baseline):

* **SSP5-8.5** lowers MMSY by 20% for lobster, 19% for queen triggerfish and 25% for shallow groupers, and total focus-group MMSY by 29%. SSP2-4.5 roughly halves these losses.
* **Combined stress** has the same effect on MMSY as SSP5-8.5 and raises lobster P(overfishing) to 0.33.
* **Open-access effort** raises lobster P(overfishing) to 0.36 and P(overfished) to 0.04.
* **Trap effort +30%** raises lobster P(overfishing) to 0.26; a 25% reduction lowers it to 0.11.
* **No-take expansion** lowers lobster P(overfishing) to 0.18.
* **Native seagrass loss** lowers lobster MMSY by 1% and queen triggerfish by 3%, because the nursery pathway is off.
* **Parrotfish harvest +50%** leaves every MMSY unchanged and raises focus catch by 4%.

**Validation.**

* **Held-out NCRMP 2021 biomass:** 12 of 13 groups lie inside the 90% predictive interval. Boxfishes are far outside it (log error 3.2): their survey biomass is small for their landings, so the catch-feasibility constraint pushes the modelled biomass well above the survey.
* **Held-out fishery-dependent CPUE:**
  - Lobster (1990–2023): every observation lies in the 90% interval, the anomaly correlation is 0.77, and MASE is 0.67, better than a naive forecast.
  - Queen triggerfish (2000–2019): 95% of observations lie in the 90% interval, but the anomaly correlation is −0.43 and MASE 2.0. The model reproduces the level but not the year-to-year changes of nominal CPUE.
* **Leave-one-benchmark-out:** without its proxy, lobster is predicted at 218,500 lb (90% 104,000–640,000), 1.7× the proxy and inside the interval (PIT 0.12).
* **Simulation self-test:** 90% interval coverage 0.84–0.97 across the 13 groups. Median bias is within ±11%, except surgeonfishes (+33%), squirrelfishes (−23%) and goatfishes (−18%), the groups with the highest natural mortality.

**Formal sensitivity (Sobol').** 8,400 model evaluations (N = 400, 19 data-source factors; 47 minutes on four cores), each with survey anchoring and prior recruitment deviations. For total trap-focus MMSY (SD of log MMSY 0.44), the total-order indices are:

* life history (natural mortality, per-recruit x and B_MSY/K): 0.51 (bootstrap 90% 0.42–0.64);
* recruitment variability in the survey years: 0.36;
* survey biomass (sampling error and detectability): 0.26;
* every other source, including landings, NPP, transfer efficiency and habitat areas: ≤ 0.014.

Life history ranks first because the per-recruit x and natural mortality convert every group's biomass into yield, whatever sets the biomass. Recruitment variability and survey biomass together come next, because surveys anchor productivity: an unknown recruitment pulse in the survey years changes the productivity the model infers from survey biomass.

By unit:

* Survey biomass or recruitment variability is the top source for 11 of the 13 surveyed units. Survey biomass leads for queen triggerfish (0.61), shallow snappers (0.55) and groupers (0.47).
* Life history leads for surgeonfishes (0.57) and ties for porgies (0.39).
* Lobster, which has no survey, depends on the energy budget: survey biomass of its competitors 0.25, benthic NPP 0.15, competitor biomass 0.12, transfer efficiency 0.11, life history 0.11.
* For the unsurveyed units, transfer efficiency dominates: jacks 0.44, yellowtail 0.37, pelagics 0.33, deepwater snappers 0.25.
* Landings matter for boxfishes (0.29), porgies (0.14) and queen triggerfish (0.12).

**Posterior data influence.**

* The lobster MSY proxy dominates lobster: removing it raises the median by 42% and widens the interval 5×.
* Removing the NCRMP anchoring residual for boxfishes shifts their median by 58% and doubles the width. That reflects the survey–landings conflict noted under validation.
* The survey-trend terms shift each group's median by at most 15% (surgeonfishes).
* Each catch-feasibility constraint shifts its group's median by less than 20%.

**Structural uncertainty.** Nine structural variants were each calibrated separately (3 × 500 draws; ESS 4–12 per variant) and pooled at equal weight. They are: the baseline, the original Gulland form on P/B, a Schaefer shape, x −25%, transfer efficiency 0.10 and 0.20, no thermal effects, and food-web fraction ×0.67 and ×1.5.

* Between-variant CV of median MMSY: queen triggerfish 0.13, squirrelfishes 0.16, boxfishes 0.19, lobster 0.19, grunts 0.29, shallow groupers 0.32, Parrotfish 2 0.61, shallow snappers 0.65 and jacks 1.0.
* Pooled lobster MMSY: 154,000 lb (90% 103,000–250,000). Pooled queen triggerfish MMSY: 214,000 lb (110,000–473,000).
* Total focus-group MMSY ranges from 0.71× (x −25%) to 2.23× (`gulland_PB`) the baseline variant.
* Lobster catch sits at 0.65–1.03 of MMSY in every variant, and P(overfishing) at 0.15–0.59. The lobster conclusion, close to but not clearly above MMSY, does not depend on structure.
* The nine optional processes were run as separate, unpooled variants. With all of them on, total focus MMSY changes by only 5%, but individual groups move from 0.44× (wrasses) to 3.1× (queen conch). Lobster MMSY falls to 0.74×, so its status changes to overfishing (P = 0.54). The nursery and immigration variants are identical to the baseline because the St. Thomas inputs carry no nursery dependence or immigration rates.

**Independent comparator.** The catch-only (CMSY-style) analysis:

* lobster: 191,000 lb (TTM 149,000; MSY proxy 130,000);
* queen triggerfish: 114,000 lb (TTM 209,000; 2025 OFL 193,000).

It agrees within a factor of 2 for angelfishes, groupers, porgies and queen triggerfish. The model is far higher for shallow snappers (8.8×), wrasses (6.0×) and grunts (3.4×): their landings are small, and a catch-only method cannot see production that is not being harvested. CMSY finds no viable parameters for the four high-resilience groups (Parrotfish 2, surgeonfishes, squirrelfishes, boxfishes).

**Management strategy evaluation** (150 operating models, 2036–2045). Two status criteria are reported:

| Procedure | P(any focus group < 0.5 B_MSY), static | P(…), dynamic B₀ | Median focus catch (lb) | Effort multiplier |
|---|---|---|---|---|
| Status quo | 0.56 | 0.04 | 259,000 | 0.96 |
| 25% trap reduction | 0.46 | 0.03 | 221,000 | 0.90 |
| SPF effort-ceiling rule | 0.54 | 0.03 | 308,000 | 1.85 |
| SPF rule, +50% biased assessment | 0.71 | 0.19 | 433,000 | 2.32 |
| Catch-rate rule | 0.54 | 0.07 | 271,000 | 1.15 |

* **Static B_MSY.** With recruitment variability, short-lived and barely fished groups dip below a fixed 0.5 B_MSY in some years even with no fishing, so the static criterion counts natural fluctuation as overfishing.
* **Dynamic B₀.** Each operating model is also simulated with no fishing, under the same recruitment and environment, and status is judged against that path. The fishing-attributable risk is 0.03–0.07 under the unbiased procedures.
* **Procedures.** A 25% trap reduction lowers static risk most (0.46). The SPF ceiling rule raises focus catch by 19% at no increase in dynamic risk, provided the assessment is unbiased. A 50% optimistic assessment raises the dynamic risk to 0.19.

**Ecosystem overfishing.** The Ryther index (0.13–0.14 t km⁻² yr⁻¹ in 2022–2024) is below the practical limit of 1. The Fogarty ratio (0.20–0.22‰) is below or at the lower edge of the 0.22–0.92‰ caution band.


## Calibration diagnostics

**Table. Importance-sampling diagnostics.**

| n_prior | ESS | ESS_raw | unique_resampled | max_weight | top10_weight_share | pareto_k_hat | weight_method |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 18,000 | 89.0 | 30.4 | 158.0 | 0.015 | 0.154 | 6.965 | truncated |


![Figure (fig08). MMSY prior and SIR-conditioned posterior for calibrated stocks.](../../Projects/StThomas_Trap/output/figures/fig08_sir.png){width=100%}


## Energy budget

![Figure (fig01). Primary production entering the food web by habitat (median and 90% interval).](../../Projects/StThomas_Trap/output/figures/fig01_energy_budget.png){width=100%}


## Group reference points

**Table. Group reference points, Baseline, 2022–2024 (lb yr⁻¹).**

| Group | Status | MMSY p05 | MMSY p50 | MMSY p95 | P* target | Catch | B/B_MSY | P(overfishing) | P(overfished) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Below target | 94,812 | 148,810 | 211,048 | 143,966 | 120,936 | 2.14 | 0.307 | 0.003 |
| queen_conch | Prohibited | 999.7 | 10,005 | 59,415 | 7,594 | 0.000 | 2.66 | 0.000 | 0.003 |
| parrotfish_1 | Prohibited | 36,019 | 93,569 | 303,893 | 86,967 | 0.000 | 2.35 | 0.000 | 0.000 |
| parrotfish_2 | Below target | 298,482 | 1,377,504 | 7,850,280 | 1,109,562 | 7,040 | 2.84 | 0.000 | 0.000 |
| surgeonfishes | Below target | 122,820 | 528,736 | 2,198,185 | 429,452 | 4,900 | 2.42 | 0.000 | 0.016 |
| queen_triggerfish | Below target | 103,950 | 208,644 | 441,685 | 186,697 | 31,119 | 2.84 | 0.000 | 0.000 |
| grunts | Below target | 56,119 | 167,339 | 593,364 | 128,014 | 9,142 | 2.88 | 0.000 | 0.000 |
| snappers_shallow | Below target | 62,058 | 168,158 | 430,468 | 143,435 | 3,616 | 2.90 | 0.000 | 0.000 |
| yellowtail_snapper | Outside focus (uncalibrated) | 56,260 | 291,032 | 865,802 | 230,866 | 18,639 | 2.74 | 0.000 | 0.091 |
| snappers_deep | Outside focus (uncalibrated) | 17,581 | 110,317 | 584,616 | 85,832 | 3,449 | 2.26 | 0.000 | 0.077 |
| groupers_shallow | Below target | 113,251 | 222,773 | 489,951 | 210,438 | 34,951 | 2.76 | 0.000 | 0.000 |
| squirrelfishes | Below target | 169,379 | 609,083 | 3,060,124 | 537,014 | 6,670 | 3.41 | 0.000 | 0.004 |
| goatfishes | Below target | 25,944 | 101,822 | 464,475 | 88,532 | 0.000 | 2.94 | 0.000 | 0.000 |
| boxfishes | Below target | 18,912 | 31,343 | 68,263 | 28,012 | 7,540 | 1.34 | 0.000 | 0.135 |
| angelfishes | Below target | 40,791 | 96,114 | 406,847 | 89,481 | 9,353 | 2.71 | 0.000 | 0.000 |
| wrasses_hogfish | Below target | 12,163 | 47,813 | 128,448 | 37,544 | 3,660 | 2.74 | 0.000 | 0.000 |
| jacks | Outside focus (uncalibrated) | 32,853 | 248,699 | 1,134,445 | 176,639 | 12,629 | 2.11 | 0.000 | 0.231 |
| porgies | Below target | 20,828 | 50,739 | 203,795 | 41,509 | 3,780 | 2.70 | 0.000 | 0.000 |
| pelagics | Outside focus (uncalibrated) | 1,655 | 25,092 | 440,101 | 20,366 | 5,895 | 2.44 | 0.000 | 0.286 |


![Figure (fig02). Group MMSY intervals with current catch and management benchmarks.](../../Projects/StThomas_Trap/output/figures/fig02_group_mmsy.png){width=100%}


**Table. Comparison with management benchmarks (value_model_lb: benchmark in the model weight basis; queen conch in soft-tissue weight).**

| group | metric | value_lb | value_model_lb | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | ratio_MMSYp50_to_benchmark |
| --- | --- | --- | --- | --- | --- | --- | --- |
| angelfishes | ACL | 18,297 | 18,297 | 40,791 | 96,114 | 406,847 | 5.25 |
| groupers_shallow | ACL | 67,674 | 67,674 | 113,251 | 222,773 | 489,951 | 3.29 |
| grunts | ACL | 32,900 | 32,900 | 56,119 | 167,339 | 593,364 | 5.09 |
| jacks | ACL | 44,665 | 44,665 | 32,853 | 248,699 | 1,134,445 | 5.57 |
| parrotfish_2 | ACL | 60,026 | 60,026 | 298,482 | 1,377,504 | 7,850,280 | 22.95 |
| pelagics | ACL | 16,657 | 16,657 | 1,655 | 25,092 | 440,101 | 1.51 |
| porgies | ACL | 29,039 | 29,039 | 20,828 | 50,739 | 203,795 | 1.75 |
| queen_triggerfish | OFL | 283,918 | 283,918 | 103,950 | 208,644 | 441,685 | 0.73 |
| queen_triggerfish | OFL | 193,378 | 193,378 | 103,950 | 208,644 | 441,685 | 1.08 |
| queen_triggerfish | ABC | 97,809 | 97,809 | 103,950 | 208,644 | 441,685 | 2.13 |
| queen_triggerfish | ACL | 92,919 | 92,919 | 103,950 | 208,644 | 441,685 | 2.25 |
| snappers_deep | ACL | 20,658 | 20,658 | 17,581 | 110,317 | 584,616 | 5.34 |
| snappers_shallow | ACL | 30,784 | 30,784 | 62,058 | 168,158 | 430,468 | 5.46 |
| spiny_lobster | MSY_proxy | 129,918 | 129,918 | 94,812 | 148,810 | 211,048 | 1.15 |
| spiny_lobster | ACL | 133,207 | 133,207 | 94,812 | 148,810 | 211,048 | 1.12 |
| surgeonfishes | ACL | 22,630 | 22,630 | 122,820 | 528,736 | 2,198,185 | 23.36 |
| wrasses_hogfish | ACL | 2,951 | 2,951 | 12,163 | 47,813 | 128,448 | 16.20 |
| yellowtail_snapper | ACL | 88,952 | 88,952 | 56,260 | 291,032 | 865,802 | 3.27 |


## Guild MMSY

**Table. Guild MMSY (lb yr⁻¹; draw-level sums).**

| name | MMSY_p50_lb | catch_lb | P_overfishing |
| --- | --- | --- | --- |
| Invertivores | 1,653,620 | 192,003 | 0.000 |
| Herbivores | 2,353,055 | 12,377 | 0.000 |
| Mesopredators | 451,785 | 22,037 | 0.000 |
| Piscivores | 718,622 | 47,463 | 0.000 |
| Pelagic piscivores | 25,092 | 5,895 | 0.000 |


## Gear effort ceilings and choke groups

**Table. Gear effort ceilings and choke groups.**

| gear | effort_ref | effort_multiplier_p05 | effort_multiplier_p50 | effort_multiplier_p95 | effort_multiplier_target | choke_group | P_choke | choke_alternatives |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| trap | 930.0 | 0.79 | 1.17 | 2.08 | 1.09 | spiny_lobster | 1.00 | spiny_lobster (100%); wrasses_hogfish (0%); boxfishes (0%) |
| dive | 85.0 | 0.79 | 1.17 | 2.08 | 1.09 | spiny_lobster | 1.00 | spiny_lobster (100%); wrasses_hogfish (0%) |
| hook_line | 444.5 | 2.89 | 5.23 | 9.11 | 4.77 | queen_triggerfish | 0.46 | queen_triggerfish (46%); groupers_shallow (41%); porgies (8%); grunts (6%) |
| other | 96.6 | 0.79 | 1.17 | 2.08 | 1.09 | spiny_lobster | 1.00 | spiny_lobster (100%) |


![Figure (fig07). Gear effort ceilings and choke groups.](../../Projects/StThomas_Trap/output/figures/fig07_effort_ceilings.png){width=100%}


## Ecological process diagnostics

**Table. Ecological process diagnostics (Baseline medians).**

| group | fishable_fraction | nursery_index_hist_end | nursery_index_proj_end | ghost_removals_hist_lb | landings_hist_lb | ghost_share_of_catch |
| --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | 0.940 | 1.000 | 1.000 | 0.000 | 3,826,289 | 0.000 |
| parrotfish_2 | 0.935 | 1.000 | 1.000 | 0.000 | 1,462,863 | 0.000 |
| surgeonfishes | 0.939 | 1.000 | 1.000 | 0.000 | 1,265,963 | 0.000 |
| queen_triggerfish | 0.942 | 1.000 | 1.000 | 0.000 | 3,215,557 | 0.000 |
| grunts | 0.937 | 1.000 | 1.000 | 0.000 | 1,256,803 | 0.000 |
| snappers_shallow | 0.948 | 1.000 | 1.000 | 0.000 | 534,121 | 0.000 |
| groupers_shallow | 0.950 | 1.000 | 1.000 | 0.000 | 3,651,503 | 0.000 |
| squirrelfishes | 0.962 | 1.000 | 1.000 | 0.000 | 848,572 | 0.000 |
| goatfishes | 0.928 | 1.000 | 1.000 | 0.000 | 0.000 | 0.000 |
| boxfishes | 0.898 | 1.000 | 1.000 | 0.000 | 1,076,745 | 0.000 |
| angelfishes | 0.945 | 1.000 | 1.000 | 0.000 | 1,765,234 | 0.000 |
| wrasses_hogfish | 0.939 | 1.000 | 1.000 | 0.000 | 226,244 | 0.000 |
| porgies | 0.929 | 1.000 | 1.000 | 0.000 | 918,872 | 0.000 |


![Figure (fig06). Coral habitat quality.](../../Projects/StThomas_Trap/output/figures/fig06_coral_quality.png){width=100%}


## Scenarios

**Table. Scenario results for calibrated trap groups, 2043–2045.**

| Scenario | Group | MMSY p50 | Catch | B/B_MSY | P(overfishing) | Status |
| --- | --- | --- | --- | --- | --- | --- |
| Baseline | spiny_lobster | 156,532 | 110,716 | 1.80 | 0.210 | Below target |
| Baseline | parrotfish_2 | 1,575,406 | 7,951 | 2.24 | 0.000 | Below target |
| Baseline | surgeonfishes | 551,485 | 4,776 | 2.19 | 0.000 | Below target |
| Baseline | queen_triggerfish | 217,426 | 28,251 | 2.54 | 0.000 | Below target |
| Baseline | grunts | 175,323 | 8,513 | 2.16 | 0.000 | Below target |
| Baseline | snappers_shallow | 178,158 | 3,385 | 2.64 | 0.000 | Below target |
| Baseline | groupers_shallow | 235,105 | 37,777 | 2.75 | 0.000 | Below target |
| Baseline | squirrelfishes | 626,626 | 6,178 | 2.56 | 0.000 | Below target |
| Baseline | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| Baseline | boxfishes | 32,571 | 9,478 | 1.56 | 0.030 | Below target |
| Baseline | angelfishes | 100,627 | 9,124 | 2.49 | 0.000 | Below target |
| Baseline | wrasses_hogfish | 50,375 | 3,334 | 2.28 | 0.000 | Below target |
| Baseline | porgies | 52,383 | 3,566 | 2.43 | 0.000 | Below target |
| Climate_SSP245 | spiny_lobster | 139,151 | 99,572 | 1.80 | 0.223 | Below target |
| Climate_SSP245 | parrotfish_2 | 1,203,639 | 5,780 | 2.27 | 0.000 | Below target |
| Climate_SSP245 | surgeonfishes | 514,263 | 4,445 | 2.24 | 0.000 | Below target |
| Climate_SSP245 | queen_triggerfish | 191,733 | 26,242 | 2.62 | 0.000 | Below target |
| Climate_SSP245 | grunts | 142,712 | 7,147 | 2.17 | 0.000 | Below target |
| Climate_SSP245 | snappers_shallow | 156,762 | 3,140 | 2.81 | 0.000 | Below target |
| Climate_SSP245 | groupers_shallow | 201,842 | 33,933 | 2.89 | 0.000 | Below target |
| Climate_SSP245 | squirrelfishes | 580,234 | 5,750 | 2.56 | 0.000 | Below target |
| Climate_SSP245 | goatfishes | 96,186 | 0.000 | 2.46 | 0.000 | Below target |
| Climate_SSP245 | boxfishes | 28,201 | 8,487 | 1.57 | 0.030 | Below target |
| Climate_SSP245 | angelfishes | 92,893 | 8,519 | 2.59 | 0.000 | Below target |
| Climate_SSP245 | wrasses_hogfish | 46,125 | 3,113 | 2.36 | 0.000 | Below target |
| Climate_SSP245 | porgies | 47,865 | 3,260 | 2.47 | 0.000 | Below target |
| Climate_SSP585 | spiny_lobster | 124,681 | 89,043 | 1.82 | 0.241 | Below target |
| Climate_SSP585 | parrotfish_2 | 873,434 | 4,260 | 2.61 | 0.000 | Below target |
| Climate_SSP585 | surgeonfishes | 436,163 | 4,049 | 2.26 | 0.000 | Below target |
| Climate_SSP585 | queen_triggerfish | 176,906 | 25,298 | 2.80 | 0.000 | Below target |
| Climate_SSP585 | grunts | 115,319 | 5,990 | 2.29 | 0.000 | Below target |
| Climate_SSP585 | snappers_shallow | 142,190 | 3,013 | 2.92 | 0.000 | Below target |
| Climate_SSP585 | groupers_shallow | 175,396 | 30,971 | 3.00 | 0.000 | Below target |
| Climate_SSP585 | squirrelfishes | 549,782 | 5,357 | 2.61 | 0.000 | Below target |
| Climate_SSP585 | goatfishes | 85,403 | 0.000 | 2.49 | 0.000 | Below target |
| Climate_SSP585 | boxfishes | 24,027 | 7,348 | 1.69 | 0.022 | Below target |
| Climate_SSP585 | angelfishes | 81,799 | 7,926 | 2.72 | 0.000 | Below target |
| Climate_SSP585 | wrasses_hogfish | 38,071 | 2,822 | 2.54 | 0.000 | Below target |
| Climate_SSP585 | porgies | 41,793 | 3,049 | 2.47 | 0.000 | Below target |
| Trap_effort_plus30 | spiny_lobster | 156,532 | 124,725 | 1.59 | 0.265 | Below target |
| Trap_effort_plus30 | parrotfish_2 | 1,575,406 | 9,368 | 2.24 | 0.000 | Below target |
| Trap_effort_plus30 | surgeonfishes | 551,485 | 5,601 | 2.19 | 0.000 | Below target |
| Trap_effort_plus30 | queen_triggerfish | 217,423 | 36,002 | 2.48 | 0.000 | Below target |
| Trap_effort_plus30 | grunts | 175,321 | 10,231 | 2.15 | 0.000 | Below target |
| Trap_effort_plus30 | snappers_shallow | 178,134 | 3,821 | 2.64 | 0.000 | Below target |
| Trap_effort_plus30 | groupers_shallow | 235,081 | 43,053 | 2.74 | 0.000 | Below target |
| Trap_effort_plus30 | squirrelfishes | 626,622 | 7,411 | 2.56 | 0.000 | Below target |
| Trap_effort_plus30 | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| Trap_effort_plus30 | boxfishes | 32,571 | 11,393 | 1.46 | 0.073 | Below target |
| Trap_effort_plus30 | angelfishes | 100,627 | 11,562 | 2.46 | 0.000 | Below target |
| Trap_effort_plus30 | wrasses_hogfish | 50,375 | 3,670 | 2.27 | 0.000 | Below target |
| Trap_effort_plus30 | porgies | 52,383 | 4,272 | 2.42 | 0.000 | Below target |
| Trap_reduction_minus25 | spiny_lobster | 156,532 | 95,926 | 2.03 | 0.110 | Below target |
| Trap_reduction_minus25 | parrotfish_2 | 1,575,406 | 6,767 | 2.24 | 0.000 | Below target |
| Trap_reduction_minus25 | surgeonfishes | 551,485 | 4,088 | 2.19 | 0.000 | Below target |
| Trap_reduction_minus25 | queen_triggerfish | 217,431 | 21,603 | 2.59 | 0.000 | Below target |
| Trap_reduction_minus25 | grunts | 175,325 | 7,031 | 2.16 | 0.000 | Below target |
| Trap_reduction_minus25 | snappers_shallow | 178,182 | 3,042 | 2.64 | 0.000 | Below target |
| Trap_reduction_minus25 | groupers_shallow | 235,129 | 33,317 | 2.77 | 0.000 | Below target |
| Trap_reduction_minus25 | squirrelfishes | 626,629 | 5,142 | 2.56 | 0.000 | Below target |
| Trap_reduction_minus25 | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| Trap_reduction_minus25 | boxfishes | 32,571 | 7,379 | 1.72 | 0.030 | Below target |
| Trap_reduction_minus25 | angelfishes | 100,627 | 7,161 | 2.52 | 0.000 | Below target |
| Trap_reduction_minus25 | wrasses_hogfish | 50,375 | 3,123 | 2.29 | 0.000 | Below target |
| Trap_reduction_minus25 | porgies | 52,383 | 2,917 | 2.46 | 0.000 | Below target |
| Combined_stress | spiny_lobster | 124,681 | 99,105 | 1.63 | 0.326 | Below target |
| Combined_stress | parrotfish_2 | 873,434 | 4,922 | 2.61 | 0.000 | Below target |
| Combined_stress | surgeonfishes | 436,163 | 4,742 | 2.26 | 0.000 | Below target |
| Combined_stress | queen_triggerfish | 176,898 | 32,192 | 2.74 | 0.000 | Below target |
| Combined_stress | grunts | 115,318 | 7,122 | 2.29 | 0.000 | Below target |
| Combined_stress | snappers_shallow | 142,188 | 3,371 | 2.92 | 0.000 | Below target |
| Combined_stress | groupers_shallow | 175,390 | 35,092 | 2.99 | 0.000 | Below target |
| Combined_stress | squirrelfishes | 549,782 | 6,422 | 2.61 | 0.000 | Below target |
| Combined_stress | goatfishes | 85,403 | 0.000 | 2.49 | 0.000 | Below target |
| Combined_stress | boxfishes | 24,027 | 9,120 | 1.57 | 0.074 | Below target |
| Combined_stress | angelfishes | 81,799 | 10,041 | 2.71 | 0.000 | Below target |
| Combined_stress | wrasses_hogfish | 38,071 | 3,061 | 2.53 | 0.000 | Below target |
| Combined_stress | porgies | 41,793 | 3,654 | 2.45 | 0.000 | Below target |
| MPA_expansion | spiny_lobster | 156,532 | 108,701 | 1.83 | 0.176 | Below target |
| MPA_expansion | parrotfish_2 | 1,575,406 | 7,490 | 2.24 | 0.000 | Below target |
| MPA_expansion | surgeonfishes | 551,485 | 4,581 | 2.19 | 0.000 | Below target |
| MPA_expansion | queen_triggerfish | 217,428 | 27,399 | 2.55 | 0.000 | Below target |
| MPA_expansion | grunts | 175,324 | 7,998 | 2.16 | 0.000 | Below target |
| MPA_expansion | snappers_shallow | 178,164 | 3,255 | 2.64 | 0.000 | Below target |
| MPA_expansion | groupers_shallow | 235,109 | 37,149 | 2.76 | 0.000 | Below target |
| MPA_expansion | squirrelfishes | 626,627 | 6,001 | 2.56 | 0.000 | Below target |
| MPA_expansion | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| MPA_expansion | boxfishes | 32,571 | 8,150 | 1.70 | 0.030 | Below target |
| MPA_expansion | angelfishes | 100,627 | 8,813 | 2.50 | 0.000 | Below target |
| MPA_expansion | wrasses_hogfish | 50,375 | 3,123 | 2.28 | 0.000 | Below target |
| MPA_expansion | porgies | 52,383 | 3,394 | 2.43 | 0.000 | Below target |
| Open_access_effort | spiny_lobster | 156,531 | 112,541 | 1.70 | 0.360 | Below target |
| Open_access_effort | parrotfish_2 | 1,575,406 | 8,229 | 2.23 | 0.000 | Below target |
| Open_access_effort | surgeonfishes | 551,485 | 6,411 | 2.19 | 0.000 | Below target |
| Open_access_effort | queen_triggerfish | 217,418 | 28,805 | 2.54 | 0.001 | Below target |
| Open_access_effort | grunts | 175,315 | 11,613 | 2.17 | 0.000 | Below target |
| Open_access_effort | snappers_shallow | 178,084 | 4,984 | 2.64 | 0.000 | Below target |
| Open_access_effort | groupers_shallow | 235,059 | 51,885 | 2.68 | 0.022 | Below target |
| Open_access_effort | squirrelfishes | 626,608 | 7,710 | 2.56 | 0.000 | Below target |
| Open_access_effort | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| Open_access_effort | boxfishes | 32,571 | 8,944 | 1.53 | 0.082 | Below target |
| Open_access_effort | angelfishes | 100,627 | 9,866 | 2.45 | 0.000 | Below target |
| Open_access_effort | wrasses_hogfish | 50,375 | 4,452 | 2.23 | 0.000 | Below target |
| Open_access_effort | porgies | 52,383 | 4,042 | 2.43 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | spiny_lobster | 156,532 | 111,667 | 1.79 | 0.210 | Below target |
| Parrotfish_harvest_plus50 | parrotfish_2 | 1,575,406 | 9,527 | 2.24 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | surgeonfishes | 551,485 | 5,774 | 2.19 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | queen_triggerfish | 217,426 | 28,267 | 2.54 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | grunts | 175,323 | 8,868 | 2.16 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | snappers_shallow | 178,155 | 3,684 | 2.64 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | groupers_shallow | 235,103 | 41,091 | 2.74 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | squirrelfishes | 626,621 | 6,178 | 2.56 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | goatfishes | 106,529 | 0.000 | 2.46 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | boxfishes | 32,571 | 9,478 | 1.56 | 0.030 | Below target |
| Parrotfish_harvest_plus50 | angelfishes | 100,627 | 9,551 | 2.49 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | wrasses_hogfish | 50,375 | 4,525 | 2.25 | 0.000 | Below target |
| Parrotfish_harvest_plus50 | porgies | 52,383 | 3,566 | 2.43 | 0.000 | Below target |
| Seagrass_loss_Halophila | spiny_lobster | 154,621 | 109,972 | 1.80 | 0.210 | Below target |
| Seagrass_loss_Halophila | parrotfish_2 | 1,568,537 | 7,883 | 2.24 | 0.000 | Below target |
| Seagrass_loss_Halophila | surgeonfishes | 548,974 | 4,726 | 2.20 | 0.000 | Below target |
| Seagrass_loss_Halophila | queen_triggerfish | 211,799 | 28,139 | 2.54 | 0.000 | Below target |
| Seagrass_loss_Halophila | grunts | 170,225 | 8,432 | 2.16 | 0.000 | Below target |
| Seagrass_loss_Halophila | snappers_shallow | 174,176 | 3,364 | 2.66 | 0.000 | Below target |
| Seagrass_loss_Halophila | groupers_shallow | 234,019 | 37,747 | 2.76 | 0.000 | Below target |
| Seagrass_loss_Halophila | squirrelfishes | 626,626 | 6,178 | 2.56 | 0.000 | Below target |
| Seagrass_loss_Halophila | goatfishes | 101,206 | 0.000 | 2.48 | 0.000 | Below target |
| Seagrass_loss_Halophila | boxfishes | 31,845 | 9,108 | 1.58 | 0.038 | Below target |
| Seagrass_loss_Halophila | angelfishes | 100,627 | 9,124 | 2.49 | 0.000 | Below target |
| Seagrass_loss_Halophila | wrasses_hogfish | 48,627 | 3,320 | 2.28 | 0.000 | Below target |
| Seagrass_loss_Halophila | porgies | 51,783 | 3,532 | 2.46 | 0.000 | Below target |


![Figure (fig03). Scenario status matrix, 2043–2045.](../../Projects/StThomas_Trap/output/figures/fig03_scenario_status.png){width=100%}


![Figure (fig04). B/B_MSY trajectories by scenario.](../../Projects/StThomas_Trap/output/figures/fig04_bbmsy_trajectories.png){width=100%}


![Figure (fig05). MMSY trajectories by scenario.](../../Projects/StThomas_Trap/output/figures/fig05_mmsy_trajectories.png){width=100%}


## Validation

**Table. Leave-one-benchmark-out validation.**

| held_out | benchmark_lb | pred_p05 | pred_p50 | pred_p95 | PIT | inside90 | ratio_pred_to_benchmark | ess |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster MSY_proxy | 129,918 | 104,232 | 218,521 | 639,904 | 0.118 | TRUE | 1.682 | 36.6 |


![Figure (fig13). Leave-one-benchmark-out predictions.](../../Projects/StThomas_Trap/output/figures/fig13_loo_benchmarks.png){width=100%}


**Table. Held-out index validation.**

| index | group | mode | n_obs | coverage50 | coverage90 | rmse_log | MASE_vs_naive | cor_anomaly |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| CPUE_QT_nominal | queen_triggerfish | scale-free anomalies (whole series held out) | 20.0 | 0.650 | 0.950 | 0.264 | 2.011 | -0.433 |
| CPUE_lobster_nominal | spiny_lobster | scale-free anomalies (whole series held out) | 34.0 | 1.000 | 1.000 | 0.136 | 0.669 | 0.771 |
| NCRMP_abs_parrotfish_2 | parrotfish_2 | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.297 |  |  |
| NCRMP_abs_surgeonfishes | surgeonfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.114 |  |  |
| NCRMP_abs_queen_triggerfish | queen_triggerfish | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.251 |  |  |
| NCRMP_abs_grunts | grunts | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.167 |  |  |
| NCRMP_abs_snappers_shallow | snappers_shallow | absolute survey biomass (held-out year) | 1.000 | 0.000 | 1.000 | 0.481 |  |  |
| NCRMP_abs_groupers_shallow | groupers_shallow | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.263 |  |  |
| NCRMP_abs_squirrelfishes | squirrelfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.112 |  |  |
| NCRMP_abs_goatfishes | goatfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.285 |  |  |
| NCRMP_abs_boxfishes | boxfishes | absolute survey biomass (held-out year) | 1.000 | 0.000 | 0.000 | 3.194 |  |  |
| NCRMP_abs_angelfishes | angelfishes | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.343 |  |  |
| NCRMP_abs_wrasses_hogfish | wrasses_hogfish | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.188 |  |  |
| NCRMP_abs_porgies | porgies | absolute survey biomass (held-out year) | 1.000 | 1.000 | 1.000 | 0.313 |  |  |


![Figure (fig12). Held-out index validation.](../../Projects/StThomas_Trap/output/figures/fig12_validation.png){width=100%}


**Table. Simulation self-test (100 replicates).**

| group | median_rel_error | MARE | coverage50 | coverage90 | median_ess |
| --- | --- | --- | --- | --- | --- |
| angelfishes | -0.021 | 0.341 | 0.50 | 0.86 | 1,530 |
| boxfishes | 0.071 | 0.328 | 0.48 | 0.84 | 1,530 |
| goatfishes | -0.176 | 0.508 | 0.45 | 0.88 | 1,530 |
| groupers_shallow | -0.052 | 0.325 | 0.48 | 0.89 | 1,530 |
| grunts | 0.105 | 0.381 | 0.56 | 0.94 | 1,530 |
| parrotfish_2 | -0.009 | 0.588 | 0.44 | 0.85 | 1,530 |
| porgies | -0.019 | 0.337 | 0.47 | 0.92 | 1,530 |
| queen_triggerfish | -0.085 | 0.250 | 0.55 | 0.92 | 1,530 |
| snappers_shallow | 0.000 | 0.369 | 0.56 | 0.89 | 1,530 |
| spiny_lobster | 0.010 | 0.144 | 0.50 | 0.91 | 1,530 |
| squirrelfishes | -0.233 | 0.508 | 0.47 | 0.90 | 1,530 |
| surgeonfishes | 0.333 | 0.539 | 0.48 | 0.89 | 1,530 |
| wrasses_hogfish | 0.026 | 0.424 | 0.58 | 0.97 | 1,530 |


## Formal sensitivity analysis by data source

Sobol' first-order (S1) and total-order (ST) indices of log reference-year MMSY, from 8,400 model evaluations (N = 400 base samples × 21 runs) with survey anchoring applied in every evaluation. The methods are described in the chapter on uncertainty, calibration, validation and robustness. The full per-unit tables, with public and private data sources for every FMP unit, are in Appendix F.

**Table. Sobol' first-order (S1) and total-order (ST) indices for log total trap-focus MMSY, by data source.**

| Rank | Data source (factor) | S1 | S1 90% CI | ST | ST 90% CI |
| --- | --- | --- | --- | --- | --- |
| 1 | life history | 0.280 | 0.19–0.37 | 0.514 | 0.42–0.64 |
| 2 | recruitment variability | 0.188 | 0.08–0.31 | 0.362 | 0.30–0.45 |
| 3 | biomass surveys | 0.205 | 0.13–0.27 | 0.259 | 0.21–0.32 |
| 4 | carbon conversion | 0.000 | 0.00–0.02 | 0.014 | 0.01–0.03 |
| 5 | diet | 0.000 | 0.00–0.01 | 0.014 | 0.00–0.03 |
| 6 | habitat areas | 0.000 | 0.00–0.01 | 0.013 | 0.00–0.03 |
| 7 | landings | 0.002 | 0.00–0.03 | 0.010 | 0.01–0.02 |
| 8 | biomass competitors | 0.016 | 0.00–0.05 | 0.010 | 0.01–0.02 |
| 9 | benthic npp | 0.000 | 0.00–0.00 | 0.008 | 0.01–0.01 |
| 10 | transfer efficiency | 0.000 | 0.00–0.00 | 0.007 | 0.00–0.01 |
| 11 | food web fraction | 0.000 | 0.00–0.01 | 0.007 | 0.00–0.01 |
| 12 | environment | 0.013 | 0.00–0.02 | 0.004 | 0.00–0.01 |
| 13 | habitat preference | 0.000 | 0.00–0.01 | 0.003 | 0.00–0.01 |
| 14 | initial depletion | 0.000 | 0.00–0.00 | 0.001 | 0.00–0.00 |
| 15 | pelagic npp | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |
| 16 | disturbance | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |
| 17 | coral herbivory | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |
| 18 | recruitment supply | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |
| 19 | process error | 0.000 | 0.00–0.00 | 0.000 | 0.00–0.00 |


![Figure (fig19). Sobol' first-order (S1) and total-order (ST) sensitivity indices by data source, with 90% bootstrap intervals.](../../Projects/StThomas_Trap/output/figures/fig19_sobol.png){width=100%}


**Table. The three most influential data sources for each harvested FMP group (Sobol' ST of log group MMSY).**

| Group | Top data source | ST1 | Second | ST2 | Third | ST3 |
| --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | biomass surveys | 0.25 | benthic npp | 0.15 | biomass competitors | 0.12 |
| parrotfish_2 | recruitment variability | 0.46 | life history | 0.34 | biomass surveys | 0.29 |
| surgeonfishes | life history | 0.57 | biomass surveys | 0.23 | recruitment variability | 0.22 |
| queen_triggerfish | biomass surveys | 0.61 | recruitment variability | 0.33 | life history | 0.17 |
| grunts | biomass surveys | 0.44 | recruitment variability | 0.43 | life history | 0.14 |
| snappers_shallow | biomass surveys | 0.55 | recruitment variability | 0.38 | life history | 0.18 |
| yellowtail_snapper | transfer efficiency | 0.37 | biomass surveys | 0.20 | food web fraction | 0.10 |
| snappers_deep | biomass surveys | 0.35 | transfer efficiency | 0.25 | life history | 0.19 |
| groupers_shallow | biomass surveys | 0.47 | recruitment variability | 0.40 | life history | 0.17 |
| squirrelfishes | recruitment variability | 0.47 | biomass surveys | 0.35 | life history | 0.16 |
| goatfishes | biomass surveys | 0.38 | recruitment variability | 0.38 | life history | 0.19 |
| boxfishes | recruitment variability | 0.60 | life history | 0.38 | landings | 0.29 |
| angelfishes | biomass surveys | 0.40 | recruitment variability | 0.40 | life history | 0.26 |
| wrasses_hogfish | biomass surveys | 0.41 | recruitment variability | 0.36 | life history | 0.30 |
| jacks | transfer efficiency | 0.44 | biomass surveys | 0.14 | food web fraction | 0.11 |
| porgies | life history | 0.39 | biomass surveys | 0.39 | recruitment variability | 0.33 |
| pelagics | biomass surveys | 0.35 | transfer efficiency | 0.33 | life history | 0.15 |


**Table. Posterior data influence: effect of removing each data source from the calibration (largest effect per source).**

| Data source removed | Most-affected group | Median MMSY shift | Interval width ratio | ESS without |
| --- | --- | --- | --- | --- |
| NCRMP survey (anchoring residual): boxfishes | boxfishes | +58% | 1.97 | 223.0 |
| Assessment benchmark: spiny_lobster | spiny_lobster | +42% | 5.04 | 132.4 |
| Landings (catch feasibility): boxfishes | wrasses_hogfish | -16% | 0.98 | 127.3 |
| Landings (catch feasibility): all groups | wrasses_hogfish | -14% | 0.98 | 158.2 |
| Survey trends (recruitment deviations): surgeonfishes | surgeonfishes | +15% | 1.18 | 89.8 |
| Landings (catch feasibility): spiny_lobster | wrasses_hogfish | -12% | 1.18 | 117.1 |
| Survey trends (recruitment deviations): boxfishes | wrasses_hogfish | -12% | 1.02 | 92.6 |
| Landings (catch feasibility): porgies | wrasses_hogfish | -9% | 0.95 | 89.9 |
| Survey trends (recruitment deviations): parrotfish_2 | parrotfish_2 | +9% | 1.00 | 89.3 |
| Survey trends (recruitment deviations): queen_triggerfish | surgeonfishes | +8% | 1.21 | 92.3 |
| Survey trends (recruitment deviations): grunts | wrasses_hogfish | -6% | 1.03 | 91.2 |
| Survey trends (recruitment deviations): porgies | wrasses_hogfish | -6% | 1.02 | 92.5 |
| Survey trends (recruitment deviations): goatfishes | goatfishes | -6% | 0.88 | 97.1 |
| Survey trends (recruitment deviations): angelfishes | boxfishes | -2% | 1.00 | 90.7 |
| NCRMP survey (anchoring residual): groupers_shallow | grunts | +2% | 0.98 | 89.6 |


## Rank-regression sensitivity and structural uncertainty

**Table. Global sensitivity: six most influential inputs per output.**

| output | input | SRRC | PRCC | R2_rank_model |
| --- | --- | --- | --- | --- |
| MMSY_groupers_shallow | partition:groupers_shallow | 1.337 | 0.801 | 0.711 |
| MMSY_groupers_shallow | M:groupers_shallow | 0.399 | 0.577 | 0.711 |
| MMSY_groupers_shallow | partition:snappers_shallow | -0.269 | -0.307 | 0.711 |
| MMSY_groupers_shallow | tte:deep_hardbottom | 0.251 | 0.358 | 0.711 |
| MMSY_groupers_shallow | x_msy:groupers_shallow | 0.244 | 0.220 | 0.711 |
| MMSY_groupers_shallow | partition:queen_triggerfish | -0.223 | -0.216 | 0.711 |
| MMSY_grunts | partition:grunts | 1.139 | 0.886 | 0.814 |
| MMSY_grunts | M:grunts | 0.305 | 0.551 | 0.814 |
| MMSY_grunts | x_msy:grunts | 0.270 | 0.465 | 0.814 |
| MMSY_grunts | partition:groupers_shallow | -0.115 | -0.143 | 0.814 |
| MMSY_grunts | partition:boxfishes | -0.114 | -0.135 | 0.814 |
| MMSY_grunts | tte:pelagic | 0.095 | 0.187 | 0.814 |
| MMSY_parrotfish_2 | partition:parrotfish_2 | 0.873 | 0.857 | 0.798 |
| MMSY_parrotfish_2 | M:parrotfish_2 | 0.329 | 0.580 | 0.798 |
| MMSY_parrotfish_2 | x_msy:parrotfish_2 | 0.279 | 0.385 | 0.798 |
| MMSY_parrotfish_2 | partition:benthic_detritivores_filter | -0.246 | -0.451 | 0.798 |
| MMSY_parrotfish_2 | partition:surgeonfishes | -0.108 | -0.191 | 0.798 |
| MMSY_parrotfish_2 | npp:deep_hardbottom | 0.084 | 0.148 | 0.798 |
| MMSY_queen_triggerfish | partition:queen_triggerfish | 1.373 | 0.801 | 0.698 |
| MMSY_queen_triggerfish | M:queen_triggerfish | 0.364 | 0.533 | 0.698 |
| MMSY_queen_triggerfish | partition:groupers_shallow | -0.266 | -0.252 | 0.698 |
| MMSY_queen_triggerfish | x_msy:queen_triggerfish | 0.227 | 0.307 | 0.698 |
| MMSY_queen_triggerfish | tte:deep_hardbottom | 0.208 | 0.296 | 0.698 |
| MMSY_queen_triggerfish | npp:deep_hardbottom | 0.194 | 0.272 | 0.698 |
| MMSY_snappers_shallow | partition:snappers_shallow | 1.223 | 0.869 | 0.798 |
| MMSY_snappers_shallow | partition:groupers_shallow | -0.338 | -0.376 | 0.798 |
| MMSY_snappers_shallow | M:snappers_shallow | 0.331 | 0.588 | 0.798 |
| MMSY_snappers_shallow | tte:pelagic | 0.261 | 0.446 | 0.798 |
| MMSY_snappers_shallow | x_msy:snappers_shallow | 0.188 | 0.222 | 0.798 |
| MMSY_snappers_shallow | partition:queen_triggerfish | -0.120 | -0.141 | 0.798 |
| MMSY_spiny_lobster | partition:spiny_lobster | 0.507 | 0.834 | 0.889 |
| MMSY_spiny_lobster | M:spiny_lobster | 0.222 | 0.500 | 0.889 |
| MMSY_spiny_lobster | partition:porgies | -0.152 | -0.249 | 0.889 |
| MMSY_spiny_lobster | partition:angelfishes | -0.143 | -0.250 | 0.889 |
| MMSY_spiny_lobster | partition:boxfishes | -0.125 | -0.189 | 0.889 |
| MMSY_spiny_lobster | partition:queen_triggerfish | -0.113 | -0.179 | 0.889 |
| total_focus_MMSY | partition:parrotfish_2 | 0.567 | 0.640 | 0.662 |
| total_focus_MMSY | partition:squirrelfishes | 0.311 | 0.383 | 0.662 |
| total_focus_MMSY | M:parrotfish_2 | 0.243 | 0.376 | 0.662 |
| total_focus_MMSY | partition:surgeonfishes | 0.230 | 0.304 | 0.662 |
| total_focus_MMSY | partition:benthic_detritivores_filter | -0.222 | -0.332 | 0.662 |
| total_focus_MMSY | M:surgeonfishes | 0.214 | 0.318 | 0.662 |


![Figure (fig11). Global sensitivity of total focus-group MMSY.](../../Projects/StThomas_Trap/output/figures/fig11_sensitivity_total_focus_MMSY.png){width=100%}


**Table. Structural ensemble, pooled.**

| group | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | between_variant_cv |
| --- | --- | --- | --- | --- |
| spiny_lobster | 103,301 | 154,091 | 250,449 | 0.19 |
| queen_conch | 661.5 | 5,538 | 38,130 | 0.76 |
| parrotfish_1 | 26,527 | 89,281 | 430,771 | 0.89 |
| parrotfish_2 | 379,289 | 1,470,247 | 6,167,744 | 0.61 |
| surgeonfishes | 136,104 | 588,091 | 2,557,392 | 0.31 |
| queen_triggerfish | 110,064 | 214,324 | 473,321 | 0.13 |
| grunts | 75,156 | 217,638 | 602,015 | 0.29 |
| snappers_shallow | 61,494 | 170,961 | 682,257 | 0.65 |
| yellowtail_snapper | 60,150 | 276,860 | 1,374,243 | 0.63 |
| snappers_deep | 8,157 | 75,508 | 606,034 | 0.65 |
| groupers_shallow | 103,958 | 233,243 | 506,714 | 0.32 |
| squirrelfishes | 254,136 | 793,809 | 2,229,404 | 0.16 |
| goatfishes | 20,540 | 108,807 | 685,018 | 0.64 |
| boxfishes | 17,726 | 36,826 | 74,636 | 0.19 |
| angelfishes | 33,917 | 84,843 | 354,936 | 0.71 |
| wrasses_hogfish | 12,389 | 48,229 | 179,718 | 0.44 |
| jacks | 33,840 | 262,873 | 2,137,480 | 1.01 |
| porgies | 20,206 | 47,673 | 104,799 | 0.29 |
| pelagics | 1,354 | 26,306 | 531,772 | 0.99 |
| zooplankton | 29,767,176 | 75,598,311 | 235,619,464 | 0.21 |
| benthic_grazers | 9,519,600 | 29,008,937 | 89,183,456 | 0.30 |
| benthic_detritivores_filter | 82,440,038 | 189,082,579 | 517,143,273 | 0.29 |
| small_reef_fish | 1,635,544 | 6,480,834 | 21,334,026 | 0.42 |
| small_pelagics | 2,684,017 | 11,589,170 | 38,201,365 | 0.48 |
| other_reef_predators | 30,049 | 213,902 | 2,023,138 | 0.67 |
| sharks_apex | 5,369 | 73,880 | 451,571 | 0.82 |
| benthic_predatory_inverts | 7,719,225 | 27,044,100 | 75,198,980 | 0.45 |
| other_invertivore_fishes | 493,101 | 2,003,083 | 8,552,058 | 0.41 |
| squids_pelagic_predators | 155,974 | 755,067 | 4,963,062 | 0.39 |


**Table. Structural ensemble by variant (selected groups).**

| Variant | Group | MMSY p50 (lb) | ESS |
| --- | --- | --- | --- |
| base | spiny_lobster | 172,352 | 10.9 |
| base | parrotfish_2 | 1,353,706 | 10.9 |
| base | queen_triggerfish | 217,988 | 10.9 |
| base | wrasses_hogfish | 73,559 | 10.9 |
| base | porgies | 50,214 | 10.9 |
| gulland_PB | spiny_lobster | 117,128 | 6.4 |
| gulland_PB | parrotfish_2 | 3,979,828 | 6.4 |
| gulland_PB | queen_triggerfish | 220,929 | 6.4 |
| gulland_PB | wrasses_hogfish | 73,177 | 6.4 |
| gulland_PB | porgies | 76,402 | 6.4 |
| schaefer_shape | spiny_lobster | 166,965 | 11.4 |
| schaefer_shape | parrotfish_2 | 2,930,028 | 11.4 |
| schaefer_shape | queen_triggerfish | 243,099 | 11.4 |
| schaefer_shape | wrasses_hogfish | 37,943 | 11.4 |
| schaefer_shape | porgies | 58,506 | 11.4 |
| x_msy_low | spiny_lobster | 141,869 | 11.8 |
| x_msy_low | parrotfish_2 | 601,775 | 11.8 |
| x_msy_low | queen_triggerfish | 212,903 | 11.8 |
| x_msy_low | wrasses_hogfish | 30,809 | 11.8 |
| x_msy_low | porgies | 32,400 | 11.8 |
| tte_0.10 | spiny_lobster | 150,509 | 4.0 |
| tte_0.10 | parrotfish_2 | 1,087,091 | 4.0 |
| tte_0.10 | queen_triggerfish | 169,741 | 4.0 |
| tte_0.10 | wrasses_hogfish | 21,414 | 4.0 |
| tte_0.10 | porgies | 35,503 | 4.0 |
| tte_0.20 | spiny_lobster | 140,859 | 9.1 |
| tte_0.20 | parrotfish_2 | 1,763,086 | 9.1 |
| tte_0.20 | queen_triggerfish | 242,808 | 9.1 |
| tte_0.20 | wrasses_hogfish | 93,427 | 9.1 |
| tte_0.20 | porgies | 52,329 | 9.1 |
| no_thermal | spiny_lobster | 200,362 | 6.8 |
| no_thermal | parrotfish_2 | 1,534,790 | 6.8 |
| no_thermal | queen_triggerfish | 252,536 | 6.8 |
| no_thermal | wrasses_hogfish | 50,922 | 6.8 |
| no_thermal | porgies | 32,124 | 6.8 |
| fwf_low | spiny_lobster | 133,911 | 5.5 |
| fwf_low | parrotfish_2 | 1,009,830 | 5.5 |
| fwf_low | queen_triggerfish | 183,127 | 5.5 |
| fwf_low | wrasses_hogfish | 44,886 | 5.5 |
| fwf_low | porgies | 50,229 | 5.5 |
| fwf_high | spiny_lobster | 205,545 | 11.6 |
| fwf_high | parrotfish_2 | 1,356,049 | 11.6 |
| fwf_high | queen_triggerfish | 250,104 | 11.6 |
| fwf_high | wrasses_hogfish | 45,663 | 11.6 |
| fwf_high | porgies | 50,210 | 11.6 |
| with_allee | spiny_lobster | 145,435 | 10.3 |
| with_allee | parrotfish_2 | 1,540,858 | 10.3 |
| with_allee | queen_triggerfish | 228,219 | 10.3 |
| with_allee | wrasses_hogfish | 59,314 | 10.3 |
| with_allee | porgies | 34,574 | 10.3 |
| with_open_recruitment | spiny_lobster | 123,696 | 12.2 |
| with_open_recruitment | parrotfish_2 | 1,290,121 | 12.2 |
| with_open_recruitment | queen_triggerfish | 183,201 | 12.2 |
| with_open_recruitment | wrasses_hogfish | 57,496 | 12.2 |
| with_open_recruitment | porgies | 45,324 | 12.2 |
| with_nursery | spiny_lobster | 172,352 | 10.9 |
| with_nursery | parrotfish_2 | 1,353,706 | 10.9 |
| with_nursery | queen_triggerfish | 217,988 | 10.9 |
| with_nursery | wrasses_hogfish | 73,559 | 10.9 |
| with_nursery | porgies | 50,214 | 10.9 |
| with_habitat_refuge | spiny_lobster | 172,354 | 10.9 |
| with_habitat_refuge | parrotfish_2 | 2,712,178 | 10.9 |
| with_habitat_refuge | queen_triggerfish | 217,988 | 10.9 |
| with_habitat_refuge | wrasses_hogfish | 73,559 | 10.9 |
| with_habitat_refuge | porgies | 50,214 | 10.9 |
| with_ghost_fishing | spiny_lobster | 126,279 | 7.8 |
| with_ghost_fishing | parrotfish_2 | 1,174,702 | 7.8 |
| with_ghost_fishing | queen_triggerfish | 193,775 | 7.8 |
| with_ghost_fishing | wrasses_hogfish | 70,610 | 7.8 |
| with_ghost_fishing | porgies | 49,593 | 7.8 |
| with_disturbances | spiny_lobster | 128,075 | 13.8 |
| with_disturbances | parrotfish_2 | 1,053,287 | 13.8 |
| with_disturbances | queen_triggerfish | 165,090 | 13.8 |
| with_disturbances | wrasses_hogfish | 32,849 | 13.8 |
| with_disturbances | porgies | 54,924 | 13.8 |
| with_immigration | spiny_lobster | 172,352 | 10.9 |
| with_immigration | parrotfish_2 | 1,353,706 | 10.9 |
| with_immigration | queen_triggerfish | 217,988 | 10.9 |
| with_immigration | wrasses_hogfish | 73,559 | 10.9 |
| with_immigration | porgies | 50,214 | 10.9 |
| with_placeholder_env | spiny_lobster | 195,521 | 8.8 |
| with_placeholder_env | parrotfish_2 | 4,065,745 | 8.8 |
| with_placeholder_env | queen_triggerfish | 249,553 | 8.8 |
| with_placeholder_env | wrasses_hogfish | 30,595 | 8.8 |
| with_placeholder_env | porgies | 44,282 | 8.8 |
| all_optional | spiny_lobster | 127,906 | 16.3 |
| all_optional | parrotfish_2 | 1,345,712 | 16.3 |
| all_optional | queen_triggerfish | 225,045 | 16.3 |
| all_optional | wrasses_hogfish | 32,220 | 16.3 |
| all_optional | porgies | 39,143 | 16.3 |


![Figure (fig15). Structural ensemble.](../../Projects/StThomas_Trap/output/figures/fig15_structural_ensemble.png){width=100%}


## Independent comparator

**Table. TTM MMSY vs catch-only MSY.**

| group | CMSY_p05_lb | CMSY_p50_lb | CMSY_p95_lb | r_p50 | n_viable | resilience | MMSY_p05_lb | MMSY_p50_lb | MMSY_p95_lb | OFL_lb | ratio_TTM_to_catch_only |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| angelfishes | 40,917 | 62,485 | 93,698 | 0.07 | 2,604 | low | 40,791 | 96,114 | 406,847 |  | 1.54 |
| boxfishes |  |  |  |  | 0.000 | high | 18,912 | 31,343 | 68,263 |  |  |
| groupers_shallow | 85,476 | 130,984 | 201,460 | 0.07 | 2,816 | low | 113,251 | 222,773 | 489,951 |  | 1.70 |
| grunts | 45,426 | 49,373 | 55,027 | 0.23 | 143.0 | medium | 56,119 | 167,339 | 593,364 |  | 3.39 |
| parrotfish_2 |  |  |  |  | 0.000 | high | 298,482 | 1,377,504 | 7,850,280 |  |  |
| porgies | 33,099 | 36,146 | 40,783 | 0.22 | 93.0 | medium | 20,828 | 50,739 | 203,795 |  | 1.40 |
| queen_triggerfish | 73,927 | 114,422 | 171,980 | 0.08 | 3,222 | low | 103,950 | 208,644 | 441,685 | 283,918 | 1.82 |
| snappers_shallow | 12,582 | 19,142 | 29,531 | 0.07 | 2,647 | low | 62,058 | 168,158 | 430,468 |  | 8.78 |
| spiny_lobster | 138,996 | 190,606 | 251,140 | 0.38 | 6,529 | medium | 94,812 | 148,810 | 211,048 |  | 0.78 |
| squirrelfishes |  |  |  |  | 0.000 | high | 169,379 | 609,083 | 3,060,124 |  |  |
| surgeonfishes |  |  |  |  | 0.000 | high | 122,820 | 528,736 | 2,198,185 |  |  |
| wrasses_hogfish | 5,146 | 8,024 | 12,124 | 0.08 | 3,374 | low | 12,163 | 47,813 | 128,448 |  | 5.96 |


![Figure (fig16). TTM MMSY vs catch-only MSY and OFLs.](../../Projects/StThomas_Trap/output/figures/fig16_method_comparison.png){width=100%}


## Value of information

**Table. Value of information by data stream (total focus MMSY).**

| output | data_stream | S1_max | S1_sum | top_input |
| --- | --- | --- | --- | --- |
| total_focus_MMSY | Biomass surveys (NCRMP / assessment B0) | 0.284 | 0.540 | partition:parrotfish_2 |
| total_focus_MMSY | Life history (growth, maturity, selectivity) | 0.120 | 0.378 | bmsy_k:surgeonfishes |
| total_focus_MMSY | Natural mortality (life history / tagging) | 0.148 | 0.279 | M:surgeonfishes |
| total_focus_MMSY | Historical CPUE (1980s depletion) | 0.001 | 0.003 | init_dep:grunts |
| total_focus_MMSY | Catch monitoring (landings, expansion) | 0.002 | 0.002 | catch_expansion |
| total_focus_MMSY | Primary-production measurements | 0.002 | 0.002 | npp:deep_hardbottom |
| total_focus_MMSY | Food-web / detritus flows | 0.001 | 0.002 | fwf:sand |
| total_focus_MMSY | Habitat mapping | 0.001 | 0.002 | area:mangrove |
| total_focus_MMSY | Trophic transfer efficiency | 0.001 | 0.001 | tte:macroalgae |
| total_focus_MMSY | Other | 0.000 | 0.000 | c_to_ww |


![Figure (fig17). Value of information by data stream.](../../Projects/StThomas_Trap/output/figures/fig17_value_of_information.png){width=100%}


## Management strategy evaluation

**Table. Closed-loop MSE performance (2036–2045).**

| procedure | P_any_focus_overfished | annual_P_any_focus_overfished | min_BBmsy_p05 | min_BBmsy_p50 | focus_catch_lb_p50 | catch_AAV_p50 | effort_mult_p50 | P_any_focus_overfished_dynB0 | min_BBmsy_dynB0_p50 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Status_quo | 0.560 | 0.227 | 0.03 | 0.48 | 258,798 | 0.065 | 0.96 | 0.040 | 1.618 |
| Trap_minus25 | 0.460 | 0.185 | 0.04 | 0.51 | 220,995 | 0.065 | 0.90 | 0.033 | 1.827 |
| SPF_ceiling | 0.540 | 0.216 | 0.03 | 0.48 | 308,433 | 0.098 | 1.85 | 0.027 | 1.502 |
| SPF_ceiling_biased | 0.707 | 0.359 | 0.03 | 0.41 | 433,242 | 0.094 | 2.32 | 0.187 | 1.084 |
| CPUE_HCR | 0.540 | 0.231 | 0.04 | 0.48 | 270,823 | 0.100 | 1.15 | 0.073 | 1.375 |


**Table. MSE: probability each focus group falls below 0.5 B_MSY.**

| procedure | group | P_overfished | min_BBmsy_p50 | P_overfished_dynB0 | min_BBmsy_dynB0_p50 |
| --- | --- | --- | --- | --- | --- |
| Status_quo | spiny_lobster | 0.087 | 1.24 | 6.67e-03 | 1.731 |
| Status_quo | parrotfish_2 | 0.107 | 1.25 | 0.000 | 3.116 |
| Status_quo | surgeonfishes | 0.047 | 1.33 | 0.000 | 2.794 |
| Status_quo | queen_triggerfish | 0.000 | 2.04 | 0.000 | 2.735 |
| Status_quo | grunts | 0.007 | 1.44 | 0.000 | 2.712 |
| Status_quo | snappers_shallow | 0.000 | 2.20 | 0.000 | 2.841 |
| Status_quo | groupers_shallow | 0.000 | 1.96 | 0.000 | 2.561 |
| Status_quo | squirrelfishes | 0.153 | 0.82 | 0.000 | 3.012 |
| Status_quo | goatfishes | 0.000 | 1.52 | 0.000 | 2.904 |
| Status_quo | boxfishes | 0.367 | 0.75 | 0.033 | 2.288 |
| Status_quo | angelfishes | 0.000 | 1.72 | 0.000 | 2.597 |
| Status_quo | wrasses_hogfish | 0.007 | 1.63 | 0.000 | 2.692 |
| Status_quo | porgies | 0.007 | 1.68 | 0.000 | 2.688 |
| Trap_minus25 | spiny_lobster | 0.007 | 1.35 | 6.67e-03 | 1.961 |
| Trap_minus25 | parrotfish_2 | 0.107 | 1.25 | 0.000 | 3.117 |
| Trap_minus25 | surgeonfishes | 0.047 | 1.33 | 0.000 | 2.795 |
| Trap_minus25 | queen_triggerfish | 0.000 | 2.05 | 0.000 | 2.763 |
| Trap_minus25 | grunts | 0.007 | 1.44 | 0.000 | 2.728 |
| Trap_minus25 | snappers_shallow | 0.000 | 2.20 | 0.000 | 2.842 |
| Trap_minus25 | groupers_shallow | 0.000 | 1.97 | 0.000 | 2.580 |
| Trap_minus25 | squirrelfishes | 0.153 | 0.82 | 0.000 | 3.024 |
| Trap_minus25 | goatfishes | 0.000 | 1.52 | 0.000 | 2.904 |
| Trap_minus25 | boxfishes | 0.320 | 0.80 | 0.027 | 2.401 |
| Trap_minus25 | angelfishes | 0.000 | 1.74 | 0.000 | 2.620 |
| Trap_minus25 | wrasses_hogfish | 0.007 | 1.63 | 0.000 | 2.696 |
| Trap_minus25 | porgies | 0.007 | 1.69 | 0.000 | 2.698 |
| SPF_ceiling | spiny_lobster | 0.027 | 1.18 | 0.013 | 1.681 |
| SPF_ceiling | parrotfish_2 | 0.107 | 1.25 | 0.000 | 3.111 |
| SPF_ceiling | surgeonfishes | 0.067 | 1.32 | 0.000 | 2.785 |
| SPF_ceiling | queen_triggerfish | 0.000 | 2.03 | 0.000 | 2.703 |
| SPF_ceiling | grunts | 0.007 | 1.40 | 0.000 | 2.674 |
| SPF_ceiling | snappers_shallow | 0.000 | 2.19 | 0.000 | 2.835 |
| SPF_ceiling | groupers_shallow | 0.000 | 1.91 | 0.000 | 2.497 |
| SPF_ceiling | squirrelfishes | 0.167 | 0.80 | 0.000 | 2.996 |
| SPF_ceiling | goatfishes | 0.000 | 1.52 | 0.000 | 2.904 |
| SPF_ceiling | boxfishes | 0.367 | 0.71 | 0.013 | 2.193 |
| SPF_ceiling | angelfishes | 0.000 | 1.69 | 0.000 | 2.604 |
| SPF_ceiling | wrasses_hogfish | 0.007 | 1.60 | 0.000 | 2.631 |
| SPF_ceiling | porgies | 0.007 | 1.69 | 0.000 | 2.658 |
| SPF_ceiling_biased | spiny_lobster | 0.253 | 0.88 | 0.147 | 1.179 |
| SPF_ceiling_biased | parrotfish_2 | 0.107 | 1.24 | 0.000 | 3.108 |
| SPF_ceiling_biased | surgeonfishes | 0.067 | 1.32 | 0.000 | 2.783 |
| SPF_ceiling_biased | queen_triggerfish | 0.000 | 1.98 | 0.000 | 2.622 |
| SPF_ceiling_biased | grunts | 0.007 | 1.38 | 0.000 | 2.627 |
| SPF_ceiling_biased | snappers_shallow | 0.000 | 2.19 | 0.000 | 2.828 |
| SPF_ceiling_biased | groupers_shallow | 0.000 | 1.85 | 0.000 | 2.445 |
| SPF_ceiling_biased | squirrelfishes | 0.173 | 0.80 | 0.000 | 2.988 |
| SPF_ceiling_biased | goatfishes | 0.000 | 1.52 | 0.000 | 2.904 |
| SPF_ceiling_biased | boxfishes | 0.440 | 0.63 | 0.053 | 1.878 |
| SPF_ceiling_biased | angelfishes | 0.000 | 1.65 | 0.000 | 2.564 |
| SPF_ceiling_biased | wrasses_hogfish | 0.007 | 1.54 | 0.000 | 2.575 |
| SPF_ceiling_biased | porgies | 0.007 | 1.67 | 0.000 | 2.631 |
| CPUE_HCR | spiny_lobster | 0.133 | 1.15 | 0.040 | 1.481 |
| CPUE_HCR | parrotfish_2 | 0.107 | 1.25 | 0.000 | 3.114 |
| CPUE_HCR | surgeonfishes | 0.047 | 1.32 | 0.000 | 2.791 |
| CPUE_HCR | queen_triggerfish | 0.000 | 2.03 | 0.000 | 2.734 |
| CPUE_HCR | grunts | 0.007 | 1.43 | 0.000 | 2.693 |
| CPUE_HCR | snappers_shallow | 0.000 | 2.20 | 0.000 | 2.837 |
| CPUE_HCR | groupers_shallow | 0.000 | 1.96 | 0.000 | 2.526 |
| CPUE_HCR | squirrelfishes | 0.153 | 0.82 | 0.000 | 3.015 |
| CPUE_HCR | goatfishes | 0.000 | 1.52 | 0.000 | 2.904 |
| CPUE_HCR | boxfishes | 0.380 | 0.76 | 0.047 | 2.215 |
| CPUE_HCR | angelfishes | 0.000 | 1.72 | 0.000 | 2.584 |
| CPUE_HCR | wrasses_hogfish | 0.007 | 1.62 | 0.000 | 2.673 |
| CPUE_HCR | porgies | 0.007 | 1.68 | 0.000 | 2.659 |


![Figure (fig18). Closed-loop management strategy evaluation.](../../Projects/StThomas_Trap/output/figures/fig18_mse.png){width=100%}


## Ecosystem-level indicators

**Table. Ecosystem-overfishing indices (selected years).**

| year | ryther_p50 | ryther_p05 | ryther_p95 | fogarty_permil_p50 | fogarty_permil_p05 | fogarty_permil_p95 | ryther_status | fogarty_status |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 1,985 | 0.410 | 0.280 | 0.602 | 0.636 | 0.318 | 1.097 | below | caution |
| 1,995 | 0.428 | 0.295 | 0.625 | 0.653 | 0.327 | 1.176 | below | caution |
| 2,005 | 0.321 | 0.214 | 0.481 | 0.500 | 0.258 | 0.856 | below | caution |
| 2,015 | 0.171 | 0.110 | 0.257 | 0.274 | 0.134 | 0.445 | below | caution |
| 2,022 | 0.128 | 0.085 | 0.198 | 0.206 | 0.103 | 0.342 | below | below |
| 2,023 | 0.129 | 0.090 | 0.203 | 0.198 | 0.099 | 0.375 | below | below |
| 2,024 | 0.141 | 0.099 | 0.216 | 0.222 | 0.112 | 0.383 | below | caution |
| 2,045 | 0.139 | 0.090 | 0.245 | 0.207 | 0.122 | 0.476 | below | below |


![Figure (fig14). Ecosystem-overfishing indices.](../../Projects/StThomas_Trap/output/figures/fig14_eco_indices.png){width=100%}



# Discussion


## Interpretation of the St. Thomas results

**Spiny lobster is the binding constraint.** Expanded lobster landings (about 121,000 lb yr⁻¹) are close to both the SEDAR 91 MSY proxy (129,918 lb) and the model's median MMSY (148,800 lb). Lobster is landed by traps, divers and other gears, so it chokes all of them. Trap effort could rise by only 10–17% before the median lobster catch reaches MMSY, and in the less productive draws current effort is already above it. This is the opposite of the finfish picture and is the main management message of the case study.

**The finfish complexes are lightly exploited relative to survey-implied productivity.** Every calibrated finfish group is fished at under 20% of its median MMSY, at B/B_MSY of 1.3–3.4. For queen triggerfish, the only assessed finfish, the model's MMSY (209,000 lb) lies between the two published OFLs (193,378 and 283,918 lb). The independent survey anchor and the assessment therefore agree on scale for this stock. The finfish intervals are wide because survey biomass on the NCRMP hard-bottom frame must be expanded to the whole shelf. NCCOS maps only 165 km² of the 0–30 m band (456 km² from ETOPO), and the ETOPO depth bands include BVI waters. Mapping the shelf and calibrating NCRMP detectability would narrow these intervals more than any other step.

**ACLs set from landings are not yield limits.** The STT/STJ ACLs for the unassessed complexes are set from average landings. Model MMSY several times an ACL means only that landings, not production, set the ACL. It is not evidence that the ACL could be raised safely: the MMSYs for those complexes rest on survey expansion and detectability, which are the least certain inputs.

**Boxfishes expose a survey–landings conflict.** Boxfish landings (about 7,500 lb yr⁻¹ expanded) are large for their NCRMP biomass. To make those landings feasible, the calibration raises boxfish biomass well above the survey, and the held-out 2021 survey then falls far outside the predictive interval. Either boxfish landings include species or areas the survey misses, or NCRMP under-detects them.

**Queen triggerfish dynamics are not captured.** The model reproduces the level of nominal queen triggerfish CPUE but not its year-to-year changes (anomaly correlation −0.43). Nominal CPUE is fishery-dependent and probably hyperstable. A standardized STT/STJ CPUE, or more years of the visual survey, would test whether this is a model or a data problem.

**Theory still matters.** The per-recruit x on natural mortality gives yield fractions of 0.17–0.36, not Gulland's 0.5. St. Thomas/St. John TIP length compositions and growth data would improve every unit, not only the assessed ones. In the structural ensemble, the original Gulland form would more than double total focus MMSY, while the lobster conclusion (catch near MMSY) holds in all nine variants.

**Climate effects are large but uncertain.** Projected MMSY declines of about 20–30% under SSP5-8.5 come mainly from the thermal-performance curves. These are realized-niche curves, so their magnitudes are assumptions (Appendix B). They are tested by the `no_thermal` ensemble variant. The direction is robust.

**Management procedures.**

* A 25% trap reduction lowers lobster P(overfishing) from 0.21 to 0.11 by 2043–2045 and gives the lowest static risk in closed-loop simulation, at a cost of about 15% of focus-group catch.
* The SPF effort-ceiling rule raises focus catch by about 19% with no increase in fishing-attributable risk, but only if the assessment is unbiased. With a 50% optimistic assessment the risk rises to 0.19, mostly through lobster.
* Because lobster binds every gear, any effort increase for finfish needs a gear or area that does not take lobster, or a lobster-specific control.


## What the model can and cannot say

CaribTTM answers one question: **how much yield can each part of the St. Thomas/St. John food web sustain, given the energy its habitats produce and how that energy is shared?** Its strengths:

* **Absolute scale from energy, not catch history alone.** Primary production and transfer efficiency bound total yield independently of the landings record. NCRMP survey biomass, the assessments' MSY proxies and catch feasibility then set how it is shared. This is most valuable for the many unassessed complexes, where landings-only approaches cannot separate low productivity from low exploitation.
* **Explicit mechanisms for conditions that are changing.** Coral loss, warming, hurricanes, lionfish, *Sargassum*, nursery degradation and fishing on herbivores all enter through documented pathways. Their projected effects can be compared by scenario.
* **Consistency between the yield cap and the dynamics.** The x priors and production shapes come from the same per-recruit analysis. Status calls (B/B_MSY) and yield caps therefore rest on one theory.
* **Gear-level outputs.** Effort ceilings and choke groups translate group caps into the units a trap-fishery manager controls.

Its limitations are equally important:

* **Groups, not species.** Biomass pools cannot represent size structure, growth overfishing (except through the per-recruit priors), sex change in groupers and parrotfishes, or spawning-aggregation dynamics.
* **No functional responses.** Pools are shared by demand weight, not by predator–prey functional responses. Strong top-down effects such as predator release are represented only through bottom-up fishing feedback.
* **Absolute production rates are transferred.** Benthic NPP values come from other Caribbean (and, for the reef range, Indian Ocean) sites. Food-web fraction and TTE are not measured for St. Thomas/St. John. Together these set the overall scale, which the lobster MSY proxy pins only for lobster, and the NCRMP surveys only for the surveyed reef fishes.
* **Reconstructed fishery data.** Species composition before 2012 and the gear split of most finfish units are assumptions (the gear shares are carried over from St. Croix). The choke analysis is only as good as the species-by-gear landings it uses.
* **Spatial aggregation.** The shelf is one spatial unit, with habitats as compartments. The north and south shelves, the Hind Bank and Grammanik areas, the no-take areas and the shared shelf with Puerto Rico and the BVI are not spatially explicit.

## Relationship to assessments

CaribTTM does not replace single-species assessments.

* **For the assessed stocks**, it uses the lobster equilibrium MSY proxy as an anchor and compares queen triggerfish with its OFLs. It adds ecosystem context: how their productive capacity depends on habitat, temperature and competitors, and how it may change. OFLs are compared but not fitted, because an OFL is a catch at F_MSY given current biomass, not an equilibrium MSY.
* **For unassessed complexes**, it gives an energetically bounded estimate that can be compared with ACLs and, once data allow, with data-limited assessments.

The independent catch-only comparator shows where the energy budget and the catch history agree or disagree. Disagreement identifies which assumptions drive a result.

## Issues a CIE panel is likely to raise

The project's review-readiness and code-review documents (Appendix D) map anticipated critiques to responses. The most substantive are:

1. **Is the absolute scale credible?** The answer rests on:
   - the lobster MSY-proxy anchor, tested by leave-one-out;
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



The St. Thomas project (St. Thomas/St. John district) uses **public data** in place of almost all earlier placeholders: published landings, effort, expansion factors, survey biomass, assessment benchmarks and life history. This page records what was replaced, what remains assumed, and what is still needed. The spreadsheet `Projects/StThomas_Trap/data/input_inventory.xlsx` lists every input cell as available, partly available or still to gather.

The full list of requirements, with likely public and private sources for every FMP unit and the model's formal (Sobol') sensitivity to each source, is in **Data Requirements, Sources and Model Sensitivity**. Priorities below follow that analysis.

### A. Replaced with public data

| Input | Now from | Years |
|---|---|---|
| Lobster landings by gear | SEDAR91-DW-08 | 1975–2023 |
| Queen triggerfish landings and trips by gear | SEDAR80-WP-10 (Martinez-Rivera et al. 2022) Tables 3–5 | 2000–2019 |
| All-species landings and trips by gear | SEDAR80-WP-10 Tables 3–5 | 2000–2019 |
| Landings by FMP unit | NOAA ACL monitoring (historical Reef Fish FMP; St. Thomas and St. John FMP) | 2012–2024 |
| Reporting expansion factor | SEDAR80-RD17 (Valle-Esquivel & Díaz 2004), STT/STJ: 1.49 ± 32% | 1983–2002 |
| Fishery-independent biomass, 12 reef-fish units | NCRMP STT/STJ fish surveys, stratified estimator (NCEI archive) | 2013–2021 |
| Coral cover | NCRMP STT/STJ benthic surveys | 2017–2021 |
| Lionfish density | NCRMP STT/STJ fish surveys | 2013–2021 |
| No-take share of reef and pavement | NCRMP sample frame (VI Coral Reef NM; St. Thomas East End Reserves) | static |
| No-take share of deep hard bottom | Hind Bank Marine Conservation District, 41 km² (Nemeth 2005) | static |
| Assessment benchmark | Equilibrium MSY proxy: lobster 129,918 lb (SEDAR 91 STT/STJ, 2025). The QT OFLs are not at equilibrium and are used for comparison only | — |
| Trend and validation indices | QT standardized NCRMP index 2002–2019 (STT/STJ QT SAR Table 4); QT nominal CPUE 2000–2019; lobster nominal CPUE 1990–2023 | as listed |
| QT life history | STT/STJ QT SAR 2024 (M 0.18, K 0.15, L∞ 43 cm, L50 21.4 cm) | — |
| Lobster length–weight | SEDAR 91 STT/STJ SAR (female TIP fit, b = 2.138) | — |
| Pelagic NPP | PFEG MODIS/VIIRS NPP ensemble (API); checks the computed index | satellite era |

### B. Still assumed (flagged in `data_status`)

| # | Item | Current assumption | What would replace it | Priority (Sobol') |
|---|---|---|---|---|
| B1 | Survey detectability / availability | share of habitat use on the hard-bottom frame, CV 0.5 | paired visual–trap or video calibration; deep-shelf (30–100 m) surveys | **H** (survey factor ST 0.54 on total MMSY) |
| B2 | Biomass of lobster, conch, deepwater snappers, yellowtail, pelagics | Opitz (1996) priors | DPNR/UVI lobster and conch surveys; SEAMAP-C; deepwater snapper index | **H** for those units |
| B3 | Natural mortality and growth of unassessed units | FishBase (Then et al. 2015) | STT/STJ otolith ages (SEFSC); TIP lengths | **H** (M ST 0.18; x ST 0.16) |
| B4 | Landings by unit before 2012 (except lobster and QT) | all-species totals × 2012–2016 composition; 1983–1999 scaled from expansion-report totals | SEFSC Caribbean Commercial Landings by species (confidential) | **H** for shallow snappers and angelfish (ST 0.3) |
| B5 | Gear split of reef-fish landings (except lobster, QT) | expert shares carried over from the St. Croix case study | SEFSC CCL gear codes | M (choke-group allocation) |
| B6 | Groups outside the STT/STJ FMP after 2019 (boxfishes, goatfishes, squirrelfishes) | 2016–2019 mean | SEFSC CCL | L |
| B7 | Effort outside 2000–2019 | derived from landings per trip | DPNR/SEFSC trip reports | L |
| B8 | Trap selectivity | L50 15 cm TL | TIP length compositions; mesh studies | M |
| B9 | Benthic NPP, food-web fraction, transfer efficiency | literature values | St. Thomas/St. John metabolism and food-web studies | M (lobster, deepwater units) |
| B10 | St. Thomas East End Reserves no-take share; VI National Park treated as open | 0.3; 0 | GIS overlay of no-take zones | L |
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

2. The data pipeline is reproducible for every input that has a public source. For St. Thomas/St. John, this covers:
   * landings, effort and expansion factors published in SEDAR documents and NOAA ACL monitoring;
   * the NCRMP reef-fish surveys;
   * the environmental products.

   The public-only inputs are in `data/`. `data/input_inventory.xlsx` lists each input as available or still to gather (725 of 1,294 items). The runnable set with assumed values is in `data_assumed/`.

3. For St. Thomas/St. John with public data, spiny lobster is the binding constraint. Expanded landings are about 81% of its median MMSY and close to the SEDAR 91 MSY proxy, and lobster chokes every gear that lands it. The finfish complexes are lightly exploited. Queen triggerfish MMSY lies between the two published OFLs.

4. Recruitment variability conditioned on survey trends makes the model dynamic between years. With that realism, stock status should be judged against a dynamic unfished baseline rather than a fixed B_MSY.

5. Climate warming is the largest projected stressor. Open-access effort and optimistic assessments are the main avoidable risks, both acting mainly through lobster.

6. The highest-value data are detailed by FMP unit in *Data Requirements, Sources and Model Sensitivity*:
   * a habitat map of the whole 0–100 m shelf, and calibration of NCRMP detectability;
   * lobster and conch density surveys;
   * St. Thomas/St. John TIP lengths and growth, for natural mortality and selectivity;
   * confidential species-level landings by gear (SEFSC Caribbean Commercial Landings), to replace the pre-2012 composition reconstruction and the gear shares carried over from St. Croix;
   * GIS-based no-take shares for STEER and Virgin Islands National Park waters.



# References {-}



### Framework

* Karnauskas, M., Woodstock, M., Agar, J., Solis, D., Vandermeulen, R. (2026). US Caribbean Application of Alternate Assessment Methods: An integrated trophic frontier framework for managing U.S. Caribbean fisheries. SEDAR103-DW-20. SEDAR, North Charleston, SC. 19 pp.
* Karnauskas, M., et al. (2026). An integrated trophic frontier framework for managing U.S. Caribbean fisheries. Presentation, SEDAR 103 Data Workshop, August 17–21, 2026.
* Southeast Integrated Ecosystem Assessment Program (2025). Caribbean Ecosystem Status Report. NOAA Tech. Memo. NMFS-792. 61 p.
* Caribbean Fishery Management Council (2016). Puerto Rico Commercial Snapper Unit 2 Federal Permit Program: Scoping document. NMFS.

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

### St. Thomas/St. John assessments, benchmarks and monitoring

* Caribbean Fishery Management Council (2019). Comprehensive Fishery Management Plan for the St. Thomas and St. John Exclusive Economic Zone. Final rule: Federal Register 87(176), 13 Sep 2022.
* NOAA Fisheries. Annual Catch Limit Monitoring under the St. Thomas and St. John Fishery Management Plan (web page; ACLs and landings by stock complex 2020–2024; lists queen conch, Nassau grouper, goliath grouper and Parrotfish 1 as prohibited stocks in federal waters).
* NOAA Fisheries. Historical annual catch limit monitoring under the Reef Fish and Spiny Lobster Fishery Management Plans (web pages; St. Thomas/St. John landings by unit 2012–2019).
* SEDAR (2025). SEDAR 91 – U.S. Caribbean Spiny Lobster, St. Thomas and St. John: Final Stock Assessment Report. SEDAR, North Charleston, SC. *(Table 8.4: MSY proxy at SPR30% 58.93 t; female TIP length–weight W = 4.90×10⁻⁵ L^2.138; L50 91–92 mm CL)*
* SEDAR (2025). SEDAR91-DW-08. Commercial landings of Caribbean spiny lobster in St. Thomas and St. John. *(landings, trips and gear 1975–2023)*
* SEDAR (2024). SEDAR 80 – U.S. Caribbean Queen Triggerfish, Saint Thomas and Saint John: Final Stock Assessment Report. SEDAR, North Charleston, SC.
* SEFSC (2024). St. Thomas and St. John Queen Triggerfish Stock Assessment Report (SAR), presented to the CFMC SSC, April 2024. *(M 0.18, K 0.15, L∞ 43 cm, L50 21.4 cm; Table 4 NCRMP index 2002–2019; Table 10 OFL projections)*
* Caribbean Fishery Management Council SSC (2024). April 2024 meeting summary. *(queen triggerfish ABC, STT/STJ)*
* Martinez-Rivera, S., et al. (2022). Commercial fishery landings of queen triggerfish (*Balistes vetula*) in the United States Caribbean, 1983–2019 (draft). SEDAR80-WP-10. SEDAR, North Charleston, SC. *(STT/STJ total and QT landings and trips by gear 2000–2019, Tables 3–5)*
* Valle-Esquivel, M., Díaz, G. A. (2004). Preliminary estimation of reported landings, expansion factors and expanded landings for the commercial fisheries of the United States Virgin Islands. SEDAR80-RD17. *(STT/STJ reported and expanded landings 1974–2002, Table 21)*
* SEDAR (2025). SEDAR 84 – U.S. Caribbean Yellowtail Snapper, Puerto Rico and St. Thomas/St. John.
* NOAA NCRMP (2014–2023). National Coral Reef Monitoring Program: USVI reef fish and benthic surveys, St. Thomas and St. John (region STTSTJ) 2013, 2015, 2017, 2019, 2021. NOAA NCEI archive.
* NOAA NCCOS (2001). Benthic Habitat Maps of the U.S. Virgin Islands, prepared by visual interpretation from remote sensing imagery collected by NOAA, 1999.
* Nemeth, R. S. (2005). Population characteristics of a recovering US Virgin Islands red hind spawning aggregation following protection. Mar. Ecol. Prog. Ser. 286: 81–97. *(Hind Bank Marine Conservation District, 41 km², no-take since 1999)*
* Smith, T. B., Blondeau, J., Nemeth, R. S., Pittman, S. J., Calnan, J. M., Kadison, E., Gass, J. (2010). Benthic structure and cryptic mortality in a Caribbean mesophotic coral reef bank system, the Hind Bank Marine Conservation District, U.S. Virgin Islands. Coral Reefs 29: 289–308.
* NOAA National Coral Reef Monitoring Program (NCRMP). Status of coral reefs in the U.S. Virgin Islands.
* NOAA Coral Reef Watch. Degree Heating Week products.
* Antoni (2017), on queen triggerfish genetic connectivity, as cited in the U.S. Caribbean QT SARs (SEFSC 2024). *(full reference not verified here; supports open recruitment for QT)*

### St. Croix and regional sources still used

* SEDAR (2007). SEDAR 14 Stock Assessment Report: Caribbean Queen Conch. SEDAR, North Charleston, SC. *(St. Croix growth from Berg 1976; meat weight–length; natural mortality; used for queen conch, an unharvested group in STT/STJ)*
* Appeldoorn, R. S. (1988). Ontogenetic changes in natural mortality rate of queen conch, *Strombus gigas* (Mollusca: Mesogastropoda). Fish. Res. 6: 363–378.
* Doerr, J. C., Hill, R. L. (2018). Spatial distribution, density, and habitat associations of queen conch *Strombus gigas* in St. Croix, US Virgin Islands. Mar. Ecol. Prog. Ser. 594: 119–133. *(not used: covers northeastern St. Croix only)*
* SEDAR (2019). SEDAR 57 – Caribbean Spiny Lobster. SEDAR, North Charleston, SC. *(natural mortality 0.34)*
* SEDAR (2022). SEDAR80-WP-08. Fishery-independent reef fish visual survey population density and length composition for queen triggerfish in the U.S. Caribbean.
* Expert gear shares of reef-fish landings by species group were developed for the earlier St. Croix configuration and are carried over as an assumption (`data-raw/public_fishery/expert_gear_shares.csv`).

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
* Collie, J. S., Botsford, L. W., Hastings, A., et al. (2016). Ecosystem models for fisheries management: finding the sweet spot. Fish Fish. 17: 101–125.
* Courchamp, F., Berec, L., Gascoigne, J. (2008). Allee Effects in Ecology and Conservation. Oxford University Press.
* Fox, W. W. (1970). An exponential surplus-yield model for optimizing exploited fish populations. Trans. Am. Fish. Soc. 99: 80–88.
* Iverson, R. L. (1990). Control of marine fish production. Limnol. Oceanogr. 35: 1593–1604.
* Maunder, M. N. (2003). Is it time to discard the Schaefer model from the stock assessment scientist's toolbox? Fish. Res. 61: 145–149.
* Plagányi, É. E., Punt, A. E., Hillary, R., et al. (2014). Multispecies fisheries management and conservation: tactical applications using models of intermediate complexity. Fish Fish. 15: 1–22.
* Ryther, J. H. (1969). Photosynthesis and fish production in the sea. Science 166: 72–76.
* Stevens, M. H., Smith, S. G., Ault, J. S. (2019). Life history demographic parameter synthesis for exploited Florida and Caribbean coral reef fishes. Fish Fish. 20: 1196–1217.
* SEDAR stock assessment reports used for published reference points (South Atlantic): SEDAR 10 update (2014, gag), SEDAR 19 (2010, red grouper), SEDAR 32 (2013, blueline tilefish), SEDAR 36 (2013, snowy grouper), SEDAR 55 (2018, vermilion snapper), SEDAR 60 (2020, red porgy), SEDAR 66 (2021, tilefish), SEDAR 68 OA (2022, scamp), SEDAR 73 (2021, red snapper), SEDAR 76 (2023, black sea bass), SEDAR 78 (2022, Spanish mackerel). SEDAR, North Charleston, SC (sedarweb.org); tables listed in docs/figures/theory/published_reference_points.csv.
* Ricard, D., Minto, C., Jensen, O.P., Baum, J.K. (2012). Examining the knowledge base and status of commercially exploited marine species with the RAM Legacy Stock Assessment Database. Fish and Fisheries 13: 380–398. *(RAM Legacy v4.61, Zenodo 7814638: U.S. reference points in Model Theory Figure T6)*
* SEDAR U.S. Gulf of America and U.S. Caribbean stock assessment reports used for Model Theory Figure T5 (report titles use "Gulf of Mexico", the name at publication): SEDAR 57 (2019), 67 (2020), 70 (2020), 72 (2021), 68 OA Gulf (2022), 75 (2022), 80 (2022), 85 (2023), 88 (2025). Table numbers and links: `docs/figures/theory/published_reference_points_gulf_caribbean.csv`.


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



This register lists every assumption in CaribTTM and the St. Thomas case study (St. Thomas/St. John district). Each row gives:

* the value or form used;
* its **basis** (a citation where one exists, or "expert judgement");
* its **type**;
* how its influence is **tested** and what would **replace** it.

Each input row also carries its own `data_status` and `reference` columns in `Projects/StThomas_Trap/data/` (see St. Thomas Input Values).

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

### B. Fishery and observation processes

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

### C. Calibration and statistics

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


# Appendix C. Complete St. Thomas input tables {-}

The tables below are generated from `Projects/StThomas_Trap/data/` and are the inputs used for the results in Section 10.



Generated by `docs/build_input_tables.R` from `Projects/StThomas_Trap/data_assumed/` (the complete run set; `data/` holds the public values only). Do not edit by hand.
Values flagged `PLACEHOLDER` must be replaced with real data before management use.

### settings.csv

| key | value | notes |
| --- | --- | --- |
| project_name | St. Thomas trap fishery case study | Shown in outputs |
| hist_start | 1983 | First historical year: SEDAR80-RD17 reported totals for St. Thomas/St. John from 1974; WP-10 logbook series 2000-2019; public satellite SST from 1981 (Pathfinder) / 1985 (CRW) |
| hist_end | 2024 | Last historical year; reference points use the final ref_years |
| proj_end | 2045 | Final projection year (effort-driven) |
| ref_years | 3 | Years averaged for reference points (2022-2024) |
| substeps | 12 | Monthly Euler steps for biomass dynamics |
| c_to_ww | 9 | g wet weight per g C (Pauly & Christensen 1995) |
| c_to_ww_cv | 0.1 | ASSUMPTION: 10% uncertainty on the C:WW conversion |
| n_draws | 6000 | Monte Carlo draws per sampling round (prior + adaptive rounds) |
| seed | 103 | Random seed (SEDAR 103) |
| diet_concentration | 40 | Dirichlet concentration for diet uncertainty |
| catch_expansion | 1.49 | Mean St. Thomas/St. John expansion factor EF1 1983-2002 = 1.49 (SEDAR80-RD17 Table 21; EF1 understates non-reporting) |
| catch_expansion_cv | 0.32 | CV of annual EF1 1983-2002, St. Thomas/St. John (SEDAR80-RD17) |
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
| domain_lon_min | -65.10 | St. Thomas/St. John shelf bounding box (west; excludes the Puerto Rico shelf) |
| domain_lon_max | -64.62 | St. Thomas/St. John shelf bounding box (east; St. John east end) |
| domain_lat_min | 18.15 | St. Thomas/St. John shelf bounding box (south; includes Hind Bank MCD and Grammanik Bank) |
| domain_lat_max | 18.45 | St. Thomas/St. John shelf bounding box (north) |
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
| sir_feasibility_groups | trap | Calibration covers the trap fishery (trap-relevant groups and assessed stocks). Queen conch is not in the St. Thomas/St. John FMP (federal harvest closed) and has no published landings series for the district |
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
| eu_safe | 0.6 | safe energy-utilization threshold |
| eu_caution | 0.9 | caution energy-utilization threshold |
| use_acquired_disturbances | TRUE | controls merging acquired disturbances |
| process_allee | FALSE | Optional process (off): depensation below a critical biomass (queen conch). Threshold has no local estimate; see R/processes.R |
| process_open_recruitment | FALSE | Optional process (off): recruitment imported from outside St. Thomas/St. John (lobster, queen triggerfish). Share cannot be measured locally |
| process_nursery | FALSE | Optional process (off): capacity tied to nursery-habitat area x quality. Dependence strengths are expert values |
| process_habitat_refuge | FALSE | Optional process (off): capacity tied to coral cover. Exponents are expert values; reference cover unsourced |
| process_coral_dynamics | FALSE | Optional process (off): coral cover growth, bleaching and disease. Growth and bleaching mortality are expert values |
| process_herbivory_feedback | FALSE | Optional process (off): coral growth scaled by herbivore grazing (needs process_coral_dynamics). Placeholder elasticity |
| process_ghost_fishing | FALSE | Optional process (off): mortality from lost traps. Lost-trap catch rate and decay are placeholders |
| process_disturbances | FALSE | Optional process (off): hurricane losses to production, habitat and effort. Event timing is documented (HURDAT2) but loss magnitudes are placeholders |
| process_immigration | FALSE | Optional process (off): fixed biomass immigration (pelagics 25 t/yr). No source |
| process_error | FALSE | Optional process (off): extra white-noise process error (process_sd). AR(1) recruitment deviations (Thorson et al. 2014) carry inter-annual variability |
| process_placeholder_env | FALSE | Optional process (off): environmental responses with placeholder magnitudes (lionfish, Sargassum, pelagic NPP index) |

### habitats.csv

| habitat | type | area_km2 | area_cv | npp_value | npp_unit | npp_cv | food_web_fraction | food_web_fraction_cv | tte | tte_cv | quality_model | quality_covariate | quality_ref | init_quality | p1_quality_elasticity | npp_covariate | closed_fraction | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| coral_reef | benthic |  |  | 1500 | t_C_km2_yr | 0.5 | 0.35 | 0.3 | 0.15 | 0.2 | coral | coral_cover | 0.08 | 0.14 | 0 |  | 0.073 | area from NCCOS API; NPP published; closed_fraction derived: NCRMP STT/STJ frame (VI Coral Reef NM no-take, data; STEER no-take share 0.3 and VI National Park 0 = ASSUMPTION) | NPP: Caribbean reef net production 986-4108 t C (Adey & Steneck 1985, measured at St. Croix); 1200-3000 for Indian Ocean reefs (Nair & Pillai 1972) |
| colonized_pavement | benthic |  |  | 181 | mmol_O2_m2_d | 0.4 | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.043 | area from NCCOS API; NPP published; closed_fraction derived: NCRMP STT/STJ frame (VI Coral Reef NM no-take, data; STEER no-take share 0.3 and VI National Park 0 = ASSUMPTION) | Turf/macroalgae-dominated hardbottom; lagoon-wide Pn 181 +/- 28 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| seagrass | benthic |  |  | 4.2 | g_DW_m2_d | 0.5 | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | light_seagrass | 0.1 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Thalassia production 4.2 g DW m-2 d-1, annual mean of 3.9-4.9 (Juman 2005a, Tobago; nutrient-enriched lagoon, so the high end of the CARICOMP range - ASSUMPTION that it applies to St. Thomas/St. John; CV 0.5); CARICOMP <200->2000 g DW m-2 yr-1 (van Tussenbroek et al. 2014); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| macroalgae | benthic |  |  | 582 | mmol_O2_m2_d | 0.5 | 0.25 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | light_macroalgae | 0.15 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Caribbean macroalgal beds Pn 582 mmol O2 m-2 d-1 (Wanders 1976 via Naumann et al. 2013); annual NPP index from bottom light (OC-CCI Kd490; build_light_index.R; depth ASSUMPTION) |
| sand | benthic |  |  | 7 | mmol_O2_m2_d | 0.6 | 0.5 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.2 | area from NCCOS API; NPP published; closed_fraction PLACEHOLDER (approximate VI Coral Reef NM + STEER no-take share; replace with GIS overlay) | Microphytobenthos Pn 7 +/- 4 mmol O2 m-2 d-1 (Naumann et al. 2013) |
| mangrove | benthic |  |  | 400 | mmol_O2_m2_d | 0.3 | 0.2 | 0.4 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0 | area from NCCOS API; NPP published | Caribbean mangrove Pn 400 +/- 83 mmol O2 m-2 d-1 (Gattuso et al. 1998); food_web_fraction = litter export |
| deep_hardbottom | benthic |  |  |  |  |  | 0.35 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 |  | 0.052 | API: area from ETOPO 30-100 m; NPP light-limited from Kd490 + PAR; closed_fraction derived: Hind Bank Marine Conservation District (no-take since 1999, 41 km2; Nemeth 2005, Smith et al. 2010) / 30-100 m shelf area (assumes the MCD lies in that band). Grammanik Bank seasonal closure (Feb-Apr) not counted | Mesophotic hardbottom 30-100 m (incl. Hind Bank MCD and Grammanik Bank). NPP = colonized pavement NPP scaled by light at depth (Morel et al. 2007 KdPAR; tanh P-I curve) |
| pelagic | pelagic | 1500 | 0.2 |  | g_C_m2_yr |  | 0.4 | 0.3 | 0.15 | 0.2 | none |  | 1 | 1 | 0 | npp_pelagic_index | 0 | area PLACEHOLDER (shelf + 10 km buffer); NPP API: satellite NPP ensemble (MODIS VGPM + VIIRS SNPP/NOAA-20, PFEG ERDDAP) | Domain mean of the pre-computed satellite NPP ensemble (102 g C m-2 yr-1, CV 0.21); SEDAR103-DW-20 regional value 85 lies within the range; annual index from VGPM/Eppley-VGPM |

### groups.csv

| group | fmp_complex | guild | group_type | include | harvest_allowed | trap_relevant | data_tier | pb | pb_cv | x_msy | x_msy_cv | partition_method | partition_value | partition_cv | B0_fixed_t | B0_fixed_cv | init_depletion | init_depletion_cv | refuge_dependence | immigration_t | process_sd | energy_density_kJ_g | open_recruitment | open_recruitment_cv | recruit_covariate | nursery_habitat | nursery_dependence | data_status | reference | m_nat | m_nat_cv | bmsy_k | landings_conversion | landings_conversion_cv | landings_conversion_from | allee_threshold | allee_threshold_cv |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | Spiny lobster | Invertivores | fmp | TRUE | TRUE | TRUE | 1 | 1 | 0.2 | 0.356 | 0.2 | biomass | 3.27 | 0.5 |  |  | 0.5 | 0.25 | 0.5 | 0 | 0.05 | 4.5 | 0.8 | 0.25 | none | macroalgae;seagrass | 0.3 | derived: Opitz (1996) balanced model; nursery_dependence PLACEHOLDER; open_recruitment PLACEHOLDER magnitude; x_msy/M derived (life-history) | Opitz 1996 Table 3.22 Lobsters (B 3.27 g/m2, P/B 1.0); SEDAR 57/91 M 0.34; SEDAR 91 St. Thomas/St. John L50 91-92 mm CL and STT/STJ TIP female length-weight (b 2.138); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); open recruitment 0.8 (larval supply largely from upstream; Kough, Paris & Butler 2013); x blends per-recruit h=0.99 (open) and h=0.75 (local); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.34 | 0.2 | 0.339 |  |  |  |  |  |
| queen_conch | Queen conch | Herbivores | fmp | TRUE | FALSE | FALSE | 2 | 0.6 | 0.25 | 0.281 | 0.22 | biomass | 3 | 1 |  |  | 0.4 | 0.3 | 0 | 0 | 0.05 | 4 |  |  |  | seagrass | 0.5 | derived: SEDAR 14 life history and meat-weight conversion; no conch survey anchor for STT/STJ; Allee threshold and maturity length ASSUMPTION; nursery_dependence PLACEHOLDER; harvest prohibited in STT/STJ federal waters (NOAA Fisheries ACL monitoring page, St. Thomas and St. John FMP) | Per-recruit x and B_MSY/B0 from SEDAR 14 St. Croix growth (L_inf 241.7 mm, K 0.42; Berg 1976), meat weight log10(MW)=-1.510+2.804 log10(L), M 0.4 (adult M 0.52 at 4.25 yr, Appeldoorn 1988b), legal size 22.9 cm, maturity ~22 cm; landings x1.5 from 2004 (cleaned -> uncleaned meat, SEDAR 14); depensation threshold 0.2 K (mating ceases < ~50 adults/ha, Stoner & Ray-Culp 2000) | 0.4 | 0.35 | 0.415 | 1.5 | 0.15 | 2004 | 0.2 | 0.5 |
| parrotfish_1 | Parrotfish 1 (blue midnight rainbow) | Herbivores | fmp | TRUE | FALSE | TRUE | 3 | 0.36 | 0.25 | 0.179 | 0.2 | biomass | 18 | 0.5 |  |  | 0.8 | 0.15 | 0.5 | 0 | 0.05 | 4.5 |  |  |  | mangrove;seagrass | 0.4 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 75.31 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.38, FishBase M_Then 0.34); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 3 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.339 | 0.361 | 0.346 |  |  |  |  |  |
| parrotfish_2 | Parrotfish 2 | Herbivores | fmp | TRUE | TRUE | TRUE | 2 | 0.926 | 0.25 | 0.226 | 0.29 | biomass | 7.62 | 0.5 |  |  | 0.6 | 0.25 | 0.5 | 0 | 0.05 | 4.5 |  |  |  | seagrass | 0.2 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 31.93 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.05, FishBase M_Then 0.82); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 11 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.73 | 0.512 | 0.328 |  |  |  |  |  |
| surgeonfishes | Surgeonfish | Herbivores | fmp | TRUE | TRUE | TRUE | 3 | 0.79 | 0.25 | 0.215 | 0.28 | biomass | 2.94 | 0.5 |  |  | 0.7 | 0.2 | 0.4 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 12.30 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.71, FishBase M_Then 0.88); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 6 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.78 | 0.955 | 0.355 |  |  |  |  |  |
| queen_triggerfish | Triggerfish (queen triggerfish) | Invertivores | fmp | TRUE | TRUE | TRUE | 1 | 0.442 | 0.31 | 0.259 | 0.2 | biomass | 0.219 | 0.5 |  |  | 0.6 | 0.25 | 0.3 | 0 | 0.05 | 4.5 | 0.5 | 0.4 | none |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history); open_recruitment PLACEHOLDER magnitude | Opitz 1996 Table 3.6 (raw 0.92 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.60, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; M, growth, maturity from the St. Thomas and St. John QT SAR (SEFSC 2024; same values as St. Croix); open recruitment 0.5 (regional connectivity, Antoni 2017; SAR steepness 0.99) | 0.18 | 0.2 | 0.336 |  |  |  |  |  |
| grunts | Grunts | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.677 | 0.39 | 0.219 | 0.2 | biomass | 6.4 | 0.5 |  |  | 0.6 | 0.2 | 0.6 | 0 | 0.05 | 4.5 |  |  |  | seagrass;mangrove | 0.5 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 26.80 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.46); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 10 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.4 | 0.354 | 0.36 |  |  |  |  |  |
| snappers_shallow | Snapper 3 (lane gray mutton schoolmaster) | Mesopredators | fmp | TRUE | TRUE | TRUE | 3 | 0.378 | 0.53 | 0.176 | 0.2 | biomass | 6.04 | 0.5 |  |  | 0.5 | 0.25 | 0.5 | 0 | 0.05 | 5 |  |  |  | mangrove;seagrass | 0.4 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.32 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.22); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 14 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.206 | 0.5 | 0.355 |  |  |  |  |  |
| yellowtail_snapper | Snapper 4 (yellowtail) | Mesopredators | fmp | TRUE | TRUE | FALSE | 2 | 0.414 | 0.44 | 0.254 | 0.2 | biomass | 6.04 | 0.5 |  |  | 0.6 | 0.25 | 0.3 | 0 | 0.05 | 5 |  |  |  | seagrass | 0.3 | derived: Opitz (1996) VI species biomass x mass-balance factor; nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 25.33 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.64, FishBase M_Then 0.27); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.268 | 0.3 | 0.348 |  |  |  |  |  |
| snappers_deep | Snapper 1 & 2 (deepwater) | Piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.402 | 0.25 | 0.268 | 0.2 | biomass | 2 | 1 |  |  | 0.5 | 0.25 | 0.1 | 0 | 0.05 | 5 |  |  |  |  |  | PLACEHOLDER; prior re-centred by catch-feasibility check; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Hook-and-line fishery; minor trap bycatch; P/B = geomean(Opitz 0.40, FishBase M_Then 0.40); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 9 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.374 | 0.402 | 0.342 |  |  |  |  |  |
| groupers_shallow | Groupers (red hind coney graysby) | Piscivores | fmp | TRUE | TRUE | TRUE | 2 | 0.314 | 0.38 | 0.173 | 0.2 | biomass | 2.08 | 0.5 |  |  | 0.4 | 0.25 | 0.7 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 8.72 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.46, FishBase M_Then 0.21); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 19 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.236 | 0.311 | 0.351 |  |  |  |  |  |
| squirrelfishes | Squirrelfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 1.03 | 0.25 | 0.273 | 0.32 | biomass | 0.666 | 0.5 |  |  | 0.7 | 0.2 | 0.6 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.79 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.90, FishBase M_Then 1.19); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.973 | 0.3 | 0.319 |  |  |  |  |  |
| goatfishes | Goatfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.699 | 0.36 | 0.213 | 0.2 | biomass | 0.528 | 0.5 |  |  | 0.7 | 0.2 | 0.2 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 2.21 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.49); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0; m_nat_cv derived: lognormal CV of 3 species-level M estimates (reported M, Then et al. 2015 tmax- and growth-based) in data-raw/life_history/secondary_traits_by_species.csv | 0.541 | 0.426 | 0.344 |  |  |  |  |  |
| boxfishes | Boxfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.8 | 0.25 | 0.219 | 0.4 | biomass | 0.708 | 0.5 |  |  | 0.7 | 0.2 | 0.2 | 0 | 0.05 | 4 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/bmsy_k ASSUMPTION (median of other groups); m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.6 (raw 2.97 g/m2) x 0.239 (Table 3.22 balance); x_msy: median per-recruit prior of other groups (no FishBase growth data) | 0.8 | 0.3 | 0.348 |  |  |  |  |  |
| angelfishes | Angelfish | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.411 | 0.53 | 0.191 | 0.2 | biomass | 3.54 | 0.5 |  |  | 0.7 | 0.2 | 0.5 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 14.85 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.70, FishBase M_Then 0.24); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.284 | 0.3 | 0.362 |  |  |  |  |  |
| wrasses_hogfish | Wrasses (hogfish) | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.515 | 0.44 | 0.196 | 0.2 | biomass | 0.0475 | 1 |  |  | 0.5 | 0.25 | 0.3 | 0 | 0.05 | 4.5 |  |  |  | seagrass | 0.2 | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); nursery_dependence PLACEHOLDER; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.20 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.33); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); nursery dependence expert-informed (Nagelkerken et al. 2002; Mumby et al. 2004; Adams et al. 2006) - PLACEHOLDER magnitude; bmsy_k = per-recruit B_MSY/B0 | 0.284 | 0.3 | 0.356 |  |  |  |  |  |
| jacks | Jacks | Piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.481 | 0.73 | 0.259 | 0.2 | biomass | 7.89 | 0.5 |  |  | 0.6 | 0.25 | 0 | 0 | 0.05 | 5.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 33.05 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 1.00, FishBase M_Then 0.23); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.275 | 0.3 | 0.378 |  |  |  |  |  |
| porgies | Porgies | Invertivores | fmp | TRUE | TRUE | TRUE | 3 | 0.527 | 0.42 | 0.202 | 0.2 | biomass | 0.0612 | 1 |  |  | 0.7 | 0.2 | 0.1 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) VI species biomass x mass-balance factor; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Opitz 1996 Table 3.6 (raw 0.26 g/m2) x 0.239 (Table 3.22 balance); P/B = geomean(Opitz 0.80, FishBase M_Then 0.35); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.334 | 0.3 | 0.356 |  |  |  |  |  |
| pelagics | Pelagics (dolphinfish wahoo) | Pelagic piscivores | fmp | TRUE | TRUE | FALSE | 3 | 0.841 | 0.58 | 0.309 | 0.22 | biomass | 0.3 | 1 |  |  | 0.7 | 0.2 | 0 | 25 | 0.05 | 6 |  |  |  |  |  | PLACEHOLDER; wide prior (floor-density or no direct data); x_msy/M derived (life-history) | Highly migratory; immigration term represents regional supply (Greater Caribbean model); P/B = geomean(Opitz 1.50, FishBase M_Then 0.47); x_msy, M: per-recruit life-history prior (data-raw/build_life_history_priors.R); bmsy_k = per-recruit B_MSY/B0 | 0.438 | 0.3 | 0.29 |  |  |  |  |  |
| zooplankton |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 40 | 0.3 | 0.5 | 0.1 | biomass | 32 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 40 | 0.3 | 0.5 |  |  |  |  |  |
| benthic_grazers |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.26 | 0.3 | 0.5 | 0.1 | biomass | 209 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 1.26 | 0.3 | 0.5 |  |  |  |  |  |
| benthic_detritivores_filter |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.74 | 0.3 | 0.5 | 0.1 | biomass | 1160 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 3 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 1.74 | 0.3 | 0.5 |  |  |  |  |  |
| small_reef_fish |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 2.02 | 0.3 | 0.5 | 0.1 | biomass | 12 | 0.5 |  |  | 0.95 | 0.03 | 0.5 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 2.02 | 0.3 | 0.5 |  |  |  |  |  |
| small_pelagics |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 3.2 | 0.3 | 0.5 | 0.1 | biomass | 14.6 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 3.2 | 0.3 | 0.5 |  |  |  |  |  |
| other_reef_predators |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 0.38 | 0.3 | 0.5 | 0.1 | biomass | 2.52 | 0.5 |  |  | 0.95 | 0.03 | 0.3 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 0.38 | 0.3 | 0.5 |  |  |  |  |  |
| sharks_apex |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 0.298 | 0.3 | 0.5 | 0.1 | biomass | 0.714 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 0.298 | 0.3 | 0.5 |  |  |  |  |  |
| benthic_predatory_inverts |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.39 | 0.3 | 0.5 | 0.1 | biomass | 62.4 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 1.39 | 0.3 | 0.5 |  |  |  |  |  |
| other_invertivore_fishes |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.2 | 0.3 | 0.5 | 0.1 | biomass | 8 | 0.5 |  |  | 0.95 | 0.03 | 0.2 | 0 | 0.05 | 4.5 |  |  |  |  |  | ASSUMPTION (no matched Opitz group; wide prior); m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Pufferfishes, mojarras, small wrasses, flounders (non-FMP). B = 8 t/km2 and P/B = 1.2 are assumed values within the range of Opitz (1996) small invertivore fish groups; partition CV 0.5 | 1.2 | 0.3 | 0.5 |  |  |  |  |  |
| squids_pelagic_predators |  | Non-fishery | nonfishery | TRUE | FALSE | FALSE | 3 | 1.3 | 0.3 | 0.5 | 0.1 | biomass | 1.5 | 0.5 |  |  | 0.95 | 0.03 | 0 | 0 | 0.05 | 4.5 |  |  |  |  |  | derived: Opitz (1996) balanced model; m_nat = pb (P/B = Z = M for an unfished group; Allen 1971) | Opitz 1996 Table 3.22 (biomass-weighted P/B of matched groups) | 1.3 | 0.3 | 0.5 |  |  |  |  |  |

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
| pelagics | npp_pelagic_index | loglinear | K | 1.024 | 0.5 | 0.5 |  |  |  | PLACEHOLDER; baseline derived: 1983-2024 mean of npp_pelagic_index | Example: pelagic forage availability |
| angelfishes | sst | thermal_performance | production | 27.643 |  | 0 | 27.028 | 2.04 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.0/27.0/28.1 degC; width = (max-min)/2 |
| boxfishes | sst | thermal_performance | production | 27.643 |  | 0 | 25.749 | 2.53 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.9/25.7/28.0 degC; width = (max-min)/2 |
| goatfishes | sst | thermal_performance | production | 27.643 |  | 0 | 26.554 | 2.37 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.3/26.6/28.0 degC; width = (max-min)/2 |
| groupers_shallow | sst | thermal_performance | production | 27.643 |  | 0 | 27.018 | 1.76 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.5/27.0/28.0 degC; width = (max-min)/2 |
| grunts | sst | thermal_performance | production | 27.643 |  | 0 | 26.909 | 1.55 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.9/26.9/28.0 degC; width = (max-min)/2 |
| jacks | sst | thermal_performance | production | 27.643 |  | 0 | 26.79 | 2.44 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.1/26.8/28.0 degC; width = (max-min)/2 |
| parrotfish_1 | sst | thermal_performance | production | 27.643 |  | 0 | 27.3 | 2.2 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.7/27.3/28.1 degC; width = (max-min)/2 |
| parrotfish_2 | sst | thermal_performance | production | 27.643 |  | 0 | 27.447 | 1.03 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 26.2/27.4/28.2 degC; width = (max-min)/2 |
| pelagics | sst | thermal_performance | production | 27.643 |  | 0 | 26.05 | 5.1 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 18.1/26.1/28.4 degC; width = (max-min)/2 |
| porgies | sst | thermal_performance | production | 27.643 |  | 0 | 26.381 | 2.47 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.9/26.4/27.9 degC; width = (max-min)/2 |
| queen_triggerfish | sst | thermal_performance | production | 27.643 |  | 0 | 25.9 | 2.75 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.5/25.9/28.0 degC; width = (max-min)/2 |
| snappers_shallow | sst | thermal_performance | production | 27.643 |  | 0 | 25.938 | 2.72 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 22.4/25.9/27.8 degC; width = (max-min)/2 |
| squirrelfishes | sst | thermal_performance | production | 27.643 |  | 0 | 27.262 | 2.11 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.9/27.3/28.1 degC; width = (max-min)/2 |
| surgeonfishes | sst | thermal_performance | production | 27.643 |  | 0 | 27.22 | 1.96 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 24.1/27.2/28.1 degC; width = (max-min)/2 |
| wrasses_hogfish | sst | thermal_performance | production | 27.643 |  | 0 | 26.8 | 2.16 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 23.7/26.8/28.0 degC; width = (max-min)/2 |
| yellowtail_snapper | sst | thermal_performance | production | 27.643 |  | 0 | 25.9 | 3.1 |  | derived: FishBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via FishBase v24.07) TempPref min/mean/max = 21.7/25.9/27.9 degC; width = (max-min)/2 |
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
| spiny_lobster | sst | thermal_performance | production | 27.643 |  | 0 | 26.7 | 2.15 |  | derived: SeaLifeBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via SeaLifeBase v24.07, SpecCode 26102) TempPref min/mean/max = 23.7/26.7/28.0 degC; width = (max-min)/2 |
| queen_conch | sst | thermal_performance | production | 27.643 |  | 0 | 27 | 1.35 |  | derived: SeaLifeBase/AquaMaps temperature preference; baseline derived: 1983-2024 mean of sst | AquaMaps (via SeaLifeBase v24.07, SpecCode 2799) TempPref min/mean/max = 25.3/27.0/28.0 degC; width = (max-min)/2 |

### disturbances.csv

| year | event | intensity | habitat | p1_loss | quality_loss | half_life_yr | gear | effort_loss | effort_half_life_yr | group | production_loss | data_status | notes | intensity_cv |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
|  | major_hurricane | 1 | coral_reef;colonized_pavement;seagrass;macroalgae;mangrove | 0.25 | 0.15 | 2 | trap | 0.6 | 1.5 | spiny_lobster | 0.2 | template | Template used by scenarios (year supplied by scenario) | 0.2 |
|  | major_hurricane_other_gears | 1 | none | 0 | 0 | 1 | dive;hook_line;other | 0.3 | 1 |  | 0 | template | Template used by scenarios | 0.2 |

### benchmarks.csv

| group | metric | value_lb | basis | use_in_sir | sir_cv | year | data_status | reference |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| spiny_lobster | MSY_proxy | 129918 | model | TRUE | 0.25 | 2023 | published | SEDAR 91 St. Thomas/St. John SAR (2025) Table 8.4: base-model MSY proxy (SPR30%) 58.93 t, SD 5.68 t; lb whole weight |
| spiny_lobster | ACL | 133207 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| queen_triggerfish | OFL | 283918 | model | FALSE |  | 2024 | published | STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model (M x1.0, initial catch x1.0) |
| queen_triggerfish | OFL | 193378 | model | FALSE |  | 2025 | published | STT/STJ queen triggerfish SAR (SEFSC 2024) Table 10, reference model |
| queen_triggerfish | ABC | 97809 | model | FALSE |  | 2025 | published | CFMC SSC April 2024 meeting summary (SEDAR 80, Tier 3b) |
| queen_triggerfish | ACL | 92919 | model | FALSE |  | 2026 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP; Framework Action 3 final rule (2026) |
| parrotfish_2 | ACL | 60026 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| surgeonfishes | ACL | 22630 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| grunts | ACL | 32900 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Grunts 1 + Grunts 2) |
| groupers_shallow | ACL | 67674 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Grouper 3 + 4 + 5) |
| snappers_shallow | ACL | 30784 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 3) |
| yellowtail_snapper | ACL | 88952 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 4) |
| snappers_deep | ACL | 20658 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (Snapper 1 + Snapper 2) |
| angelfishes | ACL | 18297 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| jacks | ACL | 44665 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (blue runner) |
| porgies | ACL | 29039 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP |
| wrasses_hogfish | ACL | 2951 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (hogfish) |
| pelagics | ACL | 16657 | model | FALSE |  | 2024 | published | NOAA Fisheries ACL monitoring, St. Thomas and St. John FMP (dolphin + wahoo) |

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
| Trap_reduction_minus25 | effort_mult | trap | 2025 | 2045 | 0.75 | Trap reduction program (hypothetical; 25% fewer trap trips) |
| Coral_disease_SCTLD | coral_disease | coral_reef | 2025 | 2032 | 0.08 | Continued SCTLD-driven coral loss (PLACEHOLDER rate) |
| Combined_stress | cov_from | sst=sst_ssp585 | 2025 | 2045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_from | npp_pelagic_index=npp_pelagic_index_ssp585 | 2025 | 2045 |  | CMIP6 SSP5-8.5 delta projection (API) |
| Combined_stress | cov_set | dhw | 2030 | 2030 | 12 | Bleaching year (PLACEHOLDER magnitude) |
| Combined_stress | disturbance | major_hurricane | 2033 | 2033 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | disturbance | major_hurricane_other_gears | 2033 | 2033 | 1 | Hurricane template from disturbances.csv (PLACEHOLDER loss magnitudes) |
| Combined_stress | effort_mult | trap | 2025 | 2045 | 1.3 | Trap effort x1.3 (hypothetical) |
| MPA_expansion | closed_fraction | coral_reef | 2026 | 2045 | 0.4 | No-take reef area raised to 40% (from 7.3%) |
| MPA_expansion | closed_fraction | colonized_pavement | 2026 | 2045 | 0.3 | No-take pavement raised to 30% (from 4.3%) |
| Open_access_effort | effort_response | all | 2025 | 2045 | 0.5 | Effort follows catch rate (elasticity 0.5; Smith 1969 open-access dynamics) |
| Parrotfish_harvest_plus50 | effort_mult | dive | 2025 | 2045 | 1.5 | Dive effort (main parrotfish gear) +50%: tests herbivory-coral feedback |
| Seagrass_loss_Halophila | area_trend | seagrass | 2025 | 2045 | -0.02 | Native seagrass loss 2%/yr (invasive Halophila stipulacea displacement; PLACEHOLDER rate) |

### landings.csv (summary: mean 2022-2024, lb; PLACEHOLDER)

| group | gear | mean_landings_lb_2022_2024 |
| --- | --- | --- |
| angelfishes | dive | 933 |
| angelfishes | trap | 8239 |
| boxfishes | trap | 7446 |
| groupers_shallow | dive | 7068 |
| groupers_shallow | hook_line | 10114 |
| groupers_shallow | trap | 16331 |
| grunts | dive | 876 |
| grunts | hook_line | 1784 |
| grunts | trap | 6192 |
| jacks | dive | 1486 |
| jacks | hook_line | 10275 |
| jacks | trap | 2885 |
| parrotfish_2 | dive | 3087 |
| parrotfish_2 | trap | 3825 |
| pelagics | hook_line | 6786 |
| porgies | hook_line | 1094 |
| porgies | trap | 2544 |
| queen_triggerfish | dive | 32 |
| queen_triggerfish | hook_line | 328 |
| queen_triggerfish | trap | 29746 |
| snappers_deep | hook_line | 3610 |
| snappers_shallow | dive | 711 |
| snappers_shallow | hook_line | 1450 |
| snappers_shallow | trap | 1431 |
| spiny_lobster | dive | 4443 |
| spiny_lobster | other | 1118 |
| spiny_lobster | trap | 112874 |
| squirrelfishes | hook_line | 1962 |
| squirrelfishes | trap | 4564 |
| surgeonfishes | dive | 1896 |
| surgeonfishes | trap | 2908 |
| wrasses_hogfish | dive | 2428 |
| wrasses_hogfish | trap | 1055 |
| yellowtail_snapper | dive | 995 |
| yellowtail_snapper | hook_line | 14223 |
| yellowtail_snapper | trap | 3946 |

### effort.csv (summary: mean 2022-2024, trips; PLACEHOLDER)

| gear | effort |
| --- | --- |
| dive | 85 |
| hook_line | 451 |
| other | 96 |
| trap | 937 |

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
| 2017 | coral_cover | 0.0702 | proportion | published (NCRMP) |
| 2019 | coral_cover | 0.0616 | proportion | published (NCRMP) |
| 2021 | coral_cover | 0.0484 | proportion | published (NCRMP) |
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
| 2013 | lionfish | 0.563 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2014 | lionfish | 0.687 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2015 | lionfish | 0.812 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2016 | lionfish | 1.187 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2017 | lionfish | 1.562 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2018 | lionfish | 1.313 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2019 | lionfish | 1.063 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2020 | lionfish | 0.99 | relative invasion stage (0 = absent, 1 = established) | derived (interpolation) |
| 2021 | lionfish | 0.917 | relative invasion stage (0 = absent, 1 = established) | published (NCRMP) |
| 2022 | lionfish | 0.917 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 2023 | lionfish | 0.917 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 2024 | lionfish | 0.917 | relative invasion stage (0 = absent, 1 = established) | ASSUMPTION |
| 1983 | none | 1 | index | constant |
| 1984 | none | 1 | index | constant |
| 1985 | none | 1 | index | constant |
| 1986 | none | 1 | index | constant |
| 1987 | none | 1 | index | constant |
| 1988 | none | 1 | index | constant |
| 1989 | none | 1 | index | constant |
| 1990 | none | 1 | index | constant |
| 1991 | none | 1 | index | constant |
| 1992 | none | 1 | index | constant |
| 1993 | none | 1 | index | constant |
| 1994 | none | 1 | index | constant |
| 1995 | none | 1 | index | constant |
| 1996 | none | 1 | index | constant |
| 1997 | none | 1 | index | constant |
| 1998 | none | 1 | index | constant |
| 1999 | none | 1 | index | constant |
| 2000 | none | 1 | index | constant |
| 2001 | none | 1 | index | constant |
| 2002 | none | 1 | index | constant |
| 2003 | none | 1 | index | constant |
| 2004 | none | 1 | index | constant |
| 2005 | none | 1 | index | constant |
| 2006 | none | 1 | index | constant |
| 2007 | none | 1 | index | constant |
| 2008 | none | 1 | index | constant |
| 2009 | none | 1 | index | constant |
| 2010 | none | 1 | index | constant |
| 2011 | none | 1 | index | constant |
| 2012 | none | 1 | index | constant |
| 2013 | none | 1 | index | constant |
| 2014 | none | 1 | index | constant |
| 2015 | none | 1 | index | constant |
| 2016 | none | 1 | index | constant |
| 2017 | none | 1 | index | constant |
| 2018 | none | 1 | index | constant |
| 2019 | none | 1 | index | constant |
| 2020 | none | 1 | index | constant |
| 2021 | none | 1 | index | constant |
| 2022 | none | 1 | index | constant |
| 2023 | none | 1 | index | constant |
| 2024 | none | 1 | index | constant |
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
| 1998 | light_seagrass | 1.004 | relative bottom light (1998-2024 mean = 1) | derived |
| 1999 | light_seagrass | 1.0104 | relative bottom light (1998-2024 mean = 1) | derived |
| 2000 | light_seagrass | 1.0089 | relative bottom light (1998-2024 mean = 1) | derived |
| 2001 | light_seagrass | 1.0075 | relative bottom light (1998-2024 mean = 1) | derived |
| 2002 | light_seagrass | 1.0051 | relative bottom light (1998-2024 mean = 1) | derived |
| 2003 | light_seagrass | 0.9919 | relative bottom light (1998-2024 mean = 1) | derived |
| 2004 | light_seagrass | 0.9921 | relative bottom light (1998-2024 mean = 1) | derived |
| 2005 | light_seagrass | 0.9931 | relative bottom light (1998-2024 mean = 1) | derived |
| 2006 | light_seagrass | 0.9911 | relative bottom light (1998-2024 mean = 1) | derived |
| 2007 | light_seagrass | 0.9928 | relative bottom light (1998-2024 mean = 1) | derived |
| 2008 | light_seagrass | 0.9939 | relative bottom light (1998-2024 mean = 1) | derived |
| 2009 | light_seagrass | 0.9863 | relative bottom light (1998-2024 mean = 1) | derived |
| 2010 | light_seagrass | 0.9799 | relative bottom light (1998-2024 mean = 1) | derived |
| 2011 | light_seagrass | 0.9978 | relative bottom light (1998-2024 mean = 1) | derived |
| 2012 | light_seagrass | 1.0084 | relative bottom light (1998-2024 mean = 1) | derived |
| 2013 | light_seagrass | 1.0063 | relative bottom light (1998-2024 mean = 1) | derived |
| 2014 | light_seagrass | 1.0116 | relative bottom light (1998-2024 mean = 1) | derived |
| 2015 | light_seagrass | 1.0117 | relative bottom light (1998-2024 mean = 1) | derived |
| 2016 | light_seagrass | 1.0089 | relative bottom light (1998-2024 mean = 1) | derived |
| 2017 | light_seagrass | 0.9909 | relative bottom light (1998-2024 mean = 1) | derived |
| 2018 | light_seagrass | 0.9958 | relative bottom light (1998-2024 mean = 1) | derived |
| 2019 | light_seagrass | 1.0067 | relative bottom light (1998-2024 mean = 1) | derived |
| 2020 | light_seagrass | 1.0087 | relative bottom light (1998-2024 mean = 1) | derived |
| 2021 | light_seagrass | 0.9946 | relative bottom light (1998-2024 mean = 1) | derived |
| 2022 | light_seagrass | 1.0002 | relative bottom light (1998-2024 mean = 1) | derived |
| 2023 | light_seagrass | 1.0031 | relative bottom light (1998-2024 mean = 1) | derived |
| 2024 | light_seagrass | 0.9983 | relative bottom light (1998-2024 mean = 1) | derived |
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
| 1998 | light_macroalgae | 1.008 | relative bottom light (1998-2024 mean = 1) | derived |
| 1999 | light_macroalgae | 1.0208 | relative bottom light (1998-2024 mean = 1) | derived |
| 2000 | light_macroalgae | 1.0178 | relative bottom light (1998-2024 mean = 1) | derived |
| 2001 | light_macroalgae | 1.0151 | relative bottom light (1998-2024 mean = 1) | derived |
| 2002 | light_macroalgae | 1.0101 | relative bottom light (1998-2024 mean = 1) | derived |
| 2003 | light_macroalgae | 0.9837 | relative bottom light (1998-2024 mean = 1) | derived |
| 2004 | light_macroalgae | 0.9842 | relative bottom light (1998-2024 mean = 1) | derived |
| 2005 | light_macroalgae | 0.9862 | relative bottom light (1998-2024 mean = 1) | derived |
| 2006 | light_macroalgae | 0.9822 | relative bottom light (1998-2024 mean = 1) | derived |
| 2007 | light_macroalgae | 0.9856 | relative bottom light (1998-2024 mean = 1) | derived |
| 2008 | light_macroalgae | 0.9878 | relative bottom light (1998-2024 mean = 1) | derived |
| 2009 | light_macroalgae | 0.9726 | relative bottom light (1998-2024 mean = 1) | derived |
| 2010 | light_macroalgae | 0.9602 | relative bottom light (1998-2024 mean = 1) | derived |
| 2011 | light_macroalgae | 0.9955 | relative bottom light (1998-2024 mean = 1) | derived |
| 2012 | light_macroalgae | 1.0167 | relative bottom light (1998-2024 mean = 1) | derived |
| 2013 | light_macroalgae | 1.0126 | relative bottom light (1998-2024 mean = 1) | derived |
| 2014 | light_macroalgae | 1.0232 | relative bottom light (1998-2024 mean = 1) | derived |
| 2015 | light_macroalgae | 1.0234 | relative bottom light (1998-2024 mean = 1) | derived |
| 2016 | light_macroalgae | 1.0179 | relative bottom light (1998-2024 mean = 1) | derived |
| 2017 | light_macroalgae | 0.9819 | relative bottom light (1998-2024 mean = 1) | derived |
| 2018 | light_macroalgae | 0.9915 | relative bottom light (1998-2024 mean = 1) | derived |
| 2019 | light_macroalgae | 1.0134 | relative bottom light (1998-2024 mean = 1) | derived |
| 2020 | light_macroalgae | 1.0174 | relative bottom light (1998-2024 mean = 1) | derived |
| 2021 | light_macroalgae | 0.9891 | relative bottom light (1998-2024 mean = 1) | derived |
| 2022 | light_macroalgae | 1.0004 | relative bottom light (1998-2024 mean = 1) | derived |
| 2023 | light_macroalgae | 1.0061 | relative bottom light (1998-2024 mean = 1) | derived |
| 2024 | light_macroalgae | 0.9965 | relative bottom light (1998-2024 mean = 1) | derived |

### indices.csv

| year | index | group | value | cv | lambda | data_status |
| --- | --- | --- | --- | --- | --- | --- |
| 2002 | RVC_QT_standardized | queen_triggerfish | 0.6056 | 0.2864 | 1 | published |
| 2003 | RVC_QT_standardized | queen_triggerfish | 1.0281 | 0.2167 | 1 | published |
| 2004 | RVC_QT_standardized | queen_triggerfish | 0.5418 | 0.2 | 1 | published |
| 2005 | RVC_QT_standardized | queen_triggerfish | 0.4861 | 0.2 | 1 | published |
| 2006 | RVC_QT_standardized | queen_triggerfish | 0.4354 | 0.2 | 1 | published |
| 2007 | RVC_QT_standardized | queen_triggerfish | 0.225 | 0.2 | 1 | published |
| 2008 | RVC_QT_standardized | queen_triggerfish | 0.2412 | 0.2 | 1 | published |
| 2009 | RVC_QT_standardized | queen_triggerfish | 0.5726 | 0.2 | 1 | published |
| 2010 | RVC_QT_standardized | queen_triggerfish | 0.2949 | 0.2 | 1 | published |
| 2011 | RVC_QT_standardized | queen_triggerfish | 0.3846 | 0.2 | 1 | published |
| 2013 | RVC_QT_standardized | queen_triggerfish | 0.318 | 0.2 | 1 | published |
| 2015 | RVC_QT_standardized | queen_triggerfish | 0.3669 | 0.2 | 1 | published |
| 2017 | RVC_QT_standardized | queen_triggerfish | 0.4852 | 0.2 | 1 | published |
| 2019 | RVC_QT_standardized | queen_triggerfish | 0.8822 | 0.2 | 1 | published |
| 2000 | CPUE_QT_nominal | queen_triggerfish | 31.941 | 0.3 | 1 | published (nominal, unstandardized) |
| 2001 | CPUE_QT_nominal | queen_triggerfish | 35.137 | 0.3 | 1 | published (nominal, unstandardized) |
| 2002 | CPUE_QT_nominal | queen_triggerfish | 42.108 | 0.3 | 1 | published (nominal, unstandardized) |
| 2003 | CPUE_QT_nominal | queen_triggerfish | 42.585 | 0.3 | 1 | published (nominal, unstandardized) |
| 2004 | CPUE_QT_nominal | queen_triggerfish | 38.262 | 0.3 | 1 | published (nominal, unstandardized) |
| 2005 | CPUE_QT_nominal | queen_triggerfish | 36.48 | 0.3 | 1 | published (nominal, unstandardized) |
| 2006 | CPUE_QT_nominal | queen_triggerfish | 33.246 | 0.3 | 1 | published (nominal, unstandardized) |
| 2007 | CPUE_QT_nominal | queen_triggerfish | 37.465 | 0.3 | 1 | published (nominal, unstandardized) |
| 2008 | CPUE_QT_nominal | queen_triggerfish | 42.537 | 0.3 | 1 | published (nominal, unstandardized) |
| 2009 | CPUE_QT_nominal | queen_triggerfish | 41.109 | 0.3 | 1 | published (nominal, unstandardized) |
| 2010 | CPUE_QT_nominal | queen_triggerfish | 44.584 | 0.3 | 1 | published (nominal, unstandardized) |
| 2011 | CPUE_QT_nominal | queen_triggerfish | 37.949 | 0.3 | 1 | published (nominal, unstandardized) |
| 2012 | CPUE_QT_nominal | queen_triggerfish | 33.087 | 0.3 | 1 | published (nominal, unstandardized) |
| 2013 | CPUE_QT_nominal | queen_triggerfish | 37.608 | 0.3 | 1 | published (nominal, unstandardized) |
| 2014 | CPUE_QT_nominal | queen_triggerfish | 42.004 | 0.3 | 1 | published (nominal, unstandardized) |
| 2015 | CPUE_QT_nominal | queen_triggerfish | 45.254 | 0.3 | 1 | published (nominal, unstandardized) |
| 2016 | CPUE_QT_nominal | queen_triggerfish | 37.794 | 0.3 | 1 | published (nominal, unstandardized) |
| 2017 | CPUE_QT_nominal | queen_triggerfish | 29.355 | 0.3 | 1 | published (nominal, unstandardized) |
| 2018 | CPUE_QT_nominal | queen_triggerfish | 33.29 | 0.3 | 1 | published (nominal, unstandardized) |
| 2019 | CPUE_QT_nominal | queen_triggerfish | 33.254 | 0.3 | 1 | published (nominal, unstandardized) |
| 1990 | CPUE_lobster_nominal | spiny_lobster | 81.079 | 0.3 | 1 | published (nominal, unstandardized) |
| 1991 | CPUE_lobster_nominal | spiny_lobster | 56.551 | 0.3 | 1 | published (nominal, unstandardized) |
| 1992 | CPUE_lobster_nominal | spiny_lobster | 62.168 | 0.3 | 1 | published (nominal, unstandardized) |
| 1993 | CPUE_lobster_nominal | spiny_lobster | 64.794 | 0.3 | 1 | published (nominal, unstandardized) |
| 1994 | CPUE_lobster_nominal | spiny_lobster | 54.716 | 0.3 | 1 | published (nominal, unstandardized) |
| 1995 | CPUE_lobster_nominal | spiny_lobster | 64.183 | 0.3 | 1 | published (nominal, unstandardized) |
| 1996 | CPUE_lobster_nominal | spiny_lobster | 74.079 | 0.3 | 1 | published (nominal, unstandardized) |
| 1997 | CPUE_lobster_nominal | spiny_lobster | 71.072 | 0.3 | 1 | published (nominal, unstandardized) |
| 1998 | CPUE_lobster_nominal | spiny_lobster | 65.004 | 0.3 | 1 | published (nominal, unstandardized) |
| 1999 | CPUE_lobster_nominal | spiny_lobster | 62.103 | 0.3 | 1 | published (nominal, unstandardized) |
| 2000 | CPUE_lobster_nominal | spiny_lobster | 62.521 | 0.3 | 1 | published (nominal, unstandardized) |
| 2001 | CPUE_lobster_nominal | spiny_lobster | 63.532 | 0.3 | 1 | published (nominal, unstandardized) |
| 2002 | CPUE_lobster_nominal | spiny_lobster | 73.262 | 0.3 | 1 | published (nominal, unstandardized) |
| 2003 | CPUE_lobster_nominal | spiny_lobster | 79.396 | 0.3 | 1 | published (nominal, unstandardized) |
| 2004 | CPUE_lobster_nominal | spiny_lobster | 78.033 | 0.3 | 1 | published (nominal, unstandardized) |
| 2005 | CPUE_lobster_nominal | spiny_lobster | 77.658 | 0.3 | 1 | published (nominal, unstandardized) |
| 2006 | CPUE_lobster_nominal | spiny_lobster | 90.989 | 0.3 | 1 | published (nominal, unstandardized) |
| 2007 | CPUE_lobster_nominal | spiny_lobster | 83.782 | 0.3 | 1 | published (nominal, unstandardized) |
| 2008 | CPUE_lobster_nominal | spiny_lobster | 76.025 | 0.3 | 1 | published (nominal, unstandardized) |
| 2009 | CPUE_lobster_nominal | spiny_lobster | 82.864 | 0.3 | 1 | published (nominal, unstandardized) |
| 2010 | CPUE_lobster_nominal | spiny_lobster | 91.22 | 0.3 | 1 | published (nominal, unstandardized) |
| 2011 | CPUE_lobster_nominal | spiny_lobster | 77.554 | 0.3 | 1 | published (nominal, unstandardized) |
| 2012 | CPUE_lobster_nominal | spiny_lobster | 78.301 | 0.3 | 1 | published (nominal, unstandardized) |
| 2013 | CPUE_lobster_nominal | spiny_lobster | 83.512 | 0.3 | 1 | published (nominal, unstandardized) |
| 2014 | CPUE_lobster_nominal | spiny_lobster | 98.045 | 0.3 | 1 | published (nominal, unstandardized) |
| 2015 | CPUE_lobster_nominal | spiny_lobster | 106.369 | 0.3 | 1 | published (nominal, unstandardized) |
| 2016 | CPUE_lobster_nominal | spiny_lobster | 106.377 | 0.3 | 1 | published (nominal, unstandardized) |
| 2017 | CPUE_lobster_nominal | spiny_lobster | 93.598 | 0.3 | 1 | published (nominal, unstandardized) |
| 2018 | CPUE_lobster_nominal | spiny_lobster | 107.578 | 0.3 | 1 | published (nominal, unstandardized) |
| 2019 | CPUE_lobster_nominal | spiny_lobster | 113.736 | 0.3 | 1 | published (nominal, unstandardized) |
| 2020 | CPUE_lobster_nominal | spiny_lobster | 93.031 | 0.3 | 1 | published (nominal, unstandardized) |
| 2021 | CPUE_lobster_nominal | spiny_lobster | 94.759 | 0.3 | 1 | published (nominal, unstandardized) |
| 2022 | CPUE_lobster_nominal | spiny_lobster | 104.8 | 0.3 | 1 | published (nominal, unstandardized) |
| 2023 | CPUE_lobster_nominal | spiny_lobster | 130.463 | 0.3 | 1 | published (nominal, unstandardized) |
| 2013 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 365.416 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_surgeonfishes | surgeonfishes | 244.897 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 117.589 | 0.325 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_grunts | grunts | 104.86 | 0.376 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_snappers_shallow | snappers_shallow | 246.72 | 0.312 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_groupers_shallow | groupers_shallow | 110.736 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_squirrelfishes | squirrelfishes | 43.32 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_goatfishes | goatfishes | 12.161 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_boxfishes | boxfishes | 2.105 | 0.406 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_angelfishes | angelfishes | 72.83 | 0.239 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 26.518 | 0.402 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2013 | NCRMP_abs_porgies | porgies | 11.295 | 0.237 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 877.852 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_surgeonfishes | surgeonfishes | 490.26 | 0.201 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 158.838 | 0.259 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_grunts | grunts | 186.338 | 0.334 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_snappers_shallow | snappers_shallow | 232.208 | 0.335 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_groupers_shallow | groupers_shallow | 254.861 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_squirrelfishes | squirrelfishes | 87.858 | 0.286 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_goatfishes | goatfishes | 111.751 | 0.754 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_boxfishes | boxfishes | 6.701 | 0.502 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_angelfishes | angelfishes | 78.167 | 0.257 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 51.874 | 0.285 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2015 | NCRMP_abs_porgies | porgies | 23.783 | 0.282 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 605.389 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_surgeonfishes | surgeonfishes | 421.289 | 0.225 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 118.492 | 0.238 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_grunts | grunts | 154.356 | 0.249 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_snappers_shallow | snappers_shallow | 436.052 | 0.228 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_groupers_shallow | groupers_shallow | 269.965 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_squirrelfishes | squirrelfishes | 108.636 | 0.256 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_goatfishes | goatfishes | 83.903 | 0.444 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_boxfishes | boxfishes | 4.999 | 0.331 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_angelfishes | angelfishes | 173.679 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 66.93 | 0.32 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2017 | NCRMP_abs_porgies | porgies | 47.822 | 0.217 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 576.308 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_surgeonfishes | surgeonfishes | 318.653 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 282.703 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_grunts | grunts | 200.946 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_snappers_shallow | snappers_shallow | 404.781 | 0.203 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_groupers_shallow | groupers_shallow | 240.908 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_squirrelfishes | squirrelfishes | 125.072 | 0.233 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_goatfishes | goatfishes | 34.251 | 0.22 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_boxfishes | boxfishes | 3.996 | 0.283 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_angelfishes | angelfishes | 108.678 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 70.302 | 0.468 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2019 | NCRMP_abs_porgies | porgies | 53.273 | 0.463 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_parrotfish_2 | parrotfish_2 | 380.467 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_surgeonfishes | surgeonfishes | 334.424 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_queen_triggerfish | queen_triggerfish | 301.004 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_grunts | grunts | 109.818 | 0.25 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_snappers_shallow | snappers_shallow | 204.992 | 0.255 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_groupers_shallow | groupers_shallow | 183.753 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_squirrelfishes | squirrelfishes | 93.413 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_goatfishes | goatfishes | 29.263 | 0.2 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_boxfishes | boxfishes | 0.727 | 0.432 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_angelfishes | angelfishes | 144.729 | 0.223 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_wrasses_hogfish | wrasses_hogfish | 40.526 | 0.275 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |
| 2021 | NCRMP_abs_porgies | porgies | 25.267 | 0.3 | 1 | published: NCRMP St. Thomas/St. John RVC (NCEI 0151727/0224406/0176080/0216069/0270582), stratified biomass |



# Appendix D. Code and report review {-}



**Scope.** This review covered:

* the CaribTTM R package (`R/`, 16 files);
* the case-study project inputs (reviewed when the project was configured for St. Croix; now St. Thomas) (`Projects/StThomas_Trap/data`, `data-raw`);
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
| 8 | Reports | Hand-copied case-study value tables in the input dictionary were stale (lobster P/B 0.8 and x 0.5; deep shelf 388 km² with placeholder NPP). | High | Fixed: tables are generated from the project files by `docs/build_input_tables.R`. |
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



This document lists every data requirement of CaribTTM for the St. Thomas trap fishery (St. Thomas/St. John district). For each Fishery Management Plan (FMP) unit it gives the likely **public** and **private (confidential or unpublished)** sources, the **current status** of the input in the model, and the model's **sensitivity** to it. The tables are generated from the project inputs and the model outputs by `docs/data_requirements/build_data_requirements.R`.

**How sensitivity is measured.** Two complementary formal analyses are reported:

1. **Global (prior) sensitivity: Sobol' total-order index (ST).** This is the share of the variance of log reference-year MMSY that a data source's uncertainty explains, including its interactions with other inputs (Saltelli et al. 2010; Jansen 1999). It comes from a grouped Saltelli design with one factor per data source, and 90% bootstrap intervals are shown in parentheses. Values range from 0 (no influence) to 1 (all variance). ST answers the question: **how much uncertainty would remain if we learned everything except this data source?**
2. **Posterior data influence (leave-one-source-out).** Each likelihood component of the calibrated model is removed in turn: the lobster MSY proxy and each group's catch-feasibility constraint. The posterior is re-weighted, and the shift of the posterior median MMSY and the change in interval width are reported. This answers: **how much does this data source currently drive the calibrated answer?** NCRMP surveys are not likelihood terms. They set each surveyed group's biomass inside every draw (survey-anchored partitioning), so their influence is measured by the Sobol' `biomass surveys` factor.

The two measures can disagree, and that is informative. A data source can matter a great deal in the prior (large ST) yet already be well constrained in the posterior by another source, or the reverse.

Sobol' runs and settings: `Projects/StThomas_Trap/run_sobol.R`; methods: Technical Memorandum, chapter "Uncertainty, calibration, validation and robustness", and Model Description §21–22.

### Complete list of data requirements

Every input the model uses, grouped by area, with its input file and field, its status in the St. Thomas configuration, and the Sobol' factor through which its uncertainty is propagated (total-order index on total trap-focus MMSY). Benchmarks and validation indices enter only the calibration or validation, not the prior.

| # | Area | Data requirement | Model input | Status (St. Thomas) | Sobol' ST on total MMSY |
|---|---|---|---|---|---|
| 1 | Fishery-dependent | Commercial landings by year, FMP unit and gear (1983–present) | `landings.csv` | Published: lobster (SEDAR91-DW-08) and QT (SEDAR80-WP-10) by gear; other units 2012–2024 from NOAA ACL monitoring; earlier years reconstructed (assumption) | 0.01 (0.01–0.02) |
| 2 | Fishery-dependent | Reporting expansion factor (unreported share of removals) | `settings.csv: catch_expansion, catch_expansion_cv` | Published: STT/STJ 1983–2002 (SEDAR80-RD17), 1.49 ± 32% | 0.01 (0.01–0.02) |
| 3 | Fishery-dependent | Fishing effort by gear (trips; ideally trap hauls, soak days, dive hours) | `effort.csv` | Published 2000–2019 (all species, by gear); other years derived | 0.01 (0.01–0.02) |
| 4 | Fishery-dependent | Gear split of each unit's landings | `landings.csv: gear` | Published for lobster and QT; expert shares (carried over from St. Croix) for other units | 0.01 (0.01–0.02) |
| 5 | Fishery-dependent | Recreational and subsistence removals | `landings.csv (gear = recreational)` | Not available | posterior only / not modelled |
| 6 | Fishery-dependent | Length compositions of the catch (TIP) | `data-raw/life_history (selectivity)` | Not used (St. Croix QT lengths only in SEDAR80-WP-06) | 0.51 (0.42–0.64) |
| 7 | Fishery-independent and assessment | Fishery-independent biomass density by unit and habitat stratum (with survey frame) | `indices.csv (type = absolute, role = anchor)` | NCRMP 2013–2021 for 12 reef-fish units (2021 held out); none for lobster, conch, deepwater snappers, pelagics | 0.26 (0.21–0.32) |
| 8 | Fishery-independent and assessment | Survey detectability / availability (share of the stock on the survey frame) | `indices.csv: q_prior, q_cv` | Prior from habitat-use share (CV 0.5) | 0.26 (0.21–0.32) |
| 9 | Fishery-independent and assessment | Assessment benchmarks (equilibrium MSY or proxy, OFL, ABC, ACL) | `benchmarks.csv` | Lobster equilibrium MSY proxy; QT OFLs and ACLs for others (comparison only) | posterior only / not modelled |
| 10 | Fishery-independent and assessment | Standardized CPUE and survey indices (for validation) | `indices.csv (role = validate)` | QT standardized NCRMP index (trend); QT and lobster CPUE (held out) | posterior only / not modelled |
| 11 | Fishery-independent and assessment | No-take area extent by habitat | `habitats.csv: closed_fraction` | NCRMP sample frame (STEER no-take share assumed 0.3); Hind Bank MCD | posterior only / not modelled |
| 12 | Fishery-independent and assessment | Annual abundance series for recruitment variability (survey trends; recruit or puerulus surveys) | `indices.csv (role = anchor or trend); settings: rec_sd, rec_ar1` | NCRMP 2013–2019 and the QT visual survey 2002–2019 condition the recruitment deviations of 12 groups; none for lobster, conch or deepwater snappers | 0.36 (0.30–0.45) |
| 13 | Life history and ecology | Natural mortality (M) | `groups.csv: m_nat, m_nat_cv` | Assessments (lobster, QT); FishBase (Then et al. 2015) for others | 0.51 (0.42–0.64) |
| 14 | Life history and ecology | Growth, length–weight and maturity (per-recruit MSY fraction x) | `groups.csv: x_msy, bmsy_k` | FishBase / assessments; per-recruit priors | 0.51 (0.42–0.64) |
| 15 | Life history and ecology | Gear selectivity (L50 by unit) | `build_life_history_priors.R` | Assumed 15 cm TL; lobster legal minimum | 0.51 (0.42–0.64) |
| 16 | Life history and ecology | Production-to-biomass ratio (P/B) | `groups.csv: pb, pb_cv` | Opitz (1996) and FishBase | posterior only / not modelled |
| 17 | Life history and ecology | Diet composition by trophic pool | `diet.csv` | Opitz (1996); Randall (1967); FishBase TL | 0.01 (0.00–0.03) |
| 18 | Life history and ecology | Habitat use (preference matrix) | `habitat_preference.csv` | Expert-informed (CV 0.2) | 0.00 (0.00–0.01) |
| 19 | Life history and ecology | Larval supply / open-recruitment share and immigration | `groups.csv: open_recruitment, immigration_t` | Literature magnitudes (Kough et al. 2013; Antoni 2017) | 0.00 (0.00–0.00) |
| 20 | Habitat and production | Habitat areas (benthic map, bathymetry) | `habitats.csv: area_km2` | NCCOS benthic map; ETOPO 2022 (API) | 0.01 (0.00–0.03) |
| 21 | Habitat and production | Benthic net primary production by habitat | `habitats.csv: npp_value, npp_cv` | Literature rates; deep shelf from light (API) | 0.01 (0.01–0.01) |
| 22 | Habitat and production | Pelagic net primary production | `habitats.csv (pelagic); env_covariates: npp_pelagic_index` | Satellite NPP ensemble (API) | 0.00 (0.00–0.00) |
| 23 | Habitat and production | Food-web fraction of NPP | `habitats.csv: food_web_fraction` | Expert judgement (0.2–0.5) | 0.01 (0.00–0.01) |
| 24 | Habitat and production | Trophic transfer efficiency | `habitats.csv: tte` | 0.15 ± 20% | 0.01 (0.00–0.01) |
| 25 | Habitat and production | Biomass of non-fishery competitor groups | `groups.csv (group_type = competitor)` | Opitz (1996) | 0.01 (0.01–0.02) |
| 26 | Environment and disturbance | Sea-surface temperature, degree heating weeks, light attenuation | `env_covariates.csv` | Public APIs (Coral Reef Watch, OC-CCI, Pathfinder) | 0.00 (0.00–0.01) |
| 27 | Environment and disturbance | Coral cover, bleaching mortality, coral growth | `env_covariates.csv: coral_cover; settings` | NCRMP 2017–2021; earlier approximate; rates literature-typical | 0.00 (0.00–0.00) |
| 28 | Environment and disturbance | Sargassum and lionfish indices | `env_covariates.csv; env_response.csv` | AFAI (API); NCRMP lionfish densities | 0.00 (0.00–0.01) |
| 29 | Environment and disturbance | Hurricane tracks, intensity and damage (NPP, coral, traps) | `disturbances.csv` | HURDAT2 (API); loss magnitudes assumed | 0.00 (0.00–0.00) |
| 30 | Environment and disturbance | Initial (1983) depletion | `groups.csv: init_depletion` | Expert judgement | 0.00 (0.00–0.00) |

### 1. Overall ranking: which data sources matter most for total trap-fishery MMSY

| Rank | Data source (Sobol' factor) | First-order S1 (90% CI) | Total-order ST (90% CI) |
|---|---|---|---|
| 1 | life history | 0.28 (0.19–0.37) | 0.51 (0.42–0.64) |
| 2 | recruitment variability | 0.19 (0.08–0.31) | 0.36 (0.30–0.45) |
| 3 | biomass surveys | 0.21 (0.13–0.27) | 0.26 (0.21–0.32) |
| 4 | carbon conversion | 0.00 (0.00–0.02) | 0.01 (0.01–0.03) |
| 5 | diet | 0.00 (0.00–0.01) | 0.01 (0.00–0.03) |
| 6 | habitat areas | 0.00 (0.00–0.01) | 0.01 (0.00–0.03) |
| 7 | landings | 0.00 (0.00–0.03) | 0.01 (0.01–0.02) |
| 8 | biomass competitors | 0.02 (0.00–0.05) | 0.01 (0.01–0.02) |
| 9 | benthic npp | 0.00 (0.00–0.00) | 0.01 (0.01–0.01) |
| 10 | transfer efficiency | 0.00 (0.00–0.00) | 0.01 (0.00–0.01) |
| 11 | food web fraction | 0.00 (0.00–0.01) | 0.01 (0.00–0.01) |
| 12 | environment | 0.01 (0.00–0.02) | 0.00 (0.00–0.01) |
| 13 | habitat preference | 0.00 (0.00–0.01) | 0.00 (0.00–0.01) |
| 14 | initial depletion | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 15 | pelagic npp | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 16 | disturbance | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 17 | coral herbivory | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 18 | recruitment supply | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |
| 19 | process error | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) |

Design: N = 400 base samples × (19 factors + 2) = 8,400 model evaluations, each with survey anchoring. The life-history factor moves natural mortality, the per-recruit x and B_MSY/K together. Output: log of summed 2022–2024 MMSY of the 13 trap-focus groups. Bootstrap: 300 replicates.

### Key findings

1. **Life history is the largest single source** (ST 0.51). Natural mortality, the per-recruit MSY fraction x (which depends on growth, maturity and selectivity) and B_MSY/K are varied together. MMSY = x·M·K, so they scale every unit's yield directly, whatever sets its biomass. Life history is the top source for Surgeonfish and Porgies.
2. **Fishery-independent surveys come next, through two routes** (together 62% of the variance).
   * **Recruitment variability in the survey years** (ST 0.36). Surveys anchor productivity, so an unknown recruitment pulse in the survey years changes the productivity the model infers from them. Longer and more frequent survey series, which the calibration already uses to condition the deviations, reduce it directly.
   * **Survey biomass level** (ST 0.26): NCRMP sampling error and detectability, or the biomass prior where no survey exists. The detectability prior (CV 0.5) expresses what share of each unit's stock lies on the hard-bottom survey frame and is seen by divers.

   One of these two factors is the top-ranked source for 13 of 17 FMP and model units.
3. **For units without a survey, the energy budget matters.** Benthic NPP, transfer efficiency, food-web fraction and competitor biomass have a combined ST above 0.3 for: Spiny lobster; Snapper 4; Snapper 1, 2 (deep); Dolphinfish and wahoo and Jacks. For these units, primary-production and food-web studies (or a biomass survey) would reduce uncertainty most.
4. **Landings data matter where catch is large relative to the stock.** For Triggerfish (queen triggerfish); Non-FMP trap bycatch: boxfishes and Porgies, the historical landings and expansion factor have ST > 0.1: catch is large relative to these stocks, so the landings record shapes the biomass path the surveys are matched against. Except for queen triggerfish (published by gear from 2000), their pre-2012 landings are reconstructed from all-species totals and 2012–2016 composition (an assumption). Species-level confidential landings (SEFSC CCL) would resolve this.
5. **Not priorities for MMSY:** pelagic npp, habitat preference, environment, disturbance, coral herbivory, recruitment supply, initial depletion, process error (ST < 0.005). Recruitment supply here means the open-recruitment share and immigration, not year-to-year recruitment variability. Coral–herbivory and recruitment supply act only in projections or leave MMSY = x·M·K unchanged by construction. They still matter for projected status and scenario results.
6. **In the calibrated posterior, the lobster MSY proxy dominates lobster.** Removing it changes the estimate substantially: Spiny lobster (median +42%, interval ×5.0). Each catch-feasibility constraint shifts its unit's median by at most 12%.
7. **Lobster scale rests on its assessment.** With its MSY proxy withheld, the model predicts 218,500 lb (90% 104,200–639,900) against the proxy's 129,918 lb, inside a wide interval. Lobster has no survey, so a density survey would give it an independent constraint. Queen triggerfish has no equilibrium MSY proxy; its OFLs are compared but not fitted.

**Recommended data priorities** (by expected variance reduction and feasibility):

1. **Life history.** St. Thomas/St. John otolith ages (SEFSC), TIP lengths and maturity studies for growth, M and selectivity of every unit, especially surgeonfishes, porgies, wrasses and Parrotfish 2 (life-history ST 0.3–0.6).
2. **More frequent surveys, survey detectability and a shelf habitat map.** Annual rather than biennial NCRMP surveys would pin down the recruitment state in the survey years. Calibrate diver counts against an absolute method (paired trap–visual or video surveys), map the whole 0–100 m shelf (NCCOS maps 165 of about 456 km² at 0–30 m), and extend surveys to the 30–100 m shelf, including the Hind Bank and Grammanik areas.
3. **Biomass surveys for unsurveyed units.** Lobster and conch density surveys (DPNR/UVI, SEAMAP-C), and deepwater snapper and pelagic indices.
4. **Species-level landings.** Confidential SEFSC Caribbean Commercial Landings by species and gear, 1983–2011, to replace the composition reconstruction and the gear shares carried over from St. Croix, especially for boxfishes, porgies and queen triggerfish.
5. **Energy-budget studies.** St. Thomas/St. John benthic production, transfer efficiency and competitor biomass, which matter mainly for lobster, yellowtail and deepwater snappers, jacks and pelagics.

### 2. Ecosystem-level data requirements

| Data requirement | Public sources | Private / unpublished sources | Sobol' ST on total MMSY (90% CI) | Rank |
|---|---|---|---|---|
| Benthic primary production by habitat | Literature rates (Adey & Steneck 1985 St. Croix; Naumann et al. 2013; Juman 2005a; Wanders 1976; Gattuso et al. 1998); deeper shelf from ETOPO 2022 + OC-CCI Kd490 + SeaWiFS/MODIS PAR (APIs) | St. Thomas/St. John benthic metabolism measurements (UVI, VI National Park; unpublished) | 0.01 (0.01–0.01) | #9 of 19 |
| Pelagic primary production | Satellite NPP ensemble (MODIS VGPM, VIIRS; NOAA PFEG ERDDAP); computed VGPM/Eppley (OC-CCI, CRW, PAR); CMIP6 projections | — | 0.00 (0.00–0.00) | — |
| Trophic transfer efficiency | Literature (Pauly & Christensen 1995; SEDAR103-DW-20); Ecopath models (Opitz 1996) | Site-specific Ecopath/EwE updates (unpublished) | 0.01 (0.00–0.01) | #10 of 19 |
| Food-web (detrital) fraction of NPP | Ecopath detritus flows (Opitz 1996); literature | — | 0.01 (0.00–0.01) | #11 of 19 |
| Habitat areas and quality (coral cover) | NOAA NCCOS 2002 USVI benthic habitat map (ArcGIS REST); NCRMP sample frame (NTOT); NCRMP benthic surveys (coral cover 2017–2021); ETOPO 2022 | Higher-resolution habitat maps (NCCOS 2017 St. Thomas/St. John map; not yet used) | 0.01 (0.00–0.03) | #6 of 19 |
| Biomass of non-fishery competitors | Opitz (1996) balanced model; NCRMP RVC (small reef fish); literature on invertebrate densities | UVI/DPNR invertebrate surveys (unpublished) | 0.26 (0.21–0.32) | #3 of 19 |
| Diet composition | Randall (1967); Opitz (1996); FishBase trophic levels; stable-isotope studies | Gut-content and isotope data (UVI theses) | 0.01 (0.00–0.03) | #5 of 19 |
| Habitat use (preferences) | NCRMP occupancy by stratum (public data); FishBase/SeaLifeBase habitat fields | Telemetry (e.g., SEDAR80-RD03 QT home range; UVI acoustic arrays) | 0.00 (0.00–0.01) | — |
| Environmental drivers (SST, DHW, Kd490, Sargassum, lionfish) | Coral Reef Watch, Pathfinder, OC-CCI, USF AFAI (NOAA ERDDAP APIs); NCRMP lionfish density (NCEI) | TCRMP temperature loggers (UVI, by request) | 0.00 (0.00–0.01) | — |
| Hurricanes, trap losses and ghost fishing | NHC HURDAT2 (API); Clark et al. 2012 (NOAA TM NOS NCCOS 147, trap loss); Renchen et al. 2010; Arthur et al. 2014 | DPNR trap-loss reports after hurricanes; disaster-assistance records | 0.00 (0.00–0.00) | — |
| Coral growth, bleaching and herbivory | NCRMP benthic surveys (NCEI); Mumby et al. 2006, 2007 | TCRMP benthic time series (UVI, by request) | 0.00 (0.00–0.00) | — |
| Larval supply / connectivity | Kough, Paris & Butler 2013; Antoni 2017 (QT genetics); biophysical connectivity models | CARICOOS/biophysical model output (by request) | 0.00 (0.00–0.00) | — |
| Initial (1983) depletion | SEDAR assessments (relative biomass trajectories); historical CPUE | — | 0.00 (0.00–0.00) | — |
| Reporting expansion factor | SEDAR80-RD17 (STT/STJ expansion factors 1974–2002) | DPNR license and compliance records | 0.01 (0.01–0.02) | #7 of 19 |

### 3. Data requirements and sources by FMP unit

Sensitivity columns give the Sobol' total-order index of **that unit's** log MMSY to each data source (90% bootstrap interval) and its rank among the 21 data-source factors. For groups without a survey, the `biomass surveys` factor is the uncertainty of the biomass prior that a survey would replace. The last column gives the posterior effect of removing the unit's own catch-feasibility constraint or assessment benchmark from the calibration.

#### Spiny lobster

Species: *Panulirus argus*. Model group: `spiny_lobster`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | SEDAR91-DW-08 (St. Thomas/St. John lobster landings by gear 1975–2023); NOAA ACL monitoring (2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real (published); gear split published | 0.00 (0.00–0.01) | — | -12% median; interval ×1.05 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.01) | — | — |
| Fishery-independent abundance / biomass | none accepted: SEDAR 91 rejected the UVI/SEFSC and NPS fishery-independent studies as indices (short series, small samples); NCRMP counts fish only | DPNR/UVI survey data (unpublished) | not available (prior only) | 0.25 (0.22–0.29) | #1 of 19 | — |
| Life history (natural mortality, growth, maturity, selectivity) | SEDAR 91 (M 0.34; L∞ 184 mm CL, K 0.24; L50 91–92 mm CL; STT/STJ female TIP length–weight, b 2.138); SeaLifeBase (AquaMaps thermal range) | SEFSC Caribbean Fisheries Branch otolith ageing data | assessment values | 0.11 (0.09–0.13) | #4 of 19 | — |
| Assessment reference points / benchmarks | SEDAR 91 St. Thomas/St. John (2025): MSY proxy 58.93 t = 129,918 lb whole weight (SAR Table 8.4; used in calibration); ACL 133,207 lb | — | real (calibration anchor) | not in prior (posterior only) |  | +42% median; interval ×5.04 |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.05 (0.03–0.07) | #9 of 19 | — |
| Length compositions (catch) | SEDAR 91 STT/STJ TIP carapace lengths (assessment inputs) | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.11 (0.09–0.13) | #4 of 19 | — |

#### Queen conch (harvest prohibited in federal waters)

Species: *Aliger gigas*. Model group: `queen_conch`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | none: harvest prohibited in STT/STJ federal waters; territorial landings not in the public ACL series | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | none (unharvested in the model) | n/a |  | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | n/a |  | — |
| Fishery-independent abundance / biomass | no STT/STJ survey in the public record (the 2010–2011 SEFSC survey, Doerr & Hill 2018, covered NE St. Croix); SEAMAP-C and DPNR conch surveys (Gordon 2002, 2010) | DPNR/UVI survey data (unpublished) | not available (prior only) | n/a |  | — |
| Life history (natural mortality, growth, maturity, selectivity) | SEDAR 14 (St. Croix growth L∞ 241.7 mm, K 0.42; meat weight–length; adult M 0.52 at 4.25 yr); Stoner & Ray-Culp 2000 (mating ceases below ~50 adults/ha) | SEFSC Caribbean Fisheries Branch otolith ageing data | SEDAR 14 values (per-recruit x 0.28, M 0.4); maturity length and Allee threshold 0.2 K assumed; unharvested | n/a |  | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | n/a |  | — |
| Length compositions (catch) | SEDAR 14; Doerr & Hill (2018) shell length and lip thickness | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | n/a |  | — |

#### Triggerfish (queen triggerfish)

Species: *Balistes vetula*. Model group: `queen_triggerfish`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | SEDAR80-WP-10 (STT/STJ QT landings and trips by gear 2000–2019); NOAA ACL monitoring (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real (published); gear split published | 0.12 (0.06–0.20) | #4 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.12 (0.06–0.20) | #4 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.61 (0.54–0.70) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | STT/STJ QT SAR 2024 (M 0.18, K 0.15, Linf 43 cm, L50 21.4 cm); SEDAR80-RD02 (USVI age and growth) | SEFSC Caribbean Fisheries Branch otolith ageing data | assessment values | 0.17 (0.13–0.22) | #3 of 19 | — |
| Assessment reference points / benchmarks | STT/STJ QT SAR 2024: OFL 283,918 lb (2024) and 193,378 lb (2025), declining to 148,223 lb by 2027 (not an equilibrium proxy; comparison only); ABC 97,809; ACL 92,919 lb | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.12 (0.04–0.22) | #7 of 19 | — |
| Length compositions (catch) | SEDAR 80 STT/STJ TIP lengths (assessment inputs) | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.17 (0.13–0.22) | #3 of 19 | — |

#### Parrotfish 2

Species: princess, queen, redband, redfin, redtail, stoplight, striped parrotfish. Model group: `parrotfish_2`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.29 (0.25–0.33) | #3 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.34 (0.28–0.43) | #2 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.00–0.02) | #4 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.34 (0.28–0.43) | #2 of 19 | — |

#### Parrotfish 1 (harvest prohibited)

Species: blue, midnight, rainbow parrotfish. Model group: `parrotfish_1`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | none (harvest prohibited) | — | zero (prohibited) | n/a |  | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | n/a |  | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rare in counts); NCEI 0172377 parrotfish 2001–2016 | TCRMP fish data (UVI, by request) | not available (prior only) | n/a |  | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | n/a |  | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | n/a |  | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | n/a |  | — |

#### Surgeonfish

Species: blue tang, doctorfish, ocean surgeonfish. Model group: `surgeonfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.01) | — | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.01) | — | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.23 (0.19–0.28) | #2 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.57 (0.49–0.65) | #1 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.01) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.57 (0.49–0.65) | #1 of 19 | — |

#### Grunts 1, 2

Species: white grunt, bluestriped grunt, white margate. Model group: `grunts`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.02 (0.01–0.02) | #5 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.02 (0.01–0.02) | #5 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.44 (0.39–0.50) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.14 (0.11–0.17) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.01–0.03) | #11 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.14 (0.11–0.17) | #3 of 19 | — |

#### Snapper 3 (shallow)

Species: lane, mutton snapper. Model group: `snappers_shallow`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.01 (0.01–0.02) | #11 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.01 (0.01–0.02) | #11 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.55 (0.48–0.64) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.18 (0.16–0.22) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.03 (0.02–0.04) | #7 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.18 (0.16–0.22) | #3 of 19 | — |

#### Snapper 4

Species: yellowtail snapper. Model group: `yellowtail_snapper`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.20 (0.17–0.23) | #2 of 19 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.08 (0.07–0.09) | #5 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.02–0.03) | #11 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.08 (0.07–0.09) | #5 of 19 | — |

#### Snapper 1, 2 (deep)

Species: black, blackfin, silk, vermilion, queen snapper. Model group: `snappers_deep`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.35 (0.31–0.40) | #1 of 19 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.19 (0.16–0.22) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.01–0.02) | #11 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.19 (0.16–0.22) | #3 of 19 | — |

#### Grouper 3–5

Species: coney, red hind, black, red, tiger, yellowfin, misty, yellowedge grouper. Model group: `groupers_shallow`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.06 (0.05–0.08) | #4 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.06 (0.05–0.08) | #4 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.47 (0.40–0.55) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.17 (0.14–0.20) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.02–0.03) | #9 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.17 (0.14–0.20) | #3 of 19 | — |

#### Non-FMP trap bycatch: squirrelfishes

Species: longspine squirrelfish and others. Model group: `squirrelfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019; goatfishes none); not in the STT/STJ FMP, not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.01 (0.00–0.01) | #8 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.01 (0.00–0.01) | #8 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.35 (0.31–0.40) | #2 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.16 (0.14–0.19) | #3 of 19 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.00–0.02) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.16 (0.14–0.19) | #3 of 19 | — |

#### Angelfish

Species: French, gray, queen angelfish. Model group: `angelfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.05 (0.04–0.06) | #4 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.05 (0.04–0.06) | #4 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.40 (0.35–0.47) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.26 (0.21–0.31) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.01–0.05) | #5 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.26 (0.21–0.31) | #3 of 19 | — |

#### Dolphinfish and wahoo

Species: *Coryphaena hippurus*, *Acanthocybium solandri*. Model group: `pelagics`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring, STT/STJ FMP (dolphinfish, wahoo 2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | none (highly migratory); ICCAT/regional CPUE | TCRMP fish data (UVI, by request) | not available (prior only) | 0.35 (0.30–0.41) | #1 of 19 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.15 (0.13–0.17) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.01 (0.01–0.01) | #11 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.15 (0.13–0.17) | #3 of 19 | — |

#### Non-FMP trap bycatch: boxfishes

Species: trunkfishes, cowfishes. Model group: `boxfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019; goatfishes none); not in the STT/STJ FMP, not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.29 (0.25–0.34) | #3 of 19 | +0% median; interval ×1.01 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.29 (0.25–0.34) | #3 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.11 (0.03–0.22) | #5 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.38 (0.31–0.46) | #2 of 19 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.14 (0.03–0.30) | #4 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.38 (0.31–0.46) | #2 of 19 | — |

#### Non-FMP trap bycatch: goatfishes

Species: spotted, yellow goatfish. Model group: `goatfishes`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA historical ACL monitoring, Reef Fish FMP (2012–2019; goatfishes none); not in the STT/STJ FMP, not monitored after 2019 | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2019; 2020–2024 assumed = 2016–2019 mean; earlier years from all-species totals x composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.38 (0.33–0.44) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.19 (0.16–0.23) | #3 of 19 | — |
| Assessment reference points / benchmarks | none | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.00 (0.00–0.00) | — | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.19 (0.16–0.23) | #3 of 19 | — |

#### Wrasses

Species: hogfish. Model group: `wrasses_hogfish`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.03 (0.01–0.05) | #6 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.03 (0.01–0.05) | #6 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.41 (0.37–0.45) | #1 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.30 (0.25–0.35) | #3 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.04 (0.02–0.07) | #9 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.30 (0.25–0.35) | #3 of 19 | — |

#### Jacks

Species: blue runner. Model group: `jacks`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.00 (0.00–0.00) | — | — |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.00 (0.00–0.00) | — | — |
| Fishery-independent abundance / biomass | NCRMP RVC (rarely encountered in point counts) | TCRMP fish data (UVI, by request) | not available (prior only) | 0.14 (0.12–0.17) | #2 of 19 | — |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.06 (0.05–0.07) | #5 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.02 (0.02–0.03) | #11 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.06 (0.05–0.07) | #5 of 19 | — |

#### Porgies

Species: jolthead, saucereye, sheepshead porgy, sea bream. Model group: `porgies`.

| Data requirement | Public sources | Private / confidential sources | Status in model | Sobol' ST (90% CI) | Rank | Posterior influence (remove source) |
|---|---|---|---|---|---|---|
| Commercial landings by year and gear | NOAA ACL monitoring: historical Reef Fish FMP units (2012–2019) and STT/STJ FMP units (2020–2024) | SEFSC Caribbean Commercial Landings (USVI DPNR/DFW commercial catch reports: species x gear x trip, confidential under the rule of three); SEFSC Trip Interview Program (TIP) length and weight samples; DPNR license and reporting-compliance records | real 2012–2024 (complex level); 1983–2011 from all-species totals x 2012–2016 composition (assumption); gear split assumed | 0.14 (0.09–0.22) | #4 of 19 | +0% median; interval ×1.00 |
| Fishing effort (trips, traps hauled, soak time, dive hours) | SEDAR80-WP-10 Table 5 (all-species trips by gear, 2000–2019) | SEFSC/DPNR commercial trip reports; DPNR licenses | real 2000–2019 (all species); other years derived from landings (assumption) | 0.14 (0.09–0.22) | #4 of 19 | — |
| Fishery-independent abundance / biomass | NCRMP St. Thomas/St. John reef visual census (NCEI archive; biennial 2013–2021, 2023+ pending); NCCOS biogeography surveys 2001–2012; TCRMP (UVI) | TCRMP fish data (UVI, by request) | real: NCRMP 2013–2019 anchor the energy share; 2021 held out for validation | 0.39 (0.34–0.46) | #2 of 19 | survey anchors biomass in every draw (see Sobol') |
| Life history (natural mortality, growth, maturity, selectivity) | FishBase v24.07 (growth, length-weight, Then et al. M, AquaMaps thermal range); SEDAR80-RD08 life-history synthesis | SEFSC Caribbean Fisheries Branch otolith ageing data | FishBase-derived priors (per-recruit x, M) | 0.39 (0.32–0.48) | #1 of 19 | — |
| Assessment reference points / benchmarks | ACL only (STT/STJ FMP; NOAA ACL monitoring); no assessment | — | comparison only | not in prior (posterior only) |  | — |
| Habitat use and diet | Randall (1967); FishBase/SeaLifeBase; NCRMP strata | Telemetry and gut-content studies (unpublished) | expert-informed preferences (CV 0.2); Opitz/Randall diets | 0.08 (0.03–0.15) | #8 of 19 | — |
| Length compositions (catch) | SEDAR data-workshop summaries where assessed | SEFSC TIP database (confidential) | used only to derive selectivity (assumption 15 cm) | 0.39 (0.32–0.48) | #1 of 19 | — |

### 4. Summary matrix: Sobol' total-order index by FMP unit and data type

| FMP unit | Biomass surveys | Life history (x, M, P/B) | Landings and expansion | Habitat use and diet | Primary production and transfer |
|---|---|---|---|---|---|
| Spiny lobster | 0.25 (0.22–0.29) | 0.11 (0.09–0.13) | 0.00 (0.00–0.01) | 0.05 (0.03–0.07) | 0.32 (0.28–0.38) |
| Queen conch (harvest prohibited in federal waters) | n/a | n/a | n/a | n/a | n/a |
| Triggerfish (queen triggerfish) | 0.61 (0.54–0.70) | 0.17 (0.13–0.22) | 0.12 (0.06–0.20) | 0.12 (0.04–0.22) | 0.17 (0.06–0.31) |
| Parrotfish 2 | 0.29 (0.25–0.33) | 0.34 (0.28–0.43) | 0.00 (0.00–0.00) | 0.01 (0.00–0.02) | 0.00 (0.00–0.01) |
| Parrotfish 1 (harvest prohibited) | n/a | n/a | n/a | n/a | n/a |
| Surgeonfish | 0.23 (0.19–0.28) | 0.57 (0.49–0.65) | 0.00 (0.00–0.01) | 0.00 (0.00–0.01) | 0.01 (0.00–0.02) |
| Grunts 1, 2 | 0.44 (0.39–0.50) | 0.14 (0.11–0.17) | 0.02 (0.01–0.02) | 0.02 (0.01–0.03) | 0.04 (0.02–0.06) |
| Snapper 3 (shallow) | 0.55 (0.48–0.64) | 0.18 (0.16–0.22) | 0.01 (0.01–0.02) | 0.03 (0.02–0.04) | 0.08 (0.05–0.11) |
| Snapper 4 | 0.20 (0.17–0.23) | 0.08 (0.07–0.09) | 0.00 (0.00–0.00) | 0.02 (0.02–0.03) | 0.56 (0.49–0.64) |
| Snapper 1, 2 (deep) | 0.35 (0.31–0.40) | 0.19 (0.16–0.22) | 0.00 (0.00–0.00) | 0.01 (0.01–0.02) | 0.36 (0.31–0.42) |
| Grouper 3–5 | 0.47 (0.40–0.55) | 0.17 (0.14–0.20) | 0.06 (0.05–0.08) | 0.02 (0.02–0.03) | 0.06 (0.03–0.08) |
| Non-FMP trap bycatch: squirrelfishes | 0.35 (0.31–0.40) | 0.16 (0.14–0.19) | 0.01 (0.00–0.01) | 0.01 (0.00–0.02) | 0.02 (0.00–0.03) |
| Angelfish | 0.40 (0.35–0.47) | 0.26 (0.21–0.31) | 0.05 (0.04–0.06) | 0.02 (0.01–0.05) | 0.04 (0.02–0.06) |
| Dolphinfish and wahoo | 0.35 (0.30–0.41) | 0.15 (0.13–0.17) | 0.00 (0.00–0.00) | 0.01 (0.01–0.01) | 0.42 (0.36–0.49) |
| Non-FMP trap bycatch: boxfishes | 0.11 (0.03–0.22) | 0.38 (0.31–0.46) | 0.29 (0.25–0.34) | 0.14 (0.03–0.30) | 0.17 (0.07–0.31) |
| Non-FMP trap bycatch: goatfishes | 0.38 (0.33–0.44) | 0.19 (0.16–0.23) | 0.00 (0.00–0.00) | 0.00 (0.00–0.00) | 0.01 (0.00–0.01) |
| Wrasses | 0.41 (0.37–0.45) | 0.30 (0.25–0.35) | 0.03 (0.01–0.05) | 0.04 (0.02–0.07) | 0.07 (0.03–0.12) |
| Jacks | 0.14 (0.12–0.17) | 0.06 (0.05–0.07) | 0.00 (0.00–0.00) | 0.02 (0.02–0.03) | 0.61 (0.53–0.71) |
| Porgies | 0.39 (0.34–0.46) | 0.39 (0.32–0.48) | 0.14 (0.09–0.22) | 0.08 (0.03–0.15) | 0.12 (0.06–0.20) |

Notes: indices of grouped factors are summed (an upper bound on their joint total effect). Groups outside the trap focus (queen conch, yellowtail, deepwater snappers, jacks, pelagics) are carried in the food web but not calibrated, so their sensitivities describe prior uncertainty only.



# Appendix G. Software and reproducibility {-}

CaribTTM is an R package. Its source files and exported functions are listed below.

* `acquire.R`: domain_bbox, annualize_grid, erddap_griddap_url, parse_erddap_csv, fetch_erddap_series, erddap_info, erddap_time_coverage, erddap_lat_descending, ocean_source_catalog, fetch_npp_ensemble, fetch_opendap_series, fetch_copernicus_series, fetch_nccos_habitat_areas, nccos_class_map, map_habitat_classes, fetch_hurdat2, parse_hurdat2, hurricane_disturbances, acquire_project_data
* `acquire_sources.R`: erddap_meta, fetch_erddap_timeseries, vgpm_npp, day_length, fetch_vgpm_ensemble, cmip6_catalog, fetch_cmip6_series, cmip6_delta_projection, fetch_bathymetry, light_limited_npp, fetch_afai_index
* `decision.R`: catch_msy, method_comparison, value_of_information, mp_status_quo, mp_fixed, mp_spf_ceiling, mp_cpue_hcr, default_mps, run_mse
* `example.R`: ttm_example_project, write_ttm_templates
* `forcing.R`: scenario_names, build_covariates, build_drivers, env_multipliers, aggregate_gridded_covariate, read_gridded_netcdf
* `inputs.R`: ttm_pools, ttm_default_settings, read_ttm_project, validate_ttm_project
* `internal_helpers.R`: print.ttm_project
* `life_history.R`: lm_from_linf, per_recruit_xmsy, life_history_xmsy, pt_shape
* `ncrmp.R`: read_ncrmp_fish, ncrmp_stratified_biomass, ncrmp_to_inputs
* `parameters.R`: rlnorm_cv, rbeta_cv, draw_parameters, group_trophic_level
* `plots.R`: ttm_palette, ttm_status_palette, plot_energy_budget, plot_reference_points, plot_scenario_status, plot_trajectories, plot_effort_ceilings, plot_habitat_drivers, plot_sir, save_standard_plots, plot_environment, plot_disturbances, plot_sensitivity, plot_validation, plot_loo_benchmarks, plot_eco_indices, plot_ensemble, plot_method_comparison, plot_voi, plot_mse, plot_sobol
* `processes.R`: optional_processes, set_processes, process_status
* `psis.R`: psis_smooth
* `recruitment.R`: draw_rec_devs, condition_rec_devs
* `robustness.R`: sensitivity_analysis, sir_diagnostics, self_test, ecosystem_overfishing_indices, run_structural_ensemble, default_structural_variants, optional_process_variants
* `run.R`: run_ttm, focus_groups, has_driver_uncertainty, index_nll, benchmark_nll, catch_feasibility_nll, apply_sir, prior_results, prior_reference_points, print.ttm_results, regenerate_pars
* `simulate.R`: simulate_ttm
* `sobol.R`: sobol_factors, sobol_analysis, sobol_estimate
* `summaries.R`: get_metric, summarize_timeseries, reference_points, aggregate_mmsy, gear_allocation, ecosystem_indicators, benchmark_comparison, write_spf_inputs, process_diagnostics
* `units.R`: productivity_units, convert_productivity, t_to_lb, lb_to_t
* `validation.R`: validate_out_of_sample, loo_benchmarks, retrospective_peel

To reproduce the St. Thomas results, run from the repository root:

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


