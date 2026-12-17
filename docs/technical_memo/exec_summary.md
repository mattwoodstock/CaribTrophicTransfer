<!-- executive summary -->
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
