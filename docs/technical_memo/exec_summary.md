<!-- executive summary -->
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
