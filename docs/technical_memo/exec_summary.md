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
* **Full uncertainty propagation.** NCRMP surveys anchor the energy partition of each surveyed group in every draw. Adaptive importance sampling then conditions on the assessment MSY proxies and on the feasibility of historical landings.
* **A review toolkit:**
  - a formal Sobol' sensitivity analysis by data source;
  - leave-one-source-out posterior influence;
  - out-of-sample validation against real held-out data;
  - a simulation self-test;
  - a 14-variant structural ensemble;
  - an independent catch-only comparator;
  - closed-loop management strategy evaluation.

**Main St. Croix findings.**

1. **Current catch is well below MMSY for every calibrated trap group.** Real landings are much lower than the earlier placeholders. All 13 calibrated groups are at about 2–3.4× B_MSY in 2022–2024, and the probability of overfishing at current catch is below 4% for all of them. Expanded catch of the 13 groups is about 99,000 lb yr⁻¹, against summed median MMSY of about 1.28 million lb.
2. **The assessed stocks are reproduced, but surveys and the queen triggerfish assessment disagree on scale.**
   * Lobster MMSY is 138,000 lb (90% 95,000–200,000) against its MSY proxy of 127,000.
   * Queen triggerfish MMSY is 28,000 lb (21,000–40,000) against 22,025.
   * Without its proxy, the survey-anchored model puts queen triggerfish at 72,000 lb, 3.3× the assessment. Survey detectability is the likely cause.
3. **Effort could rise before any group binds.** The median effort ceilings are 1.9× current effort for traps and hook-and-line (choke: porgies, in 68–75% of draws) and 3.1× for diving (choke: spiny lobster). Porgies are small and lightly surveyed, so this ceiling is the least certain.
4. **Climate is the largest projected stressor.** By 2043–2045 under SSP5-8.5, MMSY falls by about 46% for Parrotfish 2, 23% for spiny lobster and about 20% for queen triggerfish, shallow snappers and angelfishes. Open-access effort raises the probability of overfishing of lobster, queen triggerfish and shallow snappers from under 1% to 9–11%.
5. **The ecosystem is not overfished** by Link & Watson's (2019) criteria. The Ryther index is 0.20–0.21 t km⁻² yr⁻¹ and the Fogarty ratio 0.20‰ in 2022–2024, both below their thresholds.
6. **What would most improve the estimates.** The formal Sobol' analysis ranks the data sources:
   * Survey biomass explains 54% of the variance in total trap-fishery MMSY, mostly through survey detectability.
   * Natural mortality (18%) and the per-recruit life history (16%) come next.
   * Benthic production, transfer efficiency and competitor biomass matter for the units without surveys: lobster, deepwater snappers, yellowtail, jacks and pelagics.
   * In the calibrated posterior, the two assessment MSY proxies dominate their stocks.

   Sources by FMP unit, public and private, with each unit's sensitivity, are in *Data Requirements, Sources and Model Sensitivity*.

**Status.** The model, data pipeline and diagnostics are complete and tested. Every assumption is listed in a register with its basis and how it is tested. Remaining assumptions are flagged: pre-2012 landings composition, gear splits, survey detectability and expert-informed process magnitudes. The results are not yet management advice.
