<!-- results narrative -->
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
