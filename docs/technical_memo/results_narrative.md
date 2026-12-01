<!-- results narrative -->
## Summary of results

**Data.** This run uses public St. Croix data in place of the earlier placeholders:
* landings and trips by gear (SEDAR80-WP-10, SEDAR91-DW-09, NOAA ACL monitoring 2012–2024);
* the RD17 expansion factor (1.41 ± 32%);
* NCRMP stratified biomass for 12 reef-fish groups (2015–2019 anchor the energy partition; 2021 is held out);
* equilibrium MSY proxies for lobster (127,000 lb) and queen triggerfish (22,025 lb).

Real landings are far below the earlier placeholders. The earlier conclusion that hogfish and porgies were choke groups at current effort was an artefact of those placeholders: real wrasse landings are about 100 lb yr⁻¹.

**Calibration.** The run used 18,000 prior draws in three adaptive rounds of 6,000 and took 84 minutes on four cores. Survey anchoring makes each draw about five times as costly as before.
* Anchoring raised the effective sample size (ESS) from 1–2 (when all 12 surveys were likelihood terms) to a final ESS of 168, with 451 unique draws among 2,000 resamples.
* The Pareto shape is k̂ = 0.68: acceptable, so the smoothed weights are used. The largest weight is 1.5%.
* The residual survey misfit after anchoring is penalized (SD 0.1). This removed the 4.7% of retained draws whose stock was already collapsed before the survey years.

**Assessed stocks.**
* **Spiny lobster:** median MMSY 137,717 lb (90% interval 94,740–200,312), 1.08× the MSY proxy and 0.84× the OFL. Expanded catch is 39,058 lb, B/B_MSY 2.41, P(overfishing) < 0.001.
* **Queen triggerfish:** median MMSY 27,927 lb (21,116–39,505), 1.27× the MSY proxy. Catch is 6,428 lb, B/B_MSY 2.19, P(overfishing) < 0.001.

**Trap groups.** All 13 calibrated groups are lightly exploited. B/B_MSY is 1.98 (shallow snappers) to 3.42 (Parrotfish 2), and P(overfishing) is zero except for porgies (0.03). The lowest ratios of MMSY to catch are:
* porgies: 551 lb against 268 lb;
* shallow snappers: 28,858 against 6,733;
* groupers: 64,011 against 7,278;
* queen triggerfish: 27,927 against 6,428.

The herbivore complexes are far from their limits: Parrotfish 2 MMSY is 421,000 lb against catch of 28,745 and an ACL of 72,365. Uncalibrated groups (conch, yellowtail, deepwater snappers, jacks, pelagics) are reported without a status. Pelagic catch (47,000 lb) exceeds the local-shelf MMSY (26,000 lb) because dolphinfish and wahoo are regional stocks, which the island energy budget is not designed to represent.

**Gears.** Effort ceilings, as multipliers of 2022–2024 effort:

| Gear | Ceiling at median MMSY (90%) | Ceiling at P* target | Choke group |
|---|---|---|---|
| Traps | 1.94 (1.03–3.67) | 1.69 | porgies (68% of draws) |
| Dive | 3.07 (1.97–5.25) | 2.91 | spiny lobster (55%) |
| Hook and line | 1.94 (1.03–4.56) | 1.70 | porgies (75%) |
| Other | 4.59 (2.65–7.95) | 4.20 | queen triggerfish (100%) |

Porgies bind first for traps and hook-and-line. They are a small group with sparse survey data (porgies were absent from the 2015 NCRMP survey), so this ceiling is the least certain.

**Processes.**
* No-take areas leave 82–87% of each focus group's biomass fishable.
* Ghost fishing removed the equivalent of 0.7% (lobster) to 10% (boxfishes) of landings over 1983–2024.
* Nursery indices changed by less than 3% over the history.

**Scenarios** (2043–2045, against Baseline):
* **SSP5-8.5** lowers MMSY by 23% for lobster, 46% for Parrotfish 2, 19% for queen triggerfish and shallow snappers, and 21% for angelfishes. SSP2-4.5 roughly halves these losses.
* **Combined stress** has about the same effect as SSP5-8.5. It also raises shallow-snapper P(overfishing) from 0.006 to 0.026.
* **Open-access effort dynamics** raise P(overfishing) to 0.11 for lobster, 0.09 for queen triggerfish and 0.09 for shallow snappers. All other scenarios leave the calibrated groups below 3%.
* **Native seagrass loss** (2% per year) lowers lobster MMSY by 12% and shallow snappers by 19% through the nursery pathway.

**Validation.**
* **Held-out NCRMP 2021 biomass:** 11 of 12 groups lie inside the 90% predictive interval. The exception is queen triggerfish: its 2021 survey biomass (892 t) is far above the predicted median of 181 t (90% 48–671 t). The 2015–2019 surveys gave no sign of this jump.
* **Held-out trend series:**
  - QT nominal CPUE is covered at 90% (MASE 0.92, anomaly correlation 0.59).
  - Lobster CPUE is covered at 90% but is not tracked (MASE 1.85, correlation −0.28).
  - The QT visual-survey index is covered at 90% (0.93) but is not tracked (correlation −0.52).

  Nominal CPUE under hyperstability carries weak trend information, so trend skill is not expected.
* **Leave-one-benchmark-out:**
  - Without its proxy, lobster is predicted at 257,000 lb (90% 84,000–976,000). The proxy lies inside this wide interval.
  - Queen triggerfish is predicted at 72,000 lb (32,000–175,000), 3.3× the assessment's 22,025 lb, outside the interval.

  The survey-anchored model sees more queen triggerfish biomass than the assessment implies. Either NCRMP detectability for this species is higher than the habitat-use prior assumes, or its yield fraction is lower.
* **Simulation self-test:** 90% interval coverage 0.88–0.93 across the 13 groups. Median bias is within ±9% except wrasses (+21%).

**Formal sensitivity (Sobol').** 6,600 model evaluations (N = 300, 20 data-source factors), each with survey anchoring. For total trap-focus MMSY, total-order indices are:
* biomass surveys (sampling error and detectability): 0.54;
* natural mortality: 0.18;
* per-recruit life history x: 0.16;
* competitor biomass: 0.08;
* transfer efficiency and benthic NPP: 0.05 each.

First-order indices sum to 0.93, so effects are close to additive. By unit:
* Survey biomass is the top source for 15 of 18 units.
* Landings matter for shallow snappers and angelfishes (ST 0.31), whose reconstructed historical catch puts some draws near collapse.
* Process error matters for queen triggerfish, shallow snappers, groupers and angelfishes.
* For lobster and the unsurveyed units, the energy budget (NPP, transfer efficiency, P/B, competitor biomass) matters.

The earlier quantile-binning value-of-information analysis agrees: biomass surveys first (59% of first-order variance), then natural mortality and life history.

**Posterior data influence.**
* The assessment MSY proxies dominate their own stocks. Removing the queen triggerfish proxy raises its median 2.6-fold and widens its interval 7.3×. Removing the lobster proxy raises lobster's median by 79% and widens it 8×.
* Each catch-feasibility constraint shifts its group's median by less than 7%.

**Structural uncertainty.** Each of the 14 structural variants was calibrated separately (1,500 draws in three rounds; 131 minutes on four cores). ESS was 25–42 for every variant except `gulland_PB` (3). The anchored stocks are robust:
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
* queen triggerfish: 28,300 lb (TTM 27,900; OFL 22,800);
* lobster: 117,000 lb (TTM 138,000; OFL 164,000).

It also agrees for angelfishes, grunts, porgies and groupers (TTM/CMSY 0.9–1.5), and for shallow snappers (0.71). It is far lower for squirrelfishes, wrasses and goatfishes (ratio 13–91). Their landings are tiny, and a catch-only method cannot see production that is not being harvested.

**Management strategy evaluation** (150 operating models, 2036–2045). The probability that any focus group falls below 0.5 B_MSY in some year:

| Procedure | Probability | Median focus catch (lb) | Effort multiplier |
|---|---|---|---|
| Status quo | 0.13 | 119,000 | 1.02 |
| 25% trap reduction | 0.13 | 110,000 | 0.96 |
| SPF effort-ceiling rule | 0.15 | 236,000 | 2.46 |
| SPF rule, +50% biased assessment | 0.18 | 313,000 | 3.16 |
| Catch-rate rule | 0.15 | 190,000 | 1.63 |

The risk comes almost entirely from shallow snappers (8% of operating models) and angelfishes (5%). It is the same under every procedure, so trap effort does not drive it. These operating models have stocks that decline under projected conditions and historical landings regardless of trap management. The Baseline projection shows the same pattern at a lower rate (2.2% for shallow snappers), and the difference between the two rates has not yet been resolved. The ceiling rule roughly doubles focus-group catch for a two-point increase in risk. A 50% optimistic assessment adds a further three points.

**Ecosystem overfishing.** The Ryther index (0.20–0.21 t km⁻² yr⁻¹ in 2022–2024) is below the practical limit of 1. The Fogarty ratio (0.20‰) is below the 0.22–0.92‰ caution band.
