<!-- results narrative -->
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
