# Data Requirements, Sources and Model Sensitivity

This document lists every data requirement of CaribTTM for the St. Thomas trap fishery (St. Thomas/St. John district). For each Fishery Management Plan (FMP) unit it gives the likely **public** and **private (confidential or unpublished)** sources, the **current status** of the input in the model, and the model's **sensitivity** to it. The tables are generated from the project inputs and the model outputs by `docs/data_requirements/build_data_requirements.R`.

**How sensitivity is measured.** Two complementary formal analyses are reported:

1. **Global (prior) sensitivity: Sobol' total-order index (ST).** This is the share of the variance of log reference-year MMSY that a data source's uncertainty explains, including its interactions with other inputs (Saltelli et al. 2010; Jansen 1999). It comes from a grouped Saltelli design with one factor per data source, and 90% bootstrap intervals are shown in parentheses. Values range from 0 (no influence) to 1 (all variance). ST answers the question: **how much uncertainty would remain if we learned everything except this data source?**
2. **Posterior data influence (leave-one-source-out).** Each likelihood component of the calibrated model is removed in turn: the lobster MSY proxy and each group's catch-feasibility constraint. The posterior is re-weighted, and the shift of the posterior median MMSY and the change in interval width are reported. This answers: **how much does this data source currently drive the calibrated answer?** NCRMP surveys are not likelihood terms. They set each surveyed group's biomass inside every draw (survey-anchored partitioning), so their influence is measured by the Sobol' `biomass surveys` factor.

The two measures can disagree, and that is informative. A data source can matter a great deal in the prior (large ST) yet already be well constrained in the posterior by another source, or the reverse.

Sobol' runs and settings: `Projects/StThomas_Trap/run_sobol.R`; methods: Technical Memorandum, chapter "Uncertainty, calibration, validation and robustness", and Model Description §21–22.

## Complete list of data requirements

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

## 1. Overall ranking: which data sources matter most for total trap-fishery MMSY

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

## Key findings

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

## 2. Ecosystem-level data requirements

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

## 3. Data requirements and sources by FMP unit

Sensitivity columns give the Sobol' total-order index of **that unit's** log MMSY to each data source (90% bootstrap interval) and its rank among the 21 data-source factors. For groups without a survey, the `biomass surveys` factor is the uncertainty of the biomass prior that a survey would replace. The last column gives the posterior effect of removing the unit's own catch-feasibility constraint or assessment benchmark from the calibration.

### Spiny lobster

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

### Queen conch (harvest prohibited in federal waters)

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

### Triggerfish (queen triggerfish)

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

### Parrotfish 2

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

### Parrotfish 1 (harvest prohibited)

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

### Surgeonfish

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

### Grunts 1, 2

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

### Snapper 3 (shallow)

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

### Snapper 4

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

### Snapper 1, 2 (deep)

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

### Grouper 3–5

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

### Non-FMP trap bycatch: squirrelfishes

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

### Angelfish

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

### Dolphinfish and wahoo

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

### Non-FMP trap bycatch: boxfishes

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

### Non-FMP trap bycatch: goatfishes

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

### Wrasses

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

### Jacks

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

### Porgies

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

## 4. Summary matrix: Sobol' total-order index by FMP unit and data type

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

