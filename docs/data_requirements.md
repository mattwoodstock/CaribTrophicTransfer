# Data Requirements, Sources and Model Sensitivity

This document lists every data requirement of CaribTTM for the St. Croix trap fishery. For each Fishery Management Plan (FMP) unit it gives the likely **public** and **private (confidential or unpublished)** sources, the **current status** of the input in the model, and the model's **sensitivity** to it. The tables are generated from the project inputs and the model outputs by `docs/data_requirements/build_data_requirements.R`.

**How sensitivity is measured.** Two complementary formal analyses are reported:

1. **Global (prior) sensitivity: Sobol' total-order index (ST).** This is the share of the variance of log reference-year MMSY that a data source's uncertainty explains, including its interactions with other inputs (Saltelli et al. 2010; Jansen 1999). It comes from a grouped Saltelli design with one factor per data source, and 90% bootstrap intervals are shown in parentheses. Values range from 0 (no influence) to 1 (all variance). ST answers the question: **how much uncertainty would remain if we learned everything except this data source?**
2. **Posterior data influence (leave-one-source-out).** Each likelihood component of the calibrated model is removed in turn: the two assessment MSY proxies and each group's catch-feasibility constraint. The posterior is re-weighted, and the shift of the posterior median MMSY and the change in interval width are reported. This answers: **how much does this data source currently drive the calibrated answer?** NCRMP surveys are not likelihood terms. They set each surveyed group's biomass inside every draw (survey-anchored partitioning), so their influence is measured by the Sobol' `biomass surveys` factor.

The two measures can disagree, and that is informative. A data source can matter a great deal in the prior (large ST) yet already be well constrained in the posterior by another source, or the reverse.

Sobol' runs and settings: `Projects/StThomas_Trap/run_sobol.R`; methods: Technical Memorandum, chapter "Uncertainty, calibration, validation and robustness", and Model Description §21–22.

## Complete list of data requirements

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

## 1. Overall ranking: which data sources matter most for total trap-fishery MMSY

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

## Key findings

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

## 2. Ecosystem-level data requirements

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

## 3. Data requirements and sources by FMP unit

Sensitivity columns give the Sobol' total-order index of **that unit's** log MMSY to each data source (90% bootstrap interval) and its rank among the 21 data-source factors. For groups without a survey, the `biomass surveys` factor is the uncertainty of the biomass prior that a survey would replace. The last column gives the posterior effect of removing the unit's own catch-feasibility constraint or assessment benchmark from the calibration.

### Spiny lobster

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

### Queen conch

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

### Triggerfish (queen triggerfish)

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

### Parrotfish 2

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

### Parrotfish 1 (harvest prohibited)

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

### Surgeonfish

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

### Grunts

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

### Snapper 3, 4, 5 (shallow)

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

### Snapper 6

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

### Snapper 1, 2 (deep)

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

### Grouper 3–6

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

### Squirrelfish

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

### Angelfish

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

### Dolphinfish and wahoo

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

### Non-FMP trap bycatch: boxfishes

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

### Non-FMP trap bycatch: goatfishes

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

### Non-FMP trap bycatch: wrasses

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

### Non-FMP: jacks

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

### Non-FMP trap bycatch: porgies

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

## 4. Summary matrix: Sobol' total-order index by FMP unit and data type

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

