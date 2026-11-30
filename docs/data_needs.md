# Data Needs: Status and Remaining Gaps (St. Croix Case Study)

The St. Croix project now uses **public data** in place of almost all earlier placeholders: published landings, effort, expansion factors, survey biomass, assessment benchmarks and life history. This page records what was replaced, what remains assumed, and what is still needed.

The full list of requirements, with likely public and private sources for every FMP unit and the model's formal (Sobol') sensitivity to each source, is in **[Data Requirements, Sources and Model Sensitivity](data_requirements.md)**. Priorities below follow that analysis.

## A. Replaced with public data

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

## B. Still assumed (flagged in `data_status`)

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
| B11 | Ecological-process magnitudes (nursery, herbivory, lionfish and Sargassum effects, ghost fishing, hurricane losses) | expert-informed | see [Ecological Review](ecological_review.md) | L for MMSY; M for projections |
| B12 | Recreational and subsistence removals | none | household or recreational surveys | M |

## F. Already acquired automatically (no action needed; refresh with `acquire_project_data()`)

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
