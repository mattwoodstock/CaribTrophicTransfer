# Data Needs: Status and Remaining Gaps (St. Thomas Case Study)

The St. Thomas project (St. Thomas/St. John district) uses **public data** in place of almost all earlier placeholders: published landings, effort, expansion factors, survey biomass, assessment benchmarks and life history. This page records what was replaced, what remains assumed, and what is still needed. The spreadsheet `Projects/StThomas_Trap/data/input_inventory.xlsx` lists every input cell as available, partly available or still to gather.

The full list of requirements, with likely public and private sources for every FMP unit and the model's formal (Sobol') sensitivity to each source, is in **[Data Requirements, Sources and Model Sensitivity](data_requirements.md)**. Priorities below follow that analysis.

## A. Replaced with public data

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

## B. Still assumed (flagged in `data_status`)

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
