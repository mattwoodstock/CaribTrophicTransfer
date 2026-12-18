# CaribTTM: Trophic Transfer Model for island-based ecosystem assessments in the U.S. Caribbean

`CaribTTM` is an R package implementing the **trophic transfer model (TTM)** of the integrated trophic frontier framework for U.S. Caribbean fisheries (SEDAR103-DW-20; Karnauskas, Woodstock, Agar, Solis & Vandermeulen 2026). It estimates **guild- and group-level multispecies maximum sustainable yield (MMSY)** from habitat-specific benthic and satellite/ocean-model pelagic primary production. Estimates are made under prevailing oceanographic, habitat, disturbance and fishery conditions, with uncertainty propagated by Monte Carlo and conditioned on data by Sampling-Importance-Resampling (SIR). It also produces the inputs the downstream **stochastic production frontier (SPF)** and MSE need: gear-specific MMSY, gear targeting matrices, effort ceilings and choke groups.

## Highlights

* **Habitat-resolved energy.** Each mapped habitat (km² × net primary production, with unit conversion from g C, g DW, mmol O₂, …) feeds its own trophic-level pools. Species reach those pools through habitat preferences. Optionally, habitat quality (e.g., coral cover) can scale refuge-dependent carrying capacity.
* **Time-dynamic.** The model runs in annual steps:
  * SST/DHW, NPP index and other covariates act through response functions.
  * Hurricanes, bleaching and coral disease can be applied with recovery curves (optional processes).
  * Fishing feedback cascades through the trophic pools.
  * Biomass follows logistic dynamics, driven by landings in the historical period and by effort in projections.
* **Defensible MMSY.** MMSY = x · M · K, the Gulland/Schaefer form on natural mortality, with K = P/M. Group-specific x priors come from per-recruit life-history theory (growth, maturity, trap selectivity, steepness). The model reports quantiles, an OFL proxy (median), a P* target, P(overfishing), B/BMSY and energy utilization.
* **Simple baseline, optional processes.** The baseline keeps only processes with strong theory and documentable inputs. Processes whose strength cannot be measured from available data are optional and **off by default** (`process_*` settings; `process_status()`, `set_processes()`):
  * depensation (Allee effect, e.g. queen conch);
  * open recruitment (larval import, e.g., spiny lobster) and fixed immigration;
  * nursery-habitat dependence, habitat refuge and coral-cover dynamics;
  * herbivory–coral feedback;
  * ghost fishing by lost traps;
  * hurricane disturbance losses;
  * lionfish, *Sargassum* and other placeholder environmental responses;
  * white-noise process error.

  Each is run as a separate sensitivity variant (`optional_process_variants()`). No-take areas, thermal responses and effort dynamics (scenario-driven) are part of the baseline.
* **Full uncertainty.** Every parameter CV is sampled, along with observation error in covariates, landings, effort and disturbance intensities.
  * SIR uses abundance indices (with hyperstability, catchability creep or absolute-survey observation models), assessment MSY proxies and a stock-reduction catch-feasibility constraint. Absolute surveys can instead anchor each group's energy partition in every draw (survey-anchored partitioning). A formal Sobol' analysis (`sobol_analysis()`) ranks data sources by their effect on MMSY.
  * Sampling uses adaptive importance sampling with Pareto smoothing.
* **Review tools.**
  * out-of-sample validation (held-out indices, leave-one-benchmark-out, retrospective peel);
  * simulation self-test;
  * global sensitivity analysis;
  * structural ensemble;
  * an independent catch-only MSY comparator;
  * value-of-information ranking of data streams;
  * closed-loop management strategy evaluation of SPF-style harvest rules.
* **Automated data acquisition with user override.**
  * Sources: NOAA ERDDAP (Coral Reef Watch SST/DHW, OISST, satellite NPP ensemble, VIIRS chlorophyll and Kd490), MOM6-NWA12 via OPeNDAP, GLORYS12 via Copernicus Marine, NCCOS benthic habitat maps (ArcGIS REST) and NHC HURDAT2 hurricane tracks.
  * Values entered by the user always win.
* **SPF hand-off.** `write_spf_inputs()` writes all tables needed by collaborators' SPF analyses.

## Repository layout

```
R/                      package source (inputs, forcing, simulate, run/SIR, summaries, plots, acquire)
tests/testthat/         unit tests (devtools::test())
Projects/StThomas_Trap/ St. Thomas trap fishery case study, St. Thomas/St. John district
                        (data/ = public data only, data_assumed/ = complete runnable set, data-raw/, run_stthomas.R, output/)
docs/                   user manual, input dictionary, data acquisition, model description,
                        case study, references (Markdown + Quarto book)
inst/legacy/            original proof-of-concept scripts and example figures
```

## Quick start

```r
devtools::install(".")            # or devtools::load_all(".")
library(CaribTTM)

res <- run_ttm(ttm_example_project(n_draws = 200))
reference_points(res)              # group MMSY, OFL proxy, P* target, status
aggregate_mmsy(res, "guild")       # guild MMSY
gear_allocation(res)$effort_ceilings
```

St. Thomas case study (runs on `data_assumed/`; `data/` holds only publicly available values and
`data/input_inventory.xlsx` lists which inputs exist and which must still be gathered):

```bash
Rscript -e 'devtools::load_all("."); acquire_project_data("Projects/StThomas_Trap/data_assumed")'   # refresh API data
TTM_DATA_DIR=data_assumed Rscript Projects/StThomas_Trap/run_stthomas.R
```

## Documentation

| | |
|---|---|
| [User Manual](docs/user_manual.md) | installation, workflow, running, outputs, SPF hand-off |
| [Input Data Dictionary](docs/input_dictionary.md) | every input, units, defaults, St. Thomas values |
| [Ecological Review](docs/ecological_review.md) | theory, expert and stakeholder gaps, and the processes added |
| [Assumptions Register](docs/assumptions.md) | every assumption with its basis, type and test |
| [Data Acquisition & Uncertainty](docs/data_acquisition.md) | APIs, override rules, propagated uncertainties |
| [Model Description](docs/model_description.md) | equations, capabilities, assumptions |
| [St. Thomas Case Study](docs/case_study_stthomas.md) | application, results and data-replacement checklist |
| [Review Readiness](docs/review_readiness.md) | anticipated CIE critiques, evidence and open items |
| [References](docs/references.md) | literature |

Build the documentation as a book with `cd docs && quarto render`.

> **Status.** The St. Thomas case study covers the St. Thomas/St. John (STT/STJ) district, the unit in which logbook landings, SEDAR assessments, NCRMP surveys and the island-based FMP report the St. Thomas fishery. It uses public data throughout, with the remaining assumptions flagged.
>
> * **Public data:** published landings, effort and expansion factors (SEDAR documents; NOAA ACL monitoring); NCRMP reef-fish and benthic surveys; the lobster MSY proxy and queen triggerfish OFLs; NCCOS habitat areas; Coral Reef Watch SST/DHW; satellite NPP; HURDAT2 hurricanes.
> * **Still assumed:** pre-2012 landings composition, reef-fish gear splits, survey detectability and several ecological process magnitudes. Every input row carries a `data_status` flag.
> * **Two input sets:** `Projects/StThomas_Trap/data/` holds only publicly documented values (assumed cells blank), and `data/input_inventory.xlsx` lists every input as available or still to gather. `data_assumed/` fills the gaps with listed assumptions and is the set the model runs on.
> * **Headline result (assumed inputs):** spiny lobster is the binding constraint. Expanded landings are about 81% of its median MMSY (148,800 lb) and close to the SEDAR 91 MSY proxy (129,918 lb). The finfish complexes are fished at under 20% of their median MMSY. See the [case study](docs/case_study_stthomas.md).
>
> Data requirements and likely public and private sources by FMP unit, with the model's sensitivity to each, are in [Data Requirements](docs/data_requirements.md). Results are **not** management advice.

## Legacy proof-of-concept

The original randomized-data prototype and portfolio-approach example figures (generated with randomized data) are preserved in [`inst/legacy/`](inst/legacy/).

![Legacy conceptual diagram of the trophic transfer model.](./inst/legacy/Plots/TTM_Conceptual_Diagram_Detailed.png)
