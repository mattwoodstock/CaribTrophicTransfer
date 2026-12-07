# St. Croix inputs: `data/` and `data_assumed/`

| Directory | Contents | Runs? |
|---|---|---|
| `data_assumed/` | The complete input set. It includes expert-judgement values, reconstructed series and placeholder CVs. | Yes (default for the run scripts) |
| `data/` | The same files with every assumed cell left blank. Values here come from publications, surveys, assessments and data products, or are derived from them by a documented method. | Not until its blanks are filled |

`data_assumed/assumption_register.csv` lists every cell that is blank in `data/`. Each row gives:
- the file, row and column;
- the assumed value used in `data_assumed/`;
- the category;
- the basis for the value.

The three categories are:

* **expert**: expert judgement, or a magnitude with no recorded source. Examples:
  - habitat preferences;
  - initial depletion and refuge dependence;
  - open-recruitment and nursery-dependence strengths;
  - the conch Allee threshold;
  - the fraction of NPP entering the food web;
  - placeholder environmental-response magnitudes;
  - expert gear splits of published landings;
  - survey detectability priors.
* **reconstructed**: series built from another series. Examples:
  - pre-2012 landings (all-species totals × later composition);
  - filled confidential cells;
  - carried-forward years;
  - effort reconstructed from landings per trip;
  - placeholder or extrapolated covariates.
* **placeholder_cv**: an uncertainty set by convention rather than estimated (process SD, partition CV, benchmark calibration CV, nominal-CPUE CV and the CV settings).

Meta-analytic values stay in `data/`, with their source in the notes. These include:
- recruitment variability, σR 0.6 and ρ 0.4 (Thorson et al. 2014);
- steepness inside the per-recruit priors;
- carbon:wet-weight conversion (Pauly & Christensen 1995);
- transfer efficiency.

Values derived from data also stay. Examples:
- per-recruit x_msy and B_MSY/K;
- M = P/B for unfished groups;
- m_nat_cv from the secondary trait database;
- response baselines set to the 1983–2024 covariate mean.

## Working with the two directories

```bash
# regenerate data/ (and the register) after editing data_assumed/
Rscript Projects/StCroix_Trap/data-raw/life_history/apply_secondary_traits.R
Rscript Projects/StCroix_Trap/data-raw/build_data_split.R

# run on the complete set (default)
Rscript Projects/StCroix_Trap/run_stcroix.R 100

# run on documented values only, once data/ is filled
TTM_DATA_DIR=data Rscript Projects/StCroix_Trap/run_stcroix.R 100
```

`build_data_split.R` overwrites `data/`. Once you start filling `data/` by hand, stop running it, or move your edits into `data_assumed/` first.

`read_ttm_project()` stops at the first missing value and names the file, row and column. The register gives the full list of blanks in one place.

## Secondary life-history database

`data-raw/life_history/` holds the secondary trait database, built by `build_secondary_traits.py`:

| File | Contents |
|---|---|
| `secondary_trait_database.csv` | All records, long format |
| `secondary_traits_by_species.csv` | Preferred value per species × parameter |
| `secondary_traits_by_group.csv` | Model-group medians |

The database combines two sources:
* **Stevens et al. (2019) Table 5**: 84 species, with lengths in mm FL unless the length-type column says otherwise.
* **U.S. Caribbean primary sources** (`sources/caribbean_primary_lh.csv`):
  - SEDAR 84 data-workshop papers;
  - Rivera Hernández & Shervette (2024) for queen triggerfish and parrotfish longevity;
  - Sadovy et al. (1992) for red hind;
  - SEDAR 91 and Atherley et al. (2021) for spiny lobster;
  - SEDAR 14 for queen conch.

Rules:
- U.S. Caribbean values take precedence over the Stevens compilation.
- Derived values give their method in the `method` column:
  - M_tmax = 4.899 tmax^−0.916 (Then et al. 2015);
  - M_growth = 4.118 K^0.73 L∞(cm)^−0.33 (Then et al. 2015, fishes only);
  - Lm/L∞.
