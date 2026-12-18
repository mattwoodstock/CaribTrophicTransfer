# St. Thomas/St. John inputs: `data/` and `data_assumed/`

The case study covers the St. Thomas trap fishery. Its spatial unit is the St. Thomas/St. John (STT/STJ) management district, because landings, SEDAR assessments, NCRMP surveys and the Fishery Management Plan all report the two islands together.

| Directory | Contents | Runs? |
|---|---|---|
| `data_assumed/` | The complete input set. It includes expert-judgement values, reconstructed series and placeholder CVs. | Yes (default for the run scripts) |
| `data/` | Publicly available data only: the same files with every assumed cell left blank. Values here come from publications, surveys, assessments and public data products, or are derived from them by a documented method. | Not until its blanks are filled |
| `data/input_inventory.xlsx` | Spreadsheet of every model input: what is publicly available, what is partly available, and what must still be gathered (with the suggested source). | — |

`data_assumed/assumption_register.csv` lists every cell that is blank in `data/`. Each row gives:
- the file, row and column;
- the assumed value used in `data_assumed/`;
- the category;
- the basis for the value.

**Rule:** a value stays in `data/` only if it comes from a documented source (publication, survey, assessment, data product) or from a documented derivation that uses only documented inputs. Anything chosen without a source is assumed, blanked in `data/` and listed in the register.

The four categories are:

* **expert**: expert judgement, or a magnitude with no recorded source. Examples:
  - habitat preferences;
  - initial depletion and refuge dependence;
  - open-recruitment and nursery-dependence strengths;
  - the Allee threshold;
  - the fraction of NPP entering the food web and trophic transfer efficiency (0.15);
  - reference and initial coral cover;
  - placeholder environmental-response magnitudes;
  - expert gear splits of published landings;
  - survey detectability priors;
  - per-recruit x_msy, x_msy_cv and B_MSY/K, and `life_history_draws.csv`, because they rest on assumed selectivity (length at first capture), trait CVs and steepness SD.
* **reconstructed**: series built from another series. Examples:
  - pre-2012 landings (all-species totals × later composition);
  - filled confidential cells;
  - carried-forward years;
  - effort reconstructed from landings per trip;
  - placeholder or extrapolated covariates.
* **placeholder_cv**: an uncertainty set by convention rather than estimated (process SD, partition CV, benchmark calibration CV, nominal-CPUE CV, seagrass and macroalgae NPP CVs, the CV settings, and m_nat_cv where the secondary trait database has fewer than three species).
* **statistical_tuning**: likelihood or penalty weights and decision thresholds chosen without a source (diet_concentration, index_min_cv, catch_feasibility_cv, anchor_misfit_sd, eu_safe, eu_caution).

Values that stay in `data/` because they have a documented source:
- recruitment variability, σR 0.6 and ρ 0.4 (Thorson et al. 2014);
- carbon:wet-weight conversion (Pauly & Christensen 1995);
- catch expansion (SEDAR RD17), P* (SEDAR103-DW-20), Ryther/Fogarty bounds (Link & Watson), effort creep (Palomares & Pauly), ghost background loss (Clark 2012), bleaching DHW threshold 4 (NOAA Coral Reef Watch);
- habitat NPP and its CV where the cited study gives a range or SD.

Values that stay because they are derived from documented inputs by a documented method:
- M = P/B for unfished groups (Allen 1971);
- m_nat_cv from the secondary trait database (at least three species);
- response baselines set to the 1983–2024 covariate mean.

Run-control settings (draw counts, seeds, cores, SIR rounds) are not data and stay.

To move an assumed value into `data/`, find a source, record it in `data_assumed/` (reference or notes column) and remove the rule from `build_data_split.R`. Length compositions from the TIP port sampling would give documented selectivity and let the per-recruit x_msy and B_MSY/K return to `data/`.

## Optional processes

Inputs of optional processes (Allee threshold, open recruitment, nursery and refuge dependence, coral-cover dynamics, herbivory, ghost fishing, hurricane losses, immigration, process error, placeholder environmental responses) are used only when the matching `process_*` key in `settings.csv` is TRUE. All are FALSE, so their blank cells in `data/` do not stop a run. They stay in the register because they would be assumed values if a process were switched on.

## Working with the two directories

```bash
# regenerate data/ (and the register) after editing data_assumed/
Rscript Projects/StThomas_Trap/data-raw/life_history/apply_secondary_traits.R
Rscript Projects/StThomas_Trap/data-raw/build_data_split.R
python3 -I Projects/StThomas_Trap/data-raw/build_input_inventory.py   # writes data/input_inventory.xlsx

# run on the complete set (default)
Rscript Projects/StThomas_Trap/run_stthomas.R 100

# run on documented values only, once data/ is filled
TTM_DATA_DIR=data Rscript Projects/StThomas_Trap/run_stthomas.R 100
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
  - SEDAR 14 for queen conch (kept in the database; queen conch is not a St. Thomas/St. John FMP stock and is not modelled).

Rules:
- U.S. Caribbean values take precedence over the Stevens compilation.
- Derived values give their method in the `method` column:
  - M_tmax = 4.899 tmax^−0.916 (Then et al. 2015);
  - M_growth = 4.118 K^0.73 L∞(cm)^−0.33 (Then et al. 2015, fishes only);
  - Lm/L∞.
