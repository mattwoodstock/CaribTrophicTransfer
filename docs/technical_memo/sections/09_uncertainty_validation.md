# Uncertainty, calibration, validation and robustness

## Monte Carlo propagation of input and observation uncertainty

Each Monte Carlo draw samples one complete parameter set. The sampled quantities are:

* **Habitats.** Area (lognormal, by CV), NPP (lognormal), food-web fraction and TTE (beta), and the carbon-to-wet-weight conversion.
* **Groups.** P/B, natural mortality, x, partition values, initial depletion and immigration (lognormal or beta), and open-recruitment fraction (beta).
* **Diets.** A Dirichlet draw (concentration 40).
* **Habitat preferences.** Each element is perturbed with a lognormal error (CV 0.2).
* **Environmental responses.** Sensitivities are sampled by their CVs: lionfish, *Sargassum* and the other coefficients.
* **Coral.** Bleaching mortality per DHW, coral growth and herbivory elasticity.
* **Ghost fishing.** Ghost-trap efficiency.
* **Observation errors.** Each covariate value is perturbed by its acquired standard deviation (spatial SD, between-model SD or between-algorithm spread). Each landings record and each effort record gets its own lognormal error (CV 0.2 and 0.1). The catch expansion factor is sampled (CV 0.25), and so is each hurricane's intensity (CV 0.3), plus a common multiplier on all disturbance-loss magnitudes (CV 0.5).
* **Process error.** A seed for annual process deviations.

Drivers are rebuilt for every draw, so the observation errors propagate. The draws use reproducible per-draw random-number streams (L'Ecuyer-CMRG), so results do not depend on the number of processor cores.

## Calibration by importance sampling

### Likelihood components

Draws are weighted by the likelihood of the data that inform the calibration.

1. **Assessment benchmarks.** The model's 2022–2024 MMSY for spiny lobster is compared with the stock's equilibrium MSY proxy under lognormal error with CV 0.25: 129,918 lb whole weight (58.93 t at SPR30%), SEDAR 91 STT/STJ SAR (2025) Table 8.4. The STT/STJ queen triggerfish assessment gives projected OFLs that decline from 283,918 lb (2024) to 148,223 lb (2027); they are not at equilibrium and are used for comparison only.

   Equilibrium proxies replace the OFLs used in earlier versions. An OFL is the catch at F_MSY given *current* biomass, so it equals MSY only near B_MSY. OFLs are kept for comparison only (Appendix B).
2. **Catch feasibility.** This is stock-reduction-analysis logic (Kimura & Tagart 1982; Walters et al. 2006; Martell & Froese 2013). For each focus group, the largest annual shortfall between expanded landings and the catch the simulated stock could supply is penalized as 0.5·(log(1 − shortfall)/0.25)². This bounds productivity from below: a draw whose stock collapses under the observed landings is implausible.
3. **Indices.** These are fitted with the observation model $I_t = q\,(1+c)^{t-t_0}\,B_t^{\beta}$:
   * catchability creep $c$ is 2% per year for fishery-dependent CPUE (Palomares & Pauly 2019);
   * $\beta$ allows hyperstability (Harley et al. 2001);
   * $q$ is profiled analytically for relative indices;
   * absolute survey indices (density × area) use a lognormal detectability prior on $q$.

   In the St. Thomas configuration the fishery-dependent CPUE series (QT 2000–2019, lobster 1990–2023) are held out for validation. The standardized QT NCRMP index (STT/STJ QT SAR Table 4) is used as a trend to condition recruitment deviations.

### Survey-anchored partitioning

The St. Thomas run uses 12 NCRMP absolute biomass series (2013, 2015, 2017, 2019; 2021 held out). Weighting the joint prior by all of them at once is degenerate: the effective sample size is 1–2, because almost no prior draw matches 12 independent surveys at the same time. CaribTTM therefore treats absolute surveys as **anchors** for the energy partition of the surveyed groups, not as likelihood terms.

For each draw and each anchored group:

1. **Draw the survey's detectability and sampling error.** Detectability is $q \sim \text{lognormal}(q_{prior}, 0.5)$, where $q_{prior}$ is the group's habitat-use share on the hard-bottom survey frame. Survey error is drawn from the index's CV.
2. **Compute the biomass target.** The target is $B^* = \text{geomean}(I)/q$.
3. **Solve for the partition value.** The group's log partition value is solved so that the model's mean biomass over the survey years equals $B^*$. Each iteration takes a secant step, safeguarded by a bracket that narrows every iteration, with bisection whenever a step leaves the bracket. Steps are capped at ×10, and the solver runs up to 12 iterations. The bracket is needed because survey-year biomass responds very non-linearly to the partition near the collapse threshold set by the observed landings. A plain fixed-point update oscillated between a collapsed stock and an overshoot. The best iterate is kept, with its own misfit.

Every draw therefore carries survey uncertainty, both sampling error and detectability, into the group's productivity. The anchored groups' partition values are not adapted. The remaining likelihood (the MSY proxies and catch feasibility) then weights the draws as usual.

Some draws cannot reach the survey target at all: under the observed landings, the stock is already collapsed by the survey years whatever its partition. For these, the residual misfit $r$ is penalized as survey misfit, $0.5\,(r/0.1)^2$ (`settings$anchor_misfit_sd`). Without this penalty, about 5% of retained draws were collapsed stocks that still supplied every year's landings, and those draws produced spurious collapses in the management strategy evaluation.

Calibration covers the trap fishery: the trap-relevant groups and the assessed stocks. Queen conch is not harvested in STT/STJ federal waters and has no district survey, so it stays in the food web as an uncalibrated group.

### Recruitment variability conditioned on survey trends

The biomass-dynamic core damps inter-annual change. Environmental effects act on carrying capacity, and biomass relaxes toward it at the population growth rate (about 4xM). Recruitment variability is therefore added explicitly. Annual log recruitment deviations follow an AR(1) process: SD 0.6, autocorrelation 0.4 (Thorson et al. 2014). Each year's deviation scales the recruitment that replaces natural deaths, so biomass is multiplied by $1 + \min(1, M_i)\,(e^{d_{i,t}-\sigma^2/2}-1)$, and short-lived groups fluctuate more.

In every draw, the deviations of each surveyed group are conditioned on its survey trends:
* the NCRMP 2013–2019 anomalies;
* for queen triggerfish, also the standardized NCRMP index of 2002–2019 (STT/STJ QT SAR Table 4).

The log residuals relative to the deterministic path are linearized in the deviations through numerically computed impulse responses. The survey level is removed by within-series contrasts. Observation error is the survey CV plus an availability SD of 0.2. The deviations are sampled from their Gaussian conditional distribution, and the marginal likelihood enters the importance weights. The 2021 NCRMP survey and the two fishery-dependent CPUE series remain held out to test whether the conditioned dynamics predict data they have not seen.

### Adaptive importance sampling

Plain sampling-importance-resampling (SIR) from wide priors fails when many groups must be feasible at once. A draw must satisfy every focus group simultaneously, so the joint acceptance probability is the product of the per-group probabilities. CaribTTM therefore uses **adaptive factorized importance sampling**:
1. The first round samples the prior.
2. After each round, every group whose own likelihood components conflict with its prior gets a new lognormal proposal for its partition value. The new proposal is fitted to that group's importance-weighted posterior, with the variance inflated by 1.5.
3. Each group's adaptation uses its own **marginal** prior-to-proposal ratio, so noise from other groups' corrections does not enter.
4. The final weights use the joint likelihood and the exact deterministic-mixture correction for all proposals used (Owen & Zhou 2000). The posterior is therefore the same as plain SIR; only the efficiency differs.

The number of rounds and draws per round for the St. Thomas main run is given in the results chapter.

### Weight stabilization and diagnostics

The final log weights go through **Pareto-smoothed importance sampling** (Vehtari et al. 2024). A generalized Pareto distribution is fitted to the upper tail of the weights (Zhang & Stephens 2009), and the largest weights are replaced by its expected order statistics.

The fitted shape $\hat k$ is the reliability diagnostic:
* below 0.5: good;
* 0.5–0.7: acceptable;
* 0.7 or above: unreliable. Smoothing is then not trusted, and the weights are instead **truncated** at mean(w)·√S (Ionides 2008). The method used is reported.

The report also gives:
* effective sample size, before and after stabilization;
* the number of unique resampled draws;
* the largest weight;
* the top-10 weight share;
* posterior shrinkage of every sampled input, against prior moments corrected for the adaptive proposal.

### Three-stage execution

1. **Stage 1.** Simulates the Baseline history for every draw, in parallel, with a memory-light store: biomass, reference-year means, parameter summaries and importance corrections.
2. **Stage 2.** Computes the weights and resamples.
3. **Stage 3.** Simulates every scenario for the retained draws only. Parameters are regenerated from their stored random-number streams, in parallel.

## Validation

* **Held-out indices.** Indices with role = validate are predicted from the posterior fitted without them. Coverage of the 50% and 90% predictive intervals, log RMSE, MASE against a naive forecast and anomaly correlation are reported.
* **Leave-one-benchmark-out.** Each calibration benchmark (MSY proxy) is dropped in turn. The posterior is refitted without it, and the held-out benchmark is located in its predictive distribution (PIT value, inside the 90% interval or not).
* **Retrospective peel.** Refits with the final 1–n years of data removed measure how far estimates move as data accumulate (`retrospective_peel()`).
* **Simulation self-test.**
  1. A "true" state is drawn from the prior, using the importance ratio to undo the adaptive proposal.
  2. Pseudo-data are simulated with the same observation errors: indices, and benchmarks with CV 0.4.
  3. The SIR is refitted with the true draw excluded.
  4. Over 100 replicates, the median relative error (bias) and the coverage of the 50% and 90% intervals are reported for each focus group.

## Formal global sensitivity analysis (Sobol' indices by data source)

The question a data-collection program needs answered is which *data source* drives the uncertainty in MMSY, not which individual parameter does. CaribTTM therefore computes **variance-based (Sobol') sensitivity indices for groups of inputs**, one group per data source (Jacques et al. 2006; Saltelli et al. 2010). There are 21 factors:

| Factor | Inputs varied together |
|---|---|
| benthic NPP | habitat NPP for all benthic habitats |
| pelagic NPP | pelagic NPP |
| transfer efficiency | trophic transfer efficiency of all habitats |
| food-web fraction | share of NPP entering the grazing and detrital food web |
| carbon conversion | carbon-to-wet-weight ratio |
| habitat areas | areas of all habitats |
| biomass surveys | NCRMP sampling error and detectability; energy-partition priors of FMP groups |
| biomass competitors | energy-partition priors of non-fishery groups |
| production biomass | P/B ratios |
| natural mortality | M |
| life history x | per-recruit MSY fraction x (growth, maturity, selectivity) |
| diet | diet compositions |
| habitat preference | habitat-use matrix |
| landings | landings and effort observation errors; reporting expansion factor |
| environment | covariate observation errors; environmental response coefficients |
| disturbance | hurricane intensity and loss magnitudes; ghost-fishing efficiency |
| coral herbivory | bleaching mortality, coral growth, herbivory elasticity |
| recruitment supply | open-recruitment fraction; immigration |
| initial depletion | 1983 depletion |
| recruitment variability | AR(1) recruitment deviations (prior; in calibration they are conditioned on survey trends) |
| process error | residual annual process deviations |

**Design.** Two independent prior sample matrices A and B, each with N rows, are drawn. For each factor k, a third matrix $AB_k$ is A with factor k's inputs taken from B. The model is evaluated on A, B and every $AB_k$: N(k + 2) runs. Survey anchoring is applied inside every evaluation, so the analysis describes the calibrated model structure.

**Indices.**
* The **first-order index** $S_k = 1 − E[(f(B) − f(AB_k))^2]/(2V)$ (Saltelli et al. 2010, Table 2) is the share of output variance that factor k explains on its own. It is the expected variance reduction if that data source were known exactly.

  This difference form is used because it does not depend on the output mean. The product form $E[f(B)(f(AB_k) − f(A))]$ was unusable here: log MMSY has mean ≈ 7 and SD ≈ 0.3, which inflated its variance by roughly (mean/SD)² ≈ 500.
* The **total-order index** $ST_k = E[(f(A) − f(AB_k))^2]/(2V)$ (Jansen 1999) adds all interactions. It is the expected variance remaining if everything *except* factor k were known; $ST_k \approx 0$ means the data source can be fixed at any plausible value without changing the answer.

The outputs are log reference-year (2022–2024) MMSY of every harvested FMP group and of the trap-focus total, so the indices describe relative uncertainty. Intervals (90%) come from bootstrapping the base samples.

**Posterior data influence.** The complementary question is how strongly each data source currently constrains the *calibrated* answer. `data_influence()` removes each likelihood component in turn (each NCRMP index, each MSY proxy, the catch-feasibility constraint), re-weights the posterior, and reports the shift in median MMSY and the change in interval width.

## Robustness and decision support

* **Global sensitivity analysis.** A rank regression of MMSY on every sampled input over the prior draws (resampled to the prior), giving standardized rank regression coefficients, partial rank correlations and the rank-model R².
* **Structural ensemble.** Nine variants of the model structure, each calibrated separately, with group MMSY pooled at equal weight:
  - `base`;
  - `gulland_PB`: the original x = 0.5 on P/B with Schaefer dynamics;
  - `schaefer_shape`;
  - `x_msy_low` (−25%);
  - `tte_0.10` and `tte_0.20`;
  - `no_thermal`;
  - `fwf_low` and `fwf_high`.

  The optional processes that are off in the baseline run as nine further variants that are reported but not pooled: `with_allee`, `with_open_recruitment`, `with_nursery`, `with_habitat_refuge`, `with_ghost_fishing`, `with_disturbances`, `with_immigration`, `with_placeholder_env` and `all_optional`.
* **Independent comparator.** A CMSY-style catch-only stock-reduction analysis (Martell & Froese 2013; Froese et al. 2017). It uses Schaefer dynamics, the same expanded landings, log-uniform priors on r (resilience class from M) and K, start depletion 0.5–0.9 and end depletion 0.2–0.8. It shares no energy-budget assumption with the TTM.
* **Value of information.** The first-order variance share (Sobol' main effect) of log MMSY for every input, estimated by quantile binning over the prior draws and corrected for binning noise (Saltelli et al. 2008; Oakley & O'Hagan 2004). Inputs are mapped to the data stream that would inform them.
* **Closed-loop management strategy evaluation.** 150 operating models are drawn from the SIR posterior and projected under five management procedures:
  1. status-quo effort;
  2. a fixed 25% trap reduction;
  3. the SPF effort-ceiling rule. Every three years, an assessment estimates each focus group's MMSY with CV 0.3, and each gear's effort is reset so that no focus group's catch by that gear exceeds its share of the P* target, with changes capped at ±25%;
  4. the same rule with a 50% optimistic assessment bias;
  5. an empirical catch-rate rule.

  Performance over 2036–2045 is summarized as:
  - the probability that any focus group falls below 0.5 B_MSY in any year;
  - the annual rate of such years;
  - median minimum B/B_MSY;
  - focus-group catch;
  - catch variability;
  - effort.
