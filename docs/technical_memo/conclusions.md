<!-- conclusions -->
1. CaribTTM provides a habitat-resolved, energetically bounded and theory-consistent estimate of multispecies sustainable yield for every functional group, guild and gear in an island fishery. It carries full uncertainty propagation and the diagnostics a CIE review expects, including a formal Sobol' sensitivity analysis by data source.

2. The data pipeline is reproducible for every input that has a public source. For St. Thomas/St. John, this covers:
   * landings, effort and expansion factors published in SEDAR documents and NOAA ACL monitoring;
   * the NCRMP reef-fish surveys;
   * the environmental products.

   The public-only inputs are in `data/`. `data/input_inventory.xlsx` lists each input as available or still to gather (725 of 1,294 items). The runnable set with assumed values is in `data_assumed/`.

3. For St. Thomas/St. John with public data, spiny lobster is the binding constraint. Expanded landings are about 81% of its median MMSY and close to the SEDAR 91 MSY proxy, and lobster chokes every gear that lands it. The finfish complexes are lightly exploited. Queen triggerfish MMSY lies between the two published OFLs.

4. Recruitment variability conditioned on survey trends makes the model dynamic between years. With that realism, stock status should be judged against a dynamic unfished baseline rather than a fixed B_MSY.

5. Climate warming is the largest projected stressor. Open-access effort and optimistic assessments are the main avoidable risks, both acting mainly through lobster.

6. The highest-value data are detailed by FMP unit in *Data Requirements, Sources and Model Sensitivity*:
   * a habitat map of the whole 0–100 m shelf, and calibration of NCRMP detectability;
   * lobster and conch density surveys;
   * St. Thomas/St. John TIP lengths and growth, for natural mortality and selectivity;
   * confidential species-level landings by gear (SEFSC Caribbean Commercial Landings), to replace the pre-2012 composition reconstruction and the gear shares carried over from St. Croix;
   * GIS-based no-take shares for STEER and Virgin Islands National Park waters.
