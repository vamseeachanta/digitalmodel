# Evaluation of MET Norway metocean-stats against digitalmodel EVA and weather-window code

## Answer

metocean-stats (MIT licence) is the better reference for peaks-over-threshold
extremes, return-level confidence intervals, joint Hs-Tp models and contours, and
staged weather windows with waiting time. digitalmodel lacks all of these except a
contour mapping. On the same public records, the annual-maxima GEV fits and the
historical weather-window replays of both libraries agree to within 0.2 %.

The recommendation is to use metocean-stats only for validation, through the
existing optional `metocean` extra. Do not adopt it as the default engine. Its
`UnivariateEVA` and `WeatherWindow` classes exist only in 1.3.0, and 1.3.0
requires numpy 2, while digitalmodel pins `numpy<2.0`. The extra stays at
`metocean-stats==1.2.0`. The new adapter cross-checks the digitalmodel EVA against the 1.2.0
functions.

Two in-house defects were found:

- `MetoceanClient.calculate_extremes` returns 50- and 100-year Hs 52 to 56 %
  below every other method.
- `WoWEstimate` understates historical mean waiting time by 49 to 75 %.

## 1. What metocean-stats covers

Source: shallow clone of github.com/MET-OM/metocean-stats at its default branch
on 16 Dec 2026 (pyproject version 1.3.0), and the published 1.2.0 wheel.

| Area | Module and entry points | Methods |
| --- | --- | --- |
| Univariate EVA (1.3.0 class) | `EVA.UnivariateEVA`: `get_extremes`, `fit`, return-value tables and plots | Built on pyextremes. Annual maxima (block maxima, 365.2425 d blocks) and POT (default threshold at the 98th percentile, 48 h declustering), plus IDM (all sea states). Distributions: GEV, Gumbel, GPD, exponential, Weibull, exponentiated Weibull, lognormal. Fitting: MLE by default, L-moments for POT Weibull and exponential, MoM for IDM. Return period by Poisson, `p = 1 - exp(-1/(T*rate))` (option `poisson_correction`), or `1/(T*rate)`. Confidence intervals by pyextremes bootstrap (`alpha`, `n_samples`). Omni, monthly and directional-sector subsets. |
| Univariate EVA (legacy functions, also in 1.2.0) | `stats.extreme`: `return_levels_annual_max` (GEV, GUM), `return_levels_pot` (GP, EXP, Weibull_2P), `return_levels_idm` (Weibull_3P), `*_uncertainty` variants, `RVE_ALL`, `monthly_extremes`, `directional_extremes`, `threshold_sensitivity` | scipy MLE. POT rate is peaks per calendar-year span. Return level at exceedance `1/T` per block or per event. Bootstrap uncertainty variants. NORSOK directional adjustment option. |
| Joint Hs-Tp, contours | `CMA.JointProbabilityModel` (on virocon), `CMA.contours` (IFORM, ISORM, highest density via virocon), `CMA.predefined` (DNV-GL Hs-Tz, OMAE2020, LiGaoMoan U-Hs-Tp, others), `stats.extreme.joint_distribution_Hs_Tp` | Model fitting and contour construction. The DNV-GL steepness line is included. |
| Scatter tables | `stats.general.calculate_scatter`, `scatter_diagram`, `tables.general` (scatter, monthly and directional tables) | Occurrence and percentage tables, and Tp-given-Hs statistics. |
| Weather windows (1.3.0 class) | `WW.WeatherWindow(data, timestep).fit(stages=[...])`, `.statistics(by="month" or "direction")` | Staged operations. Each stage has a fixed or flexible duration and multi-variable criteria with lower and upper bounds, inclusive (`<=`). Outputs per time step: `can_start`, `duration`, `waiting_time` (steps to the next feasible start) and `characteristic_duration`. `statistics` reports in time steps, not hours. |
| Weather windows (legacy) | `stats.general.weather_window_length`, `..._MultipleVariables`, `nb_hours_below_threshold` | Strict `<`. Mean, P10, P50 and P90 in days, operation duration included. The first-window bookkeeping is irregular (see Section 3.2). |
| Wind and current profiles | `stats.profile.mean_profile`, `profile_shear`, `profile.py`, `stats.extreme.cca_profiles` | Statistics of profiles from multi-level model output. There is no parametric power or log law. |
| Validation | `validation.TimeSeriesValidation`, `stats.verification`, `tables.verification` | Bias, RMSE, scatter index, correlation, QQ and scatter plots against observations. |
| Data loaders | None for NORA3 or ERA5 in this package. The sister package metocean-api retrieves them. `maps` opens a NORA3 THREDDS file for bathymetry only. | `aux_funcs.readNora10File` reads the NORA10 text test format. |
| Other | `spectral` (wavespectra), `maps`, automatic Word report | Not evaluated. |

Table 1. metocean-stats coverage by area.

| Maturity indicator | Value (16 Dec 2026) |
| --- | --- |
| Licence | MIT, 2026 MET-OM |
| Releases | 1.0.2 (Sep 2024) to 1.3.0 (3 Nov 2026) on PyPI. Typical cadence is one to three months, with bursts. |
| Tests | 269 test functions in 17 files. GitHub Actions test badge. |
| Docs | readthedocs, marked "under development" |
| Open issues and PRs | 2 open issues, 0 open PRs. 13 contributors. 121 stars. |
| Dependencies | Heavy: cartopy, virocon, pyextremes, wavespectra, netcdf4, pydap, python-docx. 1.3.0 requires `numpy>=2.0`. |
| Known rough edges | Legacy and new APIs coexist. `readNora10File` 1.2.0 fails on pandas 3 (read-only array). Legacy `weather_window_length` waiting bookkeeping. |

Table 2. metocean-stats maturity.

## 2. Coverage map against digitalmodel

| Item | digitalmodel location | Status |
| --- | --- | --- |
| AM GEV, MLE | `hydrodynamics/extreme_value.py` `fit_gev`, `gev_return_level` | Have, agrees. Identical return levels to `return_levels_annual_max(dist="GEV")` (Section 3.1). |
| AM Gumbel | `marine_ops/jackup_inputs.py` `gumbel_return_levels` (MoM). `orcaflex/postprocessor.py` `fit_gumbel` (MLE). `river_currents/extremes.py` (least squares, Hazen). `drilling_riser/postprocess/extremes.py` (MLE, seed MPM). | Have, differs by estimator. MoM is 2.0 to 2.3 % above MLE on NORA10. |
| Gumbel on all records | `data_procurement/metocean/client.py` `MetoceanClient.calculate_extremes` | Have, differs and is wrong. It fits all raw records and treats T as a sample count (Section 3.1). |
| Weibull | `orcaflex/postprocessor.py` `fit_weibull` (3p MLE on maxima). `river_currents` (2p least squares). | Have, differs in scope. There is no IDM or POT Weibull with an event rate. |
| POT, GPD, declustering, threshold choice | None | Lack |
| Return-level confidence intervals | Only an asymptotic location CI in `drilling_riser` | Lack |
| Poisson or event-rate return-period conversion | Only `samples_per_year` in the river Weibull | Lack |
| Monthly and directional extremes | None | Lack |
| IFORM Hs-Tp contour | `hydrodynamics/extreme_value.py` `iform_beta`, `iform_contour_hs_tp` (caller supplies the fitted parameters) | Have, partial. There is no joint-model fitting. |
| ISORM and highest-density contours | None | Lack |
| Scatter table from a time series | `drilling_riser/metocean_inputs.py` `reduce_to_scatter`, `orcaflex/weather_window.py` `ScatterDiagram` | Have, basic. There are no monthly or directional tables. |
| Window lengths and workability | `weather_window/workflow.py` `assess_weather_window`, `window_lengths_hours`. `orcaflex/weather_window.py` `analyse_persistence`. | Have, agrees (inclusive `<=`). Single variable, no waiting time. |
| Waiting time, historical replay | `marine_ops/installation/weather_downtime.py` `HourlyCampaign` | Have, agrees per start once the limit test is aligned. Ours is strict `<`; WeatherWindow is `<=`. |
| Waiting time, analytic | `orcaflex/weather_window.py` `WoWEstimate` (`(1/op - 1) * D`). `parametric/generate.py` and `atlases/weather_window` (exponential windows on a synthetic record). | Have, differs. Both ignore storm persistence (Section 3.2). |
| Multi-variable and staged windows | None. The draft article uses a utilisation series. | Lack |
| Hours below threshold | `data_systems/metocean_statistics.py` `hours_below_threshold` | Have. It already delegates to metocean-stats 1.2.0. |
| Wind and current profiles | `orcaflex/environment.py` `WindProfile`, `CurrentProfile`. `river_currents/profiles.py`. | Have, differs in purpose. Ours are parametric laws; metocean-stats gives statistics of hindcast profiles. |
| NDBC and ERA5 loaders | `data_procurement/metocean/api_clients` (NOAA, ERA5, Open-Meteo, CMEMS offline) | Have. metocean-stats has none. The NOAA parser does not mask the 99.00 and 999 sentinels. |
| NORA3 loader | None | Lack (in both packages; metocean-api has it) |
| Hindcast against buoy validation | None (`residual/skill.py` `rmse` serves forecasts) | Lack |

Table 3. Coverage map. Paths are relative to `src/digitalmodel/`.

## 3. Numerical cross-check

Scripts ran in throwaway `uv run --no-project --with ...` environments outside the
repository: metocean-stats 1.3.0 with numpy 2, and 1.2.0 with numpy 1.26 and
pandas 2.3. The digitalmodel functions were loaded from this branch.

Data sets:

- (a) The NORA10 hindcast test record shipped in the metocean-stats repository
  (`tests/data/NORA_test.txt`): 3-hourly, 1958 to 1979, 22 years, total-sea Hs.
- (b) NOAA NDBC buoy 44025 standard meteorological files, 2014 to 2023: hourly
  means, gaps of 3 h or less filled linearly, months more than 10 % missing
  excluded.

### 3.1 50- and 100-year Hs, NORA10 (a)

Reference is metocean-stats; difference = (digitalmodel - reference) / reference.

| Method | digitalmodel 50 y (m) | metocean-stats 50 y (m) | Diff 50 y | digitalmodel 100 y (m) | metocean-stats 100 y (m) | Diff 100 y |
| --- | --- | --- | --- | --- | --- | --- |
| AM GEV MLE: `fit_gev` against `return_levels_annual_max` GEV (1.2.0 and 1.3.0) | 12.760 | 12.760 | 0.0 % | 13.490 | 13.490 | 0.0 % |
| AM GEV MLE: `fit_gev` against `UnivariateEVA` AM GEV (1.3.0, Poisson) | 12.760 | 12.779 | -0.15 % | 13.490 | 13.515 | -0.18 % |
| AM Gumbel: `gumbel_return_levels` (MoM) against `return_levels_annual_max` GUM (MLE) | 12.686 | 12.435 | +2.0 % | 13.302 | 13.001 | +2.3 % |
| `MetoceanClient.calculate_extremes` (Gumbel on all records) against AM Gumbel MLE | 5.504 | 12.435 | -55.7 % | 6.192 | 13.001 | -52.4 % |
| POT GPD, threshold 6.2 m (P98), 48 h declustering, 217 peaks: `return_levels_pot` GP (1.2.0) | none | 12.552 | n/a | none | 12.989 | n/a |
| POT GPD: `UnivariateEVA` (1.3.0, Poisson) | none | 12.433 (CI 10.76 to 13.54) | n/a | none | 12.802 (CI 10.87 to 14.08) | n/a |
| POT Weibull: 2p MLE (1.2.0) / 3p L-moments (1.3.0) | none | 12.994 / 12.733 | n/a | none | 13.620 / 13.297 | n/a |
| POT exponential (1.2.0 / 1.3.0) | none | 14.344 / 14.076 | n/a | none | 15.243 / 14.938 | n/a |
| IDM Weibull 3p, all sea states (1.2.0) | none | 14.089 | n/a | none | 14.714 | n/a |

Table 4. 50- and 100-year Hs on the NORA10 test record. GEV CI from 1.3.0: 10.66 to 16.16 m (50 y) and 10.73 to 18.99 m (100 y), 95 %, 200 bootstrap samples.

Differences over 5 %:

- `MetoceanClient.calculate_extremes`, -52 to -56 %. It fits a Gumbel to every
  3-hourly record instead of the annual maxima, then evaluates the quantile at
  `1 - 1/T`. The "50-year" value is therefore the level exceeded once in 50
  records (150 h), not once in 50 years. The default `return_periods=[1, ...]`
  also gives `p = 0` and a level of minus infinity. This is a defect in
  digitalmodel, not a method difference. Fixed in the adoption revision: the
  method now delegates to metocean-stats annual maxima
  ([metocean-stats-adoption.md](metocean-stats-adoption.md)).

Differences under 5 %, for the record:

- The 0.15 % GEV difference against `UnivariateEVA` comes from pyextremes
  blocks: 365.2425-day blocks from the first time stamp, not calendar years.
  The Poisson conversion adds under 0.1 % at T = 50.
- Gumbel MoM against MLE is an estimator difference of 2.0 to 2.3 %.
- Across all methods the 100-year Hs spans 12.8 m (GPD) to 15.2 m (exponential
  POT), 19 %. Method choice dominates every implementation difference.

### 3.2 Weather-window waiting time

| Case | digitalmodel | metocean-stats `WeatherWindow` (1.3.0) | Diff |
| --- | --- | --- | --- |
| NORA10, Hs 2.5 m for 24 h, mean waiting from any start, all year | `WoWEstimate` (contingency 1.0): 11.8 h | 47.3 h | -75 % |
| Same, January starts | `WoWEstimate`: 33.1 h | 90.7 h | -64 % |
| Same, July starts | `WoWEstimate`: 2.3 h | 5.0 h | -54 % |
| Same, all year, independent brute-force replay of the same definition | 47.3 h | 47.3 h | 0.0 % |
| Same, legacy `weather_window_length` (strict `<`; mean less the 24 h operation) | n/a | 54.1 h (against 47.3 h for the class) | +14 % (internal) |
| NDBC 44025, Jan 2022, Hs 2.0 m for 12 h, hours inside windows of 12 h or more | `assess_weather_window` and `window_lengths_hours`: 518 h, 19 windows, 13 viable, longest 119 h | 518 h (375 feasible start hours) | 0.0 % |
| Same, mean waiting from any hour | `WoWEstimate`: 4.5 h | 8.8 h | -49 % |
| NDBC 44025, 50 consecutive 12 h monopile steps at Hs 2.0 m from 1 Jan, per year 2015 to 2023 | `HourlyCampaign`, strict `<`: 39.08, 40.50, 36.75, 39.38, 35.75, 32.25, 34.04, 40.46, 31.88 d | `waiting_time` replay, `<=`: 39.08, 40.50, 36.25, 38.88, 35.25, 32.25, 31.08, 40.46, 31.88 d | 0 to +9.5 % (2021) |
| Same, `HourlyCampaign` with the limit raised by 1e-9 m (equivalent to `<=`) | identical in all 9 years | | 0.0 % |

Table 5. Weather-window cross-check.

Differences over 5 %:

- `WoWEstimate`, -49 to -75 %. `(1/op - 1) * D` assumes that unworkable hours
  are spread evenly. Real storms cluster, so a vessel that arrives during a storm
  waits for the whole storm. The replay definition (time from a random start to
  the next start of an unbroken window of the operation length) is the one both
  libraries implement. An earlier in-house replay study found the same bias, an
  understatement of 4.5 d in mean downtime. `WoWEstimate` is a screening formula
  only. A replay (`HourlyCampaign`, or metocean-stats `WeatherWindow`) should be
  used whenever a time series exists.
- `HourlyCampaign`, up to +9.5 % in one year. It treats equality as unworkable
  (strict `<`). `assess_weather_window`, `analyse_persistence` and
  `WeatherWindow` treat it as workable (`<=`). Buoy Hs is reported to 0.01 m, so
  hours exactly at the limit occur. Both conventions are defensible. Each result
  should state which one it uses.
- Legacy `weather_window_length` (metocean-stats), +14 % against its own
  `WeatherWindow`. The legacy function stops at the last window and appends the
  first gap once without the time-step factor. It should not be used as a
  reference. The class should be used instead.

## 4. Check of the draft wind-farm installation weather-window article

Draft: aceengineer-website, branch `desk/wind4`,
`content/blog/installation-weather-windows-for-offshore-wind-farms.html`. It was
read only, not edited. The article's inputs (NDBC 44025, 2014 to 2023, its stated
data handling, hub factor `(150/4.1)^0.14 = 1.655`) were replayed with
`WeatherWindow` from metocean-stats 1.3.0.

| Article quantity | Article | metocean-stats replay | Agreement |
| --- | --- | --- | --- |
| Jan 2022, Hs 2.0 m, 12 h: workability, windows, viable windows, longest, hours in viable windows | 72.7 %, 19, 13, 119 h, 518 h | 72.7 %, 19, 13, 119 h, 518 h | Exact |
| Table 2, workable days a month, blade lift 13 and 10 m/s, 5 h | 13.5 to 27.2 and 7.7 to 20.9 | Within 0.1 d (13 m/s) and 0.3 d (10 m/s) in every month | Agrees |
| Table 2, monopile 2.0 and 1.5 m, jacking 1.5 m, Jan to Nov | | Exact in every month (jacking June within 0.1 d) when month-years are screened on Hs coverage only | Agrees |
| Table 2, monopile December | 23.7 and 17.8 d | 22.8 and 17.0 d (Hs-only screen); 23.7 and 17.7 d (Hs and wind screen) | December uses a different year screen from the other months |
| Figure 3 and Table 3, per-year campaign durations (checked for 50 monopiles from January) | | Identical to the article's loop in every year | Exact |
| Figure 3 medians, turbines 13 m/s | 60.6 (Jun), 113.5 (Nov) and others | 8 of 12 months within 0.1 d; Feb and Mar -4.8 and -4.9 % | Agrees within year-set scatter |
| Figure 3 medians, monopiles 2.0 m and 1.5 m | 37.6 (Jan), 51.6 (Jan) and others | 36.2 and 51.2 d (Hs-only screen); all months within 3.7 % | Agrees within year-set scatter |
| Costs, wait x day rate | 19.1, 3.2, 38.3, 5.0 USD million | 63.5 x 0.3, 10.6 x 0.3, 127.8 x 0.3, 12.6 x 0.4 | Arithmetic correct |

Table 6. Article check against the metocean-stats replay.

The article's method agrees with metocean-stats. Its "first window of the full
step length" loop is the `waiting_time` definition of `WeatherWindow`, and its
inclusive limit matches. No number in the article is wrong by more than the
effect of which record years are counted.

Corrections for the article (not applied):

1. State the year-selection rule exactly. The replay reproduces Table 2 only when
   monopile and jacking months are screened on Hs coverage and blade months on
   wind coverage. December appears to use the combined screen. The campaign
   medians (Figure 3, Table 3) use a set of 5 to 9 years that the stated rule
   (campaign months at least 90 % recorded) does not reproduce: it gives 8 to 10
   years. For example, January monopiles at 2.0 m give 36.2 d against the
   article's 37.6 d, although every per-year duration matches. List the years
   used per start month, or give the rule in full.
2. Section 4 says "For a 24-hour job at Hs 2.0 m in January the share falls
   from 76.4 % of hours to 70.0 % ... (same record and call)". Those are means
   over the January months of 2015 to 2023. January 2022 alone gives 72.7 % and
   55.4 %. Say "January, mean of the record years".
3. Optional: Table 4 lists "Campaign with logistics: None" and the loop in
   Section 5 as the article's own. metocean-stats `WeatherWindow` (MIT) computes
   the same waiting time, with multi-variable and staged criteria, and could be
   cited as an open tool that does this.

## 5. What was added on this branch

- `digitalmodel.data_systems.metocean_eva_crosscheck.crosscheck_annual_maxima_eva(series, return_periods, pot_threshold=None)`.
  It runs `fit_gev` / `gev_return_level` and `gumbel_return_levels` against
  metocean-stats 1.2.0 `return_levels_annual_max` (GEV and GUM). It returns one
  row per method and return period, with the relative difference, plus an
  optional reference-only POT GPD row. No in-house function is replaced. The
  backend is imported only when the function is called.
- `tests/data_systems/test_metocean_eva_crosscheck.py`: a seeded synthetic
  record. GEV must match the backend to 1e-6. The Gumbel rows are checked
  against independent NIST MoM and scipy MLE formulas. Input validation and the
  missing-extra message are also tested.
- The existing `metocean` extra (`metocean-stats==1.2.0`) is kept. 1.3.0 is
  not installable next to `numpy<2.0`. Moving to 1.3.0, and with it
  `UnivariateEVA` CIs and `WeatherWindow`, waits for digitalmodel's numpy 2
  migration.

## 6. Recommendation

Use metocean-stats only for validation, through the optional `metocean` extra
and the cross-check adapter. The digitalmodel AM GEV and window replays agree with it.

Fill the real gaps in digitalmodel in follow-up work, checked against
metocean-stats:

- POT with GPD and declustering;
- bootstrap return-level CIs;
- a replay-based waiting time in `assess_weather_window`;
- multi-variable and staged windows.

Fix or retire `MetoceanClient.calculate_extremes`. Label `WoWEstimate` as a
screening formula that understates waiting.

Owner review (2026-12-16) changed the direction: metocean-stats is adopted
where it covers a function correctly. The per-function decisions are in
[metocean-stats-adoption.md](metocean-stats-adoption.md).

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-12-16 | Evaluation of metocean-stats 1.2.0 and 1.3.0, numerical cross-check, and EVA cross-check adapter. |
| 1 | 2026-12-16 | Owner review: adopt rather than validate only. Pointer to the adoption note; `calculate_extremes` fixed. |

Table 7. Revision history.
