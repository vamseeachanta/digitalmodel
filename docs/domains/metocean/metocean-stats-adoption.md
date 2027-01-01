# Adoption of MET Norway metocean-stats in digitalmodel and worldenergydata

## Answer

metocean-stats (MIT, MET Norway) is adopted as the extreme-value backend of
digitalmodel where it covers a function correctly. The defective
`MetoceanClient.calculate_extremes` is replaced by a thin adapter over
`return_levels_annual_max`, and two new adapters expose its annual-maxima and
peaks-over-threshold return levels. In-house code is kept where it gives the
same numbers with fewer dependencies, implements a named standard method, or
covers something metocean-stats does not. No in-house function is retired
outright; the replaced code is kept, deprecated, with a pointer.

The procedure behind these decisions is
[docs/standards/open-source-library-evaluation.md](../../standards/open-source-library-evaluation.md).
The numerical evidence is [metocean-stats-evaluation.md](metocean-stats-evaluation.md).
The issue texts are [metocean-stats-issue-texts.md](metocean-stats-issue-texts.md).

## 1. Version pin

| Item | Value |
| --- | --- |
| Dependency | `metocean-stats==1.2.0`, optional extra `digitalmodel[metocean]` (pyproject.toml) |
| Reason for 1.2.0 | digitalmodel pins `numpy<2.0`; 1.3.0 requires `numpy>=2.0` |
| What waits for 1.3.0 | `WeatherWindow` (staged, multi-variable, waiting time) and `UnivariateEVA` (bootstrap CIs, monthly and directional subsets) |
| worldenergydata-metocean | Already a hard dependency, pinned `metocean-stats==1.1.9`, with `numpy>=2.2.6`; it can move to 1.3.0 now |

Table 1. Version pin.

## 2. Decision table

Paths are relative to `src/digitalmodel/` unless they start with `wed:`, which
means `worldenergydata/packages/worldenergydata-metocean/src/worldenergydata/metocean/`.
Decision rules: Section 3 of the procedure.

| Function | Decision | Reason | Action in this change |
| --- | --- | --- | --- |
| `data_systems/data_procurement/metocean/client.py` `MetoceanClient.calculate_extremes` | Adopt | Ours fitted a Gumbel to every record and read `T` as a record count: 52 to 56 % low on NORA10. metocean-stats `return_levels_annual_max` (GUM) is the correct method. | Replaced by an adapter, same name and parameters. NORA10: 12.435 m (50 y) and 13.001 m (100 y), equal to the evaluation's reference. Old body kept as `calculate_extremes_all_records`, with a `DeprecationWarning`. |
| `data_systems/metocean_statistics.py` `hours_below_threshold` | Adopt (already) | Delegates to `nb_hours_below_threshold` since 2026-10-18. | Shares the new backend loader. |
| Peaks over threshold, GPD, declustering (gap) | Adopt | Not in digitalmodel. metocean-stats `return_levels_pot` covers it. | New adapter `metocean_statistics.pot_return_levels`. |
| Annual maxima from a dated series (gap) | Adopt | Ours fit maxima arrays only; theirs takes the full record. | New adapter `metocean_statistics.annual_maxima_return_levels` (GUM, GEV). |
| `hydrodynamics/extreme_value.py` `fit_gev`, `gev_return_level` | Keep | Identical to `return_levels_annual_max(dist="GEV")` (0.0 % on NORA10; pinned to 1e-6 by `test_metocean_eva_crosscheck.py`). Takes a maxima array, adds a support check, a KS statistic, a refusal of tied-minima ridge fits and warnings for a shape at or above 1 or at or below -1 (#9766), and needs only scipy. Delegating would add cartopy, virocon, pyextremes and netCDF4 to a core path with no numerical change. | None. |
| `marine_ops/jackup_inputs.py` `gumbel_return_levels` | Keep | Method of moments, traceable to NIST/SEMATECH 1.3.6.6.16; metocean-stats offers MLE only (+2.0 to 2.3 % difference, estimator choice). | None. Cross-check row exists. |
| `hydrodynamics/extreme_value.py` `iform_beta`, `iform_contour_hs_tp` | Keep | Caller supplies the fitted OMAE2019 benchmark model; metocean-stats fits its own joint model. Different contract. | None. Revisit with 1.3.0 `CMA` for ISORM and highest-density contours. |
| `orcaflex/postprocessor.py` `fit_gumbel`, `fit_weibull` | Keep | Fit simulation or storm maxima in block units. metocean-stats requires a dated record. | None. |
| `hydrodynamics/river_currents/extremes.py` `fit_gumbel`, `fit_weibull` | Keep | Probability-plot least squares on gauge data; outside metocean-stats scope. | None. |
| `drilling_riser/postprocess/extremes.py` `gumbel_fit` | Keep | Seed-maxima MPM with a location CI and leave-one-out check; not a metocean record. | None. |
| `subsea/pipeline/free_span/weibull_current.py` `fit_weibull_current` | Keep | Piecewise Weibull to a current exceedance table (DNV-RP-F105 input); no equivalent. | None. |
| `orcawave/motion_statistics.py` `long_term_extreme` | Keep | Response long-term integration over a scatter diagram; no equivalent. | None. |
| `orcaflex/weather_window.py` `analyse_persistence`; `weather_window/workflow.py` `assess_weather_window` | Keep | Equal to `WeatherWindow` (518 h, 19 windows, NDBC 44025 Jan 2022). `WeatherWindow` needs 1.3.0; the 1.2.0 `weather_window_length` has a waiting-time defect (issue U1). | None. Revisit at the numpy 2 migration. |
| `marine_ops/installation/weather_downtime.py` `HourlyCampaign`, `find_persistence_window` | Keep | Equal per start to `WeatherWindow` once the limit test is aligned (strict `<` against `<=`). | None. The convention is stated in the docstring. |
| `orcaflex/weather_window.py` `WoWEstimate` | Keep for screening only | Storms cluster. The formula underestimated mean waiting time by 49 to 75 % on NORA10 and NDBC 44025 ([Table 5](metocean-stats-evaluation.md#32-weather-window-waiting-time)). | Use the formula only when operability is known and no time series is available. Otherwise replay the record with `HourlyCampaign` or metocean-stats `WeatherWindow` (1.3.0 or later). See issue D2. |
| `orcaflex/weather_window.py` `ScatterDiagram`; `drilling_riser/metocean_inputs.py` `reduce_to_scatter` | Keep | Fixed, caller-chosen bin edges on a record stream; `calculate_scatter` derives uniform bins from the data range. | None. |
| `marine_ops/installation/operability.py` `weather_window_operability`; `subsea/rov/seastate_limits.py` `scatter_operability` | Keep | Scatter-diagram operability with Tp-dependent or rated limits; no equivalent. | None. |
| `data_systems/data_procurement/metocean/api_clients` (NOAA, ERA5, Open-Meteo, CMEMS) | Keep | metocean-stats has no loaders (metocean-api has NORA3). | None. |
| `orcaflex/environment.py` `WindProfile`, `CurrentProfile` | Keep | Parametric design laws; metocean-stats profiles are statistics of hindcast levels. | None. |
| `data_systems/metocean_eva_crosscheck.py` `crosscheck_annual_maxima_eva` | Keep | Regression guard that keeps the kept fits equal to the backend. | None. |
| `wed:statistics/eva.py` `ExtremeValueAnalysis` | Adopt (already) | Wraps `return_levels_pot`, `return_levels_annual_max` and their uncertainty variants. | Follow-up in worldenergydata: inherits upstream U2 and U3 unguarded; `except Exception: pass` hides CI failures. |
| `wed:statistics/weather_windows.py` `WeatherWindowAnalysis.operability` | Adopt, change target | Calls legacy `weather_window_length` (issue U1: wrong waiting time for steps other than 1 h, IndexError with no window). | Follow-up in worldenergydata: move to 1.3.0 `WeatherWindow`. |
| `wed:statistics/joint_probability.py`, `scatter_diagram.py`, `wave_spectra.py` | Adopt (already) | Thin wrappers. | Follow-up: align the pin with digitalmodel. |
| `wed:statistics/environmental_contours.py` `iform`, `isorm` | Adopt | Currently raise `NotImplementedError`; 1.3.0 `CMA.contours` provides both. | Follow-up in worldenergydata. |
| `wed:ndbc_analysis.py` `fit_weibull_hs`, `build_scatter_matrix`, `wave_rose` | Keep | Small scipy and numpy helpers on record dicts; fixed bins. | None. |

Table 2. Decision per metocean function.

Retired: none. `calculate_extremes_all_records` is deprecated and should be
deleted after one release, once no caller remains.

## 3. Adapters added

| Adapter | Backend call | Guard beyond the backend | Test |
| --- | --- | --- | --- |
| `metocean_statistics.annual_maxima_return_levels(series, return_periods=(10, 50, 100), *, distribution="GUM")` | `stats.extreme.return_levels_annual_max` | Rejects `T <= 1` (backend replaces 1 by 1.6), unknown distribution (backend raises UnboundLocalError), fewer than three years, constant maxima, unsorted or non-finite records | scipy MLE on calendar maxima, rel 1e-9 |
| `metocean_statistics.pot_return_levels(series, threshold, return_periods=(10, 50, 100), *, distribution="GP", declustering="48h")` | `stats.extreme.return_levels_pot` | Rejects threshold at or above the maximum, bad offsets, unknown distribution, `T <= 1` | Direct backend call rel 1e-12; levels ordered above threshold |
| `MetoceanClient.calculate_extremes(stream, parameter, return_periods=(10, 50, 100))` | Through `annual_maxima_return_levels`, GUM | Requires datetime `timestamp` per record; skips None values; sorts | scipy Gumbel MLE on calendar maxima; legacy at least 25 % lower |

Table 3. Adapters. Tests: `tests/data_systems/test_metocean_adapters.py`.

Behaviour change: the default `return_periods` of `calculate_extremes` was
`[1, 10, 50, 100]`. A one-year return period has no meaning for annual maxima
(the old code returned minus infinity), so the default is now `(10, 50, 100)`
and `T <= 1` raises `ValueError`. Every record now needs a `timestamp`. The
adapter needs the `metocean` extra.

## 4. Follow-ups

- digitalmodel numpy 2 migration, then metocean-stats 1.3.0: adopt
  `WeatherWindow` for waiting time and staged windows, and `UnivariateEVA` for
  bootstrap CIs and monthly and directional extremes.
- worldenergydata-metocean: the three follow-ups in Table 2.
- Upstream: file U1 to U3 (owner step), then contribute the fixes as PRs.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-12-16 | Owner review of the evaluation: adopt metocean-stats where it covers in-house functions, keep or retire the rest with reasons. |

Table 4. Revision history.
