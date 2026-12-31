# Weather windows and scatter workability: lookup tables (P14 module 28)

**Use these tables for screening.** The five tables cover 73,179 cells
from one year at NDBC 46042 (2019) and a synthetic scatter diagram. All
percentages lie in [0, 100]. Raising a limit never lowers workability.
Longer tasks and more contingency never increase the number of usable windows.
The eight hand calculations agree at every reported digit.

Two limitations matter when reading the results.

- **Mean waits (#6410).** The replay averages only starts with a complete
  window still available. This changes the denominator between cells.
  At Hs 1.4375 m in the excerpt, the 30 h operation gives 71,553 / 275 =
  260.19 h. The 36 h operation gives 4,455 / 60 = 74.25 h. The apparent
  improvement comes from excluding late starts. Do not rank alternatives
  by this conditional mean. The check flags 292 neighbouring pairs in the
  year and 76 in the excerpt.
- **Partial scatter (#6411).** One of 25 probes differs from the expected
  refusal. Given only the first of two rows, the upstream calculation
  normalises over the supplied counts (5 / 5 = 100 %). The lookup builds
  the full matrix. Negative counts, non-finite limits and infinite readings
  are refused in the corresponding probes.

Screening result. Verify with a qualified engineer before use.

## The tables

Each cell calls the module. Build the tables with
`python scripts/lookup/build_weather_table.py`. They go to
`reports/lookup/weather/` (CSV, optional Parquet, meta JSON and the violation lists,
not in git). `summary.json` records the grid sizes, checks and comparisons.

| Table | Axes (values after refinement) | Function(s) | Cells |
|---|---|---|---|
| `scatter_ndbc` | Hs limit 0.1 to 9 m (169), Tp limit 3 to 25 s (118) | `OperabilityInput`, `weather_window_operability`, `om_workability.access_workability` | 19,942 |
| `scatter_default` | as above, base grid (35 x 40) | `OperabilityInput`, `weather_window_operability` | 1,400 |
| `persistence` | Hs limit 0.5 to 8 m (41), T_POP 1 to 168 h (30), T_C 0 to 48 h (13) | `assess_weather_window`, `replay_wow_hours`, `find_persistence_window` | 15,990 |
| `access` | Hs limit 0.5 to 8 m (21), Tp limit 4 to 30 s (17), task 1 to 168 h (14), alpha 0.5 to 1 (6) | `om_workability.access_windows`, `access_workability` | 29,988 |
| `persistence_tool` | Hs limit 0.75 to 5 m (31), T_POP 1 to 96 h (21), T_C 0 to 24 h (9) | `assess_weather_window`, `replay_wow_hours` on a 300-point, 3-hourly excerpt | 5,859 |

Refinement: the sweep tool inserts midpoints where a flag flips (the 80 %
target is met, a window fits, a usable window exists) or an output changes
between neighbours by more than its tolerance (1 % time-domain workability, 2 %
window workability). It stopped at the cell cap in four tables; the default
scatter table is not refined. The scatter results are step functions of the
limits. Each bin edge E has a second node at E × (1 − 1e-8), outside the
1e-9 relative tolerance of `common.limits.within_limit`.

The persistence tables add contingency time T_C to the planned operation
time T_POP. The required window is T_R = T_POP + T_C. The access table
applies the forecast factor alpha to Hs alone. A workable hour satisfies
Hs <= alpha × Hs limit and Tp <= Tp limit.

## How to read a table

- Load a table with `digitalmodel.lookup.read_csv(path)` and read it with
  `digitalmodel.lookup.weather.lookup_weather(table, [column], **point)`. That
  accepts finite positive real inputs, including NumPy scalars. T_C may be
  zero and alpha cannot exceed 1. Text, booleans, unknown axes and changes
  to a fixed input are refused. Call the function if `result.trusted` is
  False, including outside the grid, across flag or scatter steps and where
  a requested value is missing.
- Use the direct cell for window counts between Hs, Tp or alpha nodes
  and for `mean_window_h` between Hs nodes. Raising a limit can join runs
  or create new ones. Equal endpoint counts or means can hide a change,
  so the lookup lists these requested columns in `flag_boundary` when
  the other checks pass. At fixed limits, equal counts across task lengths
  remain valid because a longer task can only remove qualifying runs.
- Scatter tables: read at a node (a bin edge). Between edges the scatter value
  is constant. `op_dm_pct` (Tp limit) and `op_dm_hs_only_pct` are the Deckhand
  function, unrounded. `op_prob_pct` is `OperabilityInput` given probabilities.
  `op_pct` uses counts divided by their total (#6408). `td_pct` is
  the share of all 8,760 record hours that are workable, time domain.
  `td_valid_pct` is the scatter value rescaled to record hours.
- Persistence: `workability_pct` counts only hours in windows at least T_POP +
  T_C long. `calm_hours_pct` counts every hour at or below the limit.
  `first_window_start_h` is in hours from 2019-01-01 00:00 UTC. `mean_wait_h` is
  the conditional mean over observed waits (#6410). Both the fit and the
  wait use the same inclusive tolerance. The `_strict` columns use
  `find_persistence_window`, which needs Hs strictly below the limit and
  ceil(T_R) whole hours.
- Interpolation error on 300 random points, in percentage points of the column
  (`summary.json`, `accuracy`), as median / 90th percentile / maximum:
  - `td_pct`: 0.017 / 0.17 / 3.0.
  - Persistence `workability_pct`: 0.30 / 1.3 / 5.0.
  - Access `usable_window_pct`: 0.48 / 3.6 / 10.8.

  The error distributions cover the 300, 296 and 258 trusted points,
  respectively. Window workability changes in steps with duration. Use a
  direct calculation for a decision.

## Invariants (on every cell)

- Every percentage is finite and in [0, 100]. First starts and mean waits
  are NaN when no corresponding window fits.
- Scatter tables:
  - every workability column rises with the Hs limit and with the Tp limit;
  - a Tp limit never raises workability;
  - `OperabilityInput` equals `weather_window_operability` within its 0.1 % rounding;
  - NDBC table only: the scatter, with bins counted at their upper edges, is
    never above the time-domain value, and equals it at the bin edges.
- Persistence tables:
  - workability, calm hours and the longest window rise with the Hs limit;
  - workability, the number of usable windows and the first usable start do not
    improve with a longer T_POP or a longer T_C;
  - calm hours are independent of T_POP and T_C;
  - workability <= calm hours, and usable windows <= windows;
  - a window fits exactly when the longest window >= T_R;
  - every result depends on T_POP and T_C only through their sum;
  - a strictly-below window is also an at-or-below window, and starts no earlier;
  - the mean wait rises with T_POP and T_C and falls with the Hs limit. This is
    the one that breaks (#6410).
- Access table:
  - usable-window workability, workable hours and the longest window rise with
    the Hs limit, the Tp limit and alpha;
  - usable-window workability and the number of usable windows do not rise with
    the task length;
  - workable hours are independent of the task length;
  - a usable window exists exactly when the longest window >= the task.

`tests/lookup/test_weather_lookup.py` checks that every break has a known
cause and that the scatter tables have no remaining breaks.

## Hand calculations

Counts and windows are read straight from the CSV with plain Python
(`build_weather_table.py`, `hand_cells`):

| Cell | Hand | Table |
|---|---|---|
| H1 NDBC scatter, Hs 2.0 m, no Tp limit | 4,562 of 8,665 valid hours = 52.6486 % | 52.6486 % |
| H2 NDBC scatter, Hs 1.5 m, Tp 10 s | 802 / 8,665 = 9.2556 % | 9.2556 % |
| H3 access, 2.5 m x alpha 0.8 = 2.0 m, 1 h task | 4,562 / 8,760 record hours = 52.0776 % | 52.0776 % |
| H4 persistence, 0.75 m, 6 h, T_C 0 | 15 windows; 13, 6 and 16 h are 6 h or longer; 35 / 8,760 = 0.39954 % | 0.39954 % |
| H5 same cell, first usable window | starts at hour 5312 (2019-08-10 08:00 UTC) | 5312 |
| H6 same cell, mean wait | 20 feasible starts; mean of the 6,861 waits from hour 0 to the last feasible start, 6860 = 2155.29 h | 2155.29 h |
| H7 persistence, 3 h + 3 h | T_R = 6 h, as H4: 0.39954 % | 0.39954 % |
| H8 default scatter, Hs 6.0 m | every bin operable: 100 % | 100 % (#6409) |

## Deckhand tools

`tests/lookup/data/weather_deckhand_cells.json` holds 104 tool results captured
from the aceengineer-website MCP server at commit c6f946f, the commit the
public service reported. The capture used `mcp-server/local.js` and
`scripts/lookup/capture_weather_deckhand.py`; one live `weather_window` call
gave the same result as the local server.

- `scatter_workability` (port of `weather_window_operability`): 64 table nodes.
  - NDBC scatter, per-Tp limits and a single limit: 60 of 60 match exactly.
  - Default scatter: one exact match and three differences below 1.5e-14 percentage points.
- `weather_window` (port of `assess_weather_window`): 40 nodes of
  `persistence_tool`, comparing workability, calm hours, both window counts,
  the longest and mean window, and PASS/FAIL. All 40 match exactly. The tool
  takes at most 300 points, which is why that table is built on a 300-point
  excerpt.

## Data and sources

- `load_series(path)` reads the supplied CSV on every call. It requires
  exactly one column each for `time_utc`, `hs_m` and `tp_s`. Each timestamp
  must give a full date and time (`YYYY-MM-DDTHH:MM` or a space in place of
  `T`, with optional seconds and UTC offset). Times without an offset are UTC.
  Successive readings must be one hour apart in UTC. Heights and periods
  must be finite and positive. Leave a reading blank to record missing data.
  Each row must have no more fields than the header, and every quoted field
  must be closed; otherwise `load_series` raises `ValueError`.
- **Series:** NDBC station 46042 (Monterey), historical
  standard meteorological data, 2019. WVHT is Hs, and DPD, the dominant
  period, is used as Tp. NDBC data are US Government work. The raw file is not
  committed. `docs/lookup/weather/ndbc_46042_2019_hourly.csv` is written from it
  by `scripts/lookup/prepare_weather_data.py`, with one reading per UTC hour:
  8,760 hours, 95 of them missing. Hs runs from 0.57 to 7.53 m and Tp from 3.7
  to 21.05 s.
- **Independent data check.** A [published copy of the NDBC NetCDF record](https://github.com/tompc35/data_marine_science/blob/d2890ad1aecfe9ae144c648fc4b6d905f8a9ffa4/data/NDBC/46042h2019.nc)
  agrees on all 8,450 available Hs and Tp pairs to two decimal places in
  the same UTC hours. The copy has a gap covering the 215 further CSV
  readings from 31 October 23:00 through 9 November 21:00 UTC.
- **Full archive check.** The [NDBC 46042 archive for 2019](https://www.ndbc.noaa.gov/download_data.php?dir=data%2Fhistorical%2Fstdmet%2F&filename=46042h2019.txt.gz)
  matches all 8,760 UTC hours, including those 215 readings. Grouping
  [WVHT and DPD](https://www.ndbc.noaa.gov/faq/wavecalc.shtml) by the hour
  containing the observation gives 8,665 pairs. The 92 hours without a row
  and the 3 hours with only missing wave values give 95 blank pairs.
  The rebuilt CSV matches byte for byte. `test_hourly_csv_matches_ndbc_archive`
  pins its SHA-256 with LF line endings. To repeat the comparison from the
  repository root, run

  ```sh
  curl -fsSL https://www.ndbc.noaa.gov/data/historical/stdmet/46042h2019.txt.gz -o "$TMPDIR/46042h2019.txt.gz"
  gzip -dc "$TMPDIR/46042h2019.txt.gz" > "$TMPDIR/46042h2019.txt"
  python scripts/lookup/prepare_weather_data.py "$TMPDIR/46042h2019.txt" --out "$TMPDIR/ndbc-rebuilt.csv"
  cmp "$TMPDIR/ndbc-rebuilt.csv" docs/lookup/weather/ndbc_46042_2019_hourly.csv
  ```

- **Replay.** MET Norway's [metocean-stats 1.3.0](https://github.com/MET-OM/metocean-stats/blob/08a8ec2f4d7732809cc1606b1d7ec2d39d8f9e69/metocean_stats/WW/weather_windows.py)
  uses inclusive limits and counts steps to the next feasible start.
  Starts with no remaining window have no observed wait. The table
  multiplies the mean over observed starts by the time step in hours.
- **Sample scatter:** built from the same hours, 0.5 m by 1 s bins (Hs to
  8 m, Tp 4 to 22 s), with each reading counted in the bin whose upper edge is
  at or above it. The second scatter is the module's own synthetic default
  (`ScatterDiagram()`).
- **No hindcast.** The brief asked for a public sample hindcast. The free US
  hindcast (USACE Wave Information Studies) forbids reproducing its data for
  commercial purposes without written permission, so no hindcast data are used
  or committed. A measured buoy year is used instead.

The following references are from the original analysis. Independent
confirmation of the formulas and the 72 h criterion against the cited
publications is **not established**. The arithmetic is checked in H3 and H7.

- **T_R = T_POP + T_C:** Norwegian Ocean Industry Authority, *Interrupt
  criteria for DP operated devices* (havtil.no), and the nodynamics DNV-ST-N001
  summary. Two sources; the DNV text was not read.
- **Alpha multiplies the operational limit** (OP_WF = alpha x OP_LIM): the
  4insight alpha-factor note and the nodynamics summary. Two secondary
  sources; the DNV text was not read. The modules take alpha as an input, and
  no alpha table is used.
- **The 72 h weather-restricted limit** (DNV-ST-N001 2.6.7.1) is quoted by one
  independent source only (4insight), so it is *assumed*. The tables run to
  168 h of planned operation time without applying that criterion.
