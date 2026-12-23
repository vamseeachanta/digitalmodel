# Weather windows and scatter workability: lookup tables (P14 module 28)

**Answer.** Five tables, 73,179 cells, built from one public year of hourly buoy
data (NDBC 46042, 2019) and the module's own default scatter diagram. Three
distinct module errors break invariants, and four more faults came from
unusual-input probes. Each has an issue; none is fixed here:

| Issue | Function | What breaks | Cells |
|---|---|---|---|
| #6408 | `orcaflex.weather_window.OperabilityInput` | A scatter of counts gives workability up to 866,500 % (counts summed as probabilities) | 18,998 of 19,942 NDBC cells |
| #6409 | `marine_ops...operability.weather_window_operability` | 100.00000000000003 % when every bin of a fractional scatter is operable | 400 of 1,400 default-scatter cells |
| #6410 | `orcaflex.weather_window.WoWEstimate.replay_wow_hours` | A longer operation, more contingency or a lower Hs limit can show a shorter mean wait (censored starts dropped) | 368 neighbour pairs |
| #6411 | `orcaflex.weather_window.ScatterDiagram` | Negative occurrences and an array smaller than the bins accepted | probe |
| #6412 | `weather_window_operability` | NaN Hs limit (gives 0 %) and NaN bin centre (row dropped) accepted | probe |
| #6413 | `weather_window.workflow.assess_weather_window` | Boolean Hs limit accepted as 1 m | probe |
| #6414 | `assess_weather_window` | Infinite Hs reading treated as a missing reading | probe |

The negative-count probe of `weather_window_operability` is the open #6013.

Everything the brief named holds on every cell of every table: a higher limit
never lowers workability, a longer operation (or more contingency) never
raises the number of usable windows, and workability stays between 0 and 100 %,
except in the #6408 and #6409 columns above. The access table (Hs, Tp, task and
alpha) has no break. All eight hand calculations agree with the table to within
3e-14. The Deckhand tools agree too: `weather_window` on all 40 cells exactly,
and `scatter_workability` on 60 of 64 exactly. The other 4 differ by at most
2.8e-14 percentage points: summation order on a fractional scatter, and the
tool's own 100 % endpoint (#6409).

## The tables

Each cell calls the module; no formula is repeated. Build them with
`python scripts/lookup/build_weather_table.py` (about 3 minutes). They go to
`reports/lookup/weather/` (CSV, Parquet, meta JSON and the violation lists,
not in git). `summary.json` here holds every count quoted on this page.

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
limits, so every bin edge is an axis value, with a probe 1e-8 below it (outside
the 1e-9 tolerance of `common.limits.within_limit`).

Contingency enters twice, as the modules define it. The contingency time T_C
is added to the planned operation time, so the required window is the
operation reference period T_R = T_POP + T_C. The forecast factor alpha
multiplies the Hs limit (`om_workability`: workable when Hs <= alpha x limit).

## How to read a table

- Load a table with `digitalmodel.lookup.read_csv(path)` and read it with
  `digitalmodel.lookup.weather.lookup_weather(table, [column], **point)`. That
  refuses NaN, infinite, negative, zero (except T_C) and boolean inputs, and it
  accepts NumPy scalars. `result.trusted` is False outside the grid or across a
  flag boundary: call the function there instead.
- Scatter tables: read at a node (a bin edge). Between edges the scatter value
  is constant. `op_dm_pct` (Tp limit) and `op_dm_hs_only_pct` are the Deckhand
  function, unrounded. `op_prob_pct` is `OperabilityInput` given probabilities.
  `op_pct` is `OperabilityInput` given counts, and is wrong (#6408). `td_pct` is
  the share of all 8,760 record hours that are workable, time domain.
  `td_valid_pct` is the scatter value rescaled to record hours.
- Persistence: `workability_pct` counts only hours in windows at least T_POP +
  T_C long. `calm_hours_pct` counts every hour at or below the limit.
  `first_window_start_h` is in hours from 2019-01-01 00:00 UTC. `mean_wait_h` is
  the replayed mean wait (see #6410 before using it). The `_strict` columns use
  `find_persistence_window`, which needs Hs strictly below the limit and
  ceil(T_R) whole hours.
- Interpolation error on 300 random points, in percentage points of the column
  (`summary.json`, `accuracy`), as median / 90th percentile / maximum:
  - `td_pct`: 0.017 / 0.17 / 3.0.
  - Persistence `workability_pct`: 0.30 / 1.3 / 5.0.
  - Access `usable_window_pct`: 0.48 / 3.6 / 10.8.

  A lookup takes about 20 to 50 µs, against 0.8 to 3.3 ms for a direct call.
  Window workability is a step function of the duration, so call the function
  for a decision.

## Invariants (on every cell)

- Every table: no NaN in the result columns, and every percentage in [0, 100].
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

`tests/lookup/test_weather_lookup.py` asserts that every break has a known
cause (`KNOWN_BREAKS`), so the tests stay green after the fixes.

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
| H8 default scatter, Hs 6.0 m | every bin operable: 100 % | 100.00000000000003 % (#6409) |

## Deckhand tools

`tests/lookup/data/weather_deckhand_cells.json` holds 104 tool results captured
from the aceengineer-website MCP server at commit c6f946f, the commit the
public service reported. The capture used `mcp-server/local.js` and
`scripts/lookup/capture_weather_deckhand.py`; one live `weather_window` call
gave the same result as the local server.

- `scatter_workability` (port of `weather_window_operability`): 64 table nodes.
  - NDBC scatter, per-Tp limits and a single limit: 60 of 60 match exactly.
  - Default scatter: 4 cells differ by at most 2.8e-14 percentage points.
- `weather_window` (port of `assess_weather_window`): 40 nodes of
  `persistence_tool`, comparing workability, calm hours, both window counts,
  the longest and mean window, and PASS/FAIL. All 40 match exactly. The tool
  takes at most 300 points, which is why that table is built on a 300-point
  excerpt.

## Data and sources

- **Series:** NDBC station 46042 (Monterey, 36.787 N 122.408 W), historical
  standard meteorological data, 2019. WVHT is Hs, and DPD, the dominant
  period, is used as Tp. NDBC data are US Government work. The raw file is not
  committed. `docs/lookup/weather/ndbc_46042_2019_hourly.csv` is written from it
  by `scripts/lookup/prepare_weather_data.py`, with one reading per UTC hour:
  8,760 hours, 95 of them missing. Hs runs from 0.57 to 7.53 m and Tp from 3.7
  to 21.05 s.
- **Sample scatter:** built from the same hours, 0.5 m by 1 s bins (Hs to
  8 m, Tp 4 to 22 s), with each reading counted in the bin whose upper edge is
  at or above it. The second scatter is the module's own synthetic default
  (`ScatterDiagram()`).
- **No hindcast.** The brief asked for a public sample hindcast. The free US
  hindcast (USACE Wave Information Studies) forbids reproducing its data for
  commercial purposes without written permission, so no hindcast data are used
  or committed. A measured buoy year is used instead.
- **T_R = T_POP + T_C:** Norwegian Ocean Industry Authority, *Interrupt
  criteria for DP operated devices* (havtil.no), and the nodynamics DNV-ST-N001
  summary. Two sources; the DNV text was not read.
- **Alpha multiplies the operational limit** (OP_WF = alpha x OP_LIM): the
  4insight alpha-factor note and the nodynamics summary. Two secondary
  sources; the DNV text was not read. The modules take alpha as an input, and
  no alpha table is used.
- **The 72 h weather-restricted limit** (DNV-ST-N001 2.6.7.1) is quoted by one
  independent source only (4insight), so it is *assumed*. The tables run to
  168 h whatever it is.
