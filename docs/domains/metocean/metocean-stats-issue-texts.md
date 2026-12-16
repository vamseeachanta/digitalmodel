# Ready-to-file issue texts from the metocean-stats evaluation

Status: drafts. Filing is the owner's step; none of these has been posted.

Two kinds of issue came out of the evaluation:

- D1 and D2 are defects in digitalmodel's own code. They go to the digitalmodel
  tracker. D1 is fixed on branch `desk/metoc1`; its issue records the defect for
  anyone holding earlier results.
- U1 to U3 are defects in metocean-stats, checked against its default branch
  (commit `08a8ec2`, version 1.3.0, 24 Nov 2026) and reproduced on the
  published 1.2.0. They go to github.com/MET-OM/metocean-stats.

Reproducers were run with Python 3.11, numpy 1.26.4, pandas 2.3.3, scipy 1.17.1,
metocean-stats 1.2.0.

---

## D1 (digitalmodel): `MetoceanClient.calculate_extremes` reads the return period as a record count

**Title:** `MetoceanClient.calculate_extremes` returns 50- and 100-year levels about half the annual-maxima value

**Body:**

`calculate_extremes` fits `scipy.stats.gumbel_r` to every record in the stream
and evaluates `ppf(1 - 1/T)`. The fit is to all records, not annual maxima, so
`T` counts records, not years. On a 3-hourly record the "50-year" value is the
level exceeded once in 50 records (150 h).

| Record | Method | 50 y Hs (m) | 100 y Hs (m) |
| --- | --- | --- | --- |
| NORA10 test record, 1958 to 1979, 3-hourly | `calculate_extremes` (before the fix) | 5.504 | 6.192 |
| Same | Gumbel MLE on calendar-year maxima (metocean-stats `return_levels_annual_max`) | 12.435 | 13.001 |

Table D1. Difference: -55.7 % (50 y), -52.4 % (100 y).

The default `return_periods=[1, 10, 50, 100]` also gives `p = 0` for `T = 1`
and a level of minus infinity.

Reproducer:

```python
import numpy as np, pandas as pd
from scipy import stats
from digitalmodel.data_systems.data_procurement.metocean.client import MetoceanClient

rng = np.random.default_rng(1)
t = pd.date_range("1990-01-01", "2019-12-31 21:00", freq="3h")
hs = rng.gumbel(2.0, 0.6, t.size)
stream = lambda: ({"timestamp": a.to_pydatetime(), "hs": float(b)} for a, b in zip(t, hs))
client = MetoceanClient.__new__(MetoceanClient)
old = client.calculate_extremes_all_records(stream(), "hs", [1, 50])   # body before the fix
am = pd.Series(hs, index=t).groupby(t.year).max()
ref = stats.gumbel_r.isf(1 / 50, *stats.gumbel_r.fit(am))
print(old, ref)
# {1: -inf, 50: 4.342} 9.446  (-54 % at 50 years)
```

Fix: `calculate_extremes` now delegates to metocean-stats
`return_levels_annual_max` (GUM) on calendar-year maxima and rejects `T <= 1`
(branch `desk/metoc1`). The old body is kept as the deprecated
`calculate_extremes_all_records`. Any result produced with the old method
should be recomputed.

---

## D2 (digitalmodel): `WoWEstimate` understates waiting on weather

**Title:** `WoWEstimate` understates mean waiting time by 49 to 75 % against a historical replay

**Body:**

`WoWEstimate.estimate_wow_hours` uses `(1/operability - 1) * duration`. That
assumes unworkable hours are spread evenly. Storms cluster, so a vessel that
arrives during a storm waits for all of it.

| Case | `WoWEstimate` (contingency 1.0) | Replay (metocean-stats `WeatherWindow`; independent replay equal) | Difference |
| --- | --- | --- | --- |
| NORA10, Hs 2.5 m, 24 h, all year | 11.8 h | 47.3 h | -75 % |
| NORA10, January starts | 33.1 h | 90.7 h | -64 % |
| NORA10, July starts | 2.3 h | 5.0 h | -54 % |
| NDBC 44025, Jan 2022, Hs 2.0 m, 12 h | 4.5 h | 8.8 h | -49 % |

Table D2. Mean waiting time from a random start to the start of an unbroken window of the operation length.

Reproducer:

```python
import numpy as np
from digitalmodel.orcaflex.weather_window import WoWEstimate

# 1-hourly records with 50 % operability: storms of L hours at Hs 3.0 m
# alternate with calms of L hours at Hs 1.0 m. The operation needs 6 h below 2.0 m.
for L in (12, 48):
    hs = np.tile(np.r_[np.full(L, 3.0), np.full(L, 1.0)], 30)
    ok = hs <= 2.0
    starts = [i for i in range(hs.size - 6) if ok[i:i + 6].all()]
    wait = [min(s - i for s in starts if s >= i) for i in range(starts[-1] + 1)]
    wow = WoWEstimate(operation_duration_hours=6, operability_pct=100 * ok.mean(),
                      contingency_factor=1.0).estimate_wow_hours()["base_wow_hours"]
    print(L, round(np.mean(wait), 1), wow)
# 12 6.3 6.0
# 48 14.8 6.0
```

The formula has no persistence input, so it cannot separate a climate of short
storms from one of long storms with the same operability.

Proposed resolution: keep the class as a screening formula (the docstring now
says so, with these figures), and use `HourlyCampaign` or `WeatherWindow` when a
time series exists. Optionally add a persistence-based estimate that takes mean
storm duration as an input.

---

## U1 (metocean-stats): `weather_window_length` mixes steps and hours, and fails with no window

**Title:** `weather_window_length`: first waiting time is in time steps, not hours; IndexError when no window exists

**Body:**

In `stats/general.py`, `weather_window_length`, the branch for the first
window appends `diff` (a count of steps) before the loop that appends
`diff*timestep` (hours):

```python
elif s==0:
    diff=s0[s]
    a=0
    wt.append(diff)          # steps, not hours
    while (diff!=0):
        diff=s0[s]-a-1
        wt.append(diff*timestep)
```

With `timestep=1` the two agree, so hourly tests pass. With 3-hourly data the
first waiting time is a third of its true value. Also, `s0[-1]` raises
`IndexError` when no window of the operation length exists, and waiting times
after the last window are dropped. `WeatherWindow` (1.3.0) does not have these
problems and should be the reference for a fix.

Reproducer:

```python
import pandas as pd
from metocean_stats.stats import general

idx = pd.date_range("2000-01-01", periods=8, freq="3h")
hs = pd.Series([3, 3, 1, 1, 3, 1, 1, 1], index=idx, dtype=float)
print(general.weather_window_length(hs, threshold=2.0, op_duration=6, timestep=3)[0])
# 0.3333 d. Expected: waits 6, 3, 0, 6, 3, 0, 0 h; (18/7 + 6)/24 = 0.3571 d.
# The same record at timestep=1, op_duration=2 gives 0.1190 d = (6/7 + 2)/24, as expected.
general.weather_window_length(pd.Series(3.0, index=idx), threshold=2.0, op_duration=6, timestep=3)
# IndexError: list index out of range
```

On the NORA10 test record (Hs 2.5 m, 24 h) the legacy mean is 54.1 h against
47.3 h from `WeatherWindow`, +14 %.

Suggested fix: append `diff*timestep`, return NaN statistics when no window
exists, or deprecate the function in favour of `WeatherWindow`.

---

## U2 (metocean-stats): `return_levels_annual_max` changes T = 1 silently and fails late on unknown distributions

**Title:** `return_levels_annual_max`: period 1 replaced by 1.6 without warning; unknown `dist` prints then raises UnboundLocalError

**Body:**

1. A requested period of 1 year is replaced by 1.6 and the returned index says
   1.6. A caller that looks up `T = 1` gets a KeyError, and one that zips
   results with its own list mislabels the row.
2. An unknown `dist` (for example `"gev"`) prints a message and then raises
   `UnboundLocalError`. The same pattern is in `return_levels_pot`,
   `return_levels_idm` and the `*_uncertainty` variants.

Reproducer:

```python
import numpy as np, pandas as pd
from metocean_stats.stats import extreme

rng = np.random.default_rng(1)
t = pd.date_range("1990-01-01", "1999-12-31 21:00", freq="3h")
df = pd.DataFrame({"hs": rng.gumbel(2, 0.6, t.size)}, index=t)
print(list(extreme.return_levels_annual_max(df, "hs", dist="GUM", periods=[1, 10]).index))
# [1.6, 10.0]
extreme.return_levels_annual_max(df, "hs", dist="gev", periods=[10])
# prints "please check method/distribution ..." then UnboundLocalError
```

Suggested fix: raise `ValueError` for `T <= 1` (or document the substitution
and warn), and raise `ValueError` for an unknown `dist` before any work.

---

## U3 (metocean-stats): `return_levels_pot` records `r="48h"` whatever was passed

**Title:** `return_levels_pot`: `attrs['r']` is hard-coded to "48h"

**Body:**

`df.attrs['r'] = '48h'` ignores the `r` argument, so a table produced with
`r="72h"` reports 48 h declustering. Separately, the event rate divides by
`years[-1] - years[0] + 1`, the span of calendar years, so a record that starts
in December counts that year in full; the docstring could state that complete
years are expected.

Reproducer:

```python
import numpy as np, pandas as pd
from metocean_stats.stats import extreme

rng = np.random.default_rng(1)
t = pd.date_range("1990-01-01", "1999-12-31 21:00", freq="3h")
df = pd.DataFrame({"hs": rng.gumbel(2, 0.6, t.size)}, index=t)
out = extreme.return_levels_pot(df, "hs", dist="GP", periods=[10],
                                threshold=float(df.hs.quantile(0.98)), r="72h")
print(out.attrs["r"])   # 48h
```

Suggested fix: `df.attrs['r'] = r`.
