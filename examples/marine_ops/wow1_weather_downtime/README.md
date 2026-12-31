# Waiting on weather in the Bay of Campeche

A wave height screening study replays an assumed installation sequence against measured significant wave height (Hs) at NOAA NDBC station 42055. July and August tie for the lowest P80 wait at 1.625 days. March has the highest at 14.042 days. The percentage based estimate understates mean simulated waiting by 4.514 days across all starts that finish.

## Inputs and reproduction

Use the 2010 through 2025 standard meteorological gzip files as received from the [NOAA historical archive](https://www.ndbc.noaa.gov/data/historical/stdmet/). Each filename is listed in [sources.sha256](sources.sha256). The [station page](https://www.ndbc.noaa.gov/station_page.php?station=42055) identifies the present deployment in the Bay of Campeche. Earlier positions and payloads are unverified. Each file is verified against its pinned digest before parsing.

With the checkout's `src` on the Python path (or an editable digitalmodel installation) and pandas, NumPy and PyYAML available, run from the repository root. Supply the directory of annual files as the positional argument. No download is performed.

```text
python -B examples/marine_ops/wow1_weather_downtime/study.py PATH_TO_ANNUAL_FILES
python -B -m pytest tests/marine_ops/installation --basetemp=.wow1-tmp/pt -p no:cacheprovider
```

The study writes [results.json](results.json) and [monthly.svg](monthly.svg) beside the script. An alternative output directory can be supplied with `--out`. The JSON records the input digests, annual calendar coverage, scenario, sample counts, monthly distributions and all sensitivity cases.

## Basis

[The campaign YAML](campaign.yaml) lists every ASSUMED activity, limit, duration and sequence rule. Transit requires 18 continuous hours below 2.5 m, lift 12 below 1.5 m and set down 6 below 1.0 m. Hook up accumulates 24 hours below 2.0 m and can pause. Productive work totals 60 hours. Handovers are immediate and additional contingency is zero. This is an Hs only historical replay with full knowledge of each candidate window. Vessel response, forecast error, wind, current, wave period, mobilisation outside these activities, vessel rates and costs are outside the calculation.

The parser takes the maximum valid WVHT in each UTC clock hour, including the ten minute records from 2018 onward. One valid report suffices. Gaps within a partially observed hour can hide a peak. The missing codes 99.00 and 999 are removed before reduction. Files are merged by actual timestamp before the full calendar is built. Some files begin with a report from the preceding December. Annual JSON coverage counts unique hours in the timestamp year, so file survey counts can differ at those boundaries. No valid report makes the whole hour unavailable. Equality to a limit also prevents work.

Every date at 00:00 UTC is a separate candidate start. Work runs across month and year boundaries. Incomplete starts at the end of 2025 are counted as attempted and excluded from wait distributions and activity totals. They can bias the December results. Each completed start has equal weight. Overlapping starts replay common weather and are dependent. Percentiles use linear interpolation of the empirical waits (elapsed time less productive work), grouped by UTC start month. They describe this record and scenario.

## Waiting by start month

| Start month | Finished/attempted | P50 (d) | P80 (d) | P90 (d) | Replay mean (d) | Simple (d) | Mean less simple (d) |
|---|---:|---:|---:|---:|---:|---:|---:|
| January | 496/496 | 3.542 | 11.083 | 17.896 | 13.081 | 2.042 | 11.040 |
| February | 452/452 | 4.000 | 11.150 | 33.900 | 12.544 | 1.638 | 10.907 |
| March | 496/496 | 4.313 | 14.042 | 24.208 | 10.832 | 1.809 | 9.023 |
| April | 480/480 | 3.688 | 11.750 | 20.396 | 7.970 | 1.605 | 6.365 |
| May | 496/496 | 2.521 | 7.875 | 12.604 | 4.541 | 1.058 | 3.482 |
| June | 480/480 | 0.917 | 4.892 | 7.713 | 2.734 | 0.560 | 2.173 |
| July | 496/496 | 0.125 | 1.625 | 2.729 | 0.927 | 0.235 | 0.692 |
| August | 496/496 | 0.042 | 1.625 | 2.896 | 0.909 | 0.234 | 0.676 |
| September | 480/480 | 0.083 | 2.125 | 3.688 | 1.263 | 0.276 | 0.986 |
| October | 496/496 | 1.333 | 4.875 | 7.104 | 2.589 | 0.759 | 1.830 |
| November | 480/480 | 2.042 | 5.500 | 8.463 | 3.246 | 1.143 | 2.103 |
| December | 491/496 | 2.042 | 5.417 | 9.792 | 4.367 | 1.171 | 3.195 |

The simple model credits each productive hour independently. For activity work duration `h` and strictly workable fraction `f`, estimated wait is `h × (1/f − 1)` hours. Fractions use all calendar hours, including gaps. Monthly estimates use that month's pooled weather for every activity. Replay can cross into a different month. The pooled fractions are transit 89.53%, lift 69.80%, set down 39.99%, hook up 84.11%. The resulting estimate is 0.868 days versus a simulated mean of 5.382 days. The difference includes ordering, persistence, sampling of start dates and the gap policy. The percentage estimate has no intrinsic P80.

The existing `weather_window_operability` sums counts in exact height bins. A predecessor float converts its inclusive limit to the strict limit used in both methods. One count column suffices for a period independent limit. The fraction of valid hours scales that result to the full calendar. The alternative `hours_below_threshold` requires finite regularly spaced observations and an optional statistics backend. A gapped series cannot be passed directly. `hs_limit_for_criterion`, `compute_operability` and `evaluate_go_no_go` need response or lift inputs to establish vessel limits or engineering acceptance. This replay uses declared assumptions.

## Which activity governs

| Activity | Total waiting across completed replays (h) | Share (%) |
|---|---:|---:|
| transit | 366748 | 48.63 |
| set down | 268756 | 35.64 |
| lift | 99669 | 13.22 |
| hook up | 19014 | 2.52 |

The leading activity receives the wait before it can start. The source survey shows 59.1% valid Hs hours in 2010 and a gap of 3,569 hours through May. From 2011 through 2025 every year has at least 84% coverage. Counting an outage as unavailable can overstate actual weather delay. Excluding 2010 starts puts set down first (54.91%), reduces the mean method gap to 2.846 days and reduces March P80 to 11.450 days. The JSON includes that check for every month.

## One at a time sensitivity

| ASSUMED parameter varied | P80 change at −5% (d) | At −1% (d) | At +1% (d) | At +5% (d) |
|---|---:|---:|---:|---:|
| transit, Hs limit | 0.000 | 0.000 | 0.000 | 0.000 |
| transit, continuous hours | 0.000 | 0.000 | 0.100 | 0.100 |
| lift, Hs limit | 0.083 | 0.000 | 0.000 | -0.042 |
| lift, continuous hours | 0.000 | 0.000 | 0.125 | 0.125 |
| set down, Hs limit | 1.083 | 0.208 | -0.167 | -0.750 |
| set down, continuous hours | 0.000 | 0.000 | 0.417 | 0.417 |
| hook up, Hs limit | 0.042 | 0.000 | -0.025 | -0.042 |

Each entry is the change from the pooled baseline P80 of 6.208 days. Each continuous activity’s window equals its productive duration. A duration perturbation changes both, and downtime subtracts the revised work duration. The required window is rounded up to the next whole hour. Small decreases therefore leave these windows unchanged. Hook up has no continuous window. The JSON includes effective limits or durations, completion counts and monthly P80 changes. A flat pooled percentile can conceal a change in a particular month.

## With dominant period and wind limits

A second replay ([#9479](https://github.com/vamseeachanta/digitalmodel/issues/9479) slice 4) keeps every Hs limit above and adds the ASSUMED `met_limits` of [the campaign YAML](campaign.yaml): lift and set down need dominant wave period (DPD) below 10 s and wind speed (WSPD) below 10 m/s; transit and hook up need WSPD below 15 m/s. These are round illustrative values, not vessel, lift-plan or standard limits. The same files supply DPD and WSPD, reduced to the maximum valid report in each UTC clock hour as for WVHT. NDBC defines DPD as the period with the maximum wave energy and WSPD as a speed averaged over the reporting period at the anemometer height ([measurement descriptions](https://www.ndbc.noaa.gov/faq/measdes.shtml)). WSPD is not corrected to 10 m, and the anemometer height of 42055 is not established here. The Hs-only results above are unchanged by this replay.

The answer depends on the gap policy more than on the added limits. With a missing DPD or WSPD hour blocking the activities that limit it (the baseline rule), the pooled P80 wait rises from 6.208 to 8.167 days and the mean from 5.382 to 10.898 days. Missing readings account for 1 133 751 of the 1 527 171 attributed waiting hours; WSPD has 7 322, 6 526, 7 121 and 5 552 valid hours in 2019, 2020, 2023 and 2024, against at least 8 604 in the other years from 2011. Counting those gaps as within limit gives a pooled P80 of 6.292 days and a mean of 5.422 days: the limits themselves add 0.083 days to the pooled P80. Wind blocks 25 639 and period 10 815 attributed hours in that bracket, against 348 350 for Hs.

| Start month | P80 Hs only (d) | P80 met, gaps blocked (d) | P80 met, gaps workable (d) | P90 met, gaps blocked (d) |
|---|---:|---:|---:|---:|
| January | 11.083 | 22.208 | 11.208 | 116.167 |
| February | 11.150 | 40.300 | 11.367 | 86.567 |
| March | 14.042 | 22.375 | 14.042 | 56.167 |
| April | 11.750 | 12.483 | 11.750 | 25.767 |
| May | 7.875 | 8.125 | 7.917 | 12.688 |
| June | 4.892 | 5.008 | 4.892 | 7.713 |
| July | 1.625 | 1.625 | 1.625 | 2.729 |
| August | 1.625 | 1.792 | 1.667 | 3.146 |
| September | 2.125 | 2.233 | 2.233 | 4.050 |
| October | 4.875 | 5.083 | 5.042 | 7.771 |
| November | 5.500 | 9.258 | 5.500 | 137.475 |
| December | 5.417 | 19.000 | 5.875 | 107.375 |

July has the lowest P80 in all three replays; February has the highest once the gaps block work. The two met columns bracket the result: a buoy outage is not weather, and a gap-free WSPD record or a hindcast is needed before the winter figures can be used. The JSON holds the monthly distributions, valid hours by year for each quantity, waiting by activity and by limit, and the gap-workable bracket under `with_period_and_wind`. A hindcast or buoy record describes past weather; it is not a forecast.
