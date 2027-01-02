# Gulf buoy operational load cases

Use `generate_operational_case_specs` for a sensitivity study at the buoy depth.
Operating limits, joint probabilities and design return periods are **not established**.
The generator refuses a missing observation or a change of depth for the entire batch.

## Worked example at 192 m

For `gom_shelf_edge_ndbc_42040`, select 01, 02 and 03 UTC on 1 January 2019.
Assume a wind speed of 8 m/s and a surface current of 0.5 m/s. Use one collinear
alignment and one with wind at +30° and current at −45° from wave travel.
These offsets are assumed. No standard combination or acceptance check applies.
Three hours times two alignments give **six cases**.

| UTC hour | Hs (m) | DPD (s) | MWD (° true, from) | Wave travel (°) | Wind, spread (°) | Current, spread (°) |
|---|---:|---:|---:|---:|---:|---:|
| 01 | 1.35 | 6.67 | 153 | 117 | 147 | 72 |
| 02 | 1.44 | 6.67 | 152 | 118 | 148 | 73 |
| 03 | 1.32 | 7.14 | 153 | 117 | 147 | 72 |

NOAA NDBC 42040h2019, hourly WVHT, DPD and MWD. Travel headings increase
counterclockwise from east. DPD as the spectral peak period Tp is assumed.

At 01 UTC the wave travels towards a compass bearing of 153° + 180° = 333°.
The model angle is 90° − 333° + 360° = 117°. Adding the assumed offsets gives
147° and 72°. At the same hour, `gom_west_ndbc_42002` at 3208 m has Hs 1.85 m,
DPD 7.14 s and MWD 359°. Its travel angle wraps to 270° − 359° + 360° = 271°.
The tests compare the values exactly at the precision of the extracts.

Run the example through YAML and the modular generator without a solver licence.

```sh
python -m pytest tests/data_systems/test_environmental_load_cases_case_spec.py -k 'operational or deep_gulf'
```

## Public evidence and limits

- [NOAA NDBC annual standard meteorological files](https://www.ndbc.noaa.gov/data/historical/stdmet/),
  stations 42040, 42001 and 42002, 2019–2023 editions, columns WVHT, DPD and MWD.
  The [source manifest](../../../data/wave_scatter/sources.yml) records retrieval dates,
  reuse terms, station depths and file hashes. The paired extracts use the same
  record nearest the UTC hour within 30 minutes, with ties going to the earlier
  record. The [extractor](../../../scripts/data/ndbc_stdmet_wave_hourly.py) keeps gaps.
  It keeps no record time, so the case locator at 00 UTC on 1 January names the
  yearly file of that year and of the year before. For example, the 42001 case
  at 2020-01-01 00Z uses the 2019-12-31 23:40 record of 42001h2019.
- The January–March window is **assumed** non-hurricane. In the
  [dplyr v1.2.0 Atlantic storm data](https://github.com/tidyverse/dplyr/blob/v1.2.0/data-raw/storms.csv),
  filtering years 2019–2023 gives 622 rows with status hurricane across all
  months and zero rows of any status in months 1–3. These are track observations,
  not storm counts. The [preparation script](https://github.com/tidyverse/dplyr/blob/v1.2.0/data-raw/storms.R)
  filters NOAA NHC HURDAT2, 1851–2024 edition of 4 April 2025. The absence of
  tracks in that subset does not certify conditions at the buoy.

## Observed wind at 42040

With `observed_wind=True` at `gom_shelf_edge_ndbc_42040`, the wind of each case is
the buoy's own WSPD and WDIR at the same extract hour, and each alignment holds
only `current_deg`. Pass no `wind_speed_m_s`. The current stays **assumed**.

| UTC hour | WSPD (m/s) | WDIR (° true, from) | Wind travel (°) |
|---|---:|---:|---:|
| 01 | 4.6 | 171 | 99 |
| 02 | 5.6 | 168 | 102 |
| 03 | 5.0 | 170 | 100 |

NOAA NDBC 42040h2019, hourly WSPD and WDIR from
`data/regional_metocean/ndbc_42040_2019_2023_wind_hourly.csv.gz`. Travel is
270° − WDIR, wrapped to [0°, 360°).

- WSPD is an eight-minute mean at the 4.1 m anemometer
  ([station page](https://www.ndbc.noaa.gov/station_page.php?station=42040),
  [measurement descriptions](https://www.ndbc.noaa.gov/faq/measdes.shtml)).
  It is not converted to 10 m or to a one-hour mean.
- The wind record is the one nearest the hour within 30 minutes
  ([extractor](../../../scripts/data/ndbc_stdmet_wind_hourly.py)). It can be a
  different ten-minute record from the wave record of the same hour.
- A calm hour (0 m/s, no WDIR) or an hour without WSPD is refused. The 42001 and
  42002 wind is not extracted and is refused.
