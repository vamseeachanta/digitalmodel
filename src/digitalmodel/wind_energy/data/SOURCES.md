# Data sources for digitalmodel.wind_energy

| File | Source | Licence | Fetched |
|---|---|---|---|
| `ndbc_44008_2023_hourly.csv.gz` | NOAA National Data Buoy Center, station 44008 (Nantucket, 3 m discus buoy, 40.50 N 69.25 W, 73 m water depth), standard meteorological data 2023: https://www.ndbc.noaa.gov/data/historical/stdmet/44008h2023.txt.gz | United States Government work, public domain (https://www.weather.gov/disclaimer) | 17 Dec 2026 |
| `iea15mw_power_ct.csv` | IEA Wind TCP Task 37, IEA-15-240-RWT, `Documentation/IEA-15-240-RWT_tabular.xlsx`, sheet "Rotor Performance", repository IEAWindTask37/IEA-15-240-RWT at commit 28ae083 | Apache-2.0 | 17 Dec 2026 |
| `lillgrund_row_power.csv`, `lillgrund_layout.csv`, `swt23_93_power_ct.csv` | PyWake (DTU Wind Energy), wheel `py_wake-2.6.5-py3-none-any.whl` from PyPI, https://files.pythonhosted.org/packages/7f/93/fe1b27c7a20ee2535aadaf6333d7458b0aacc39aecea5a4fb80c920d8b7f/py_wake-2.6.5-py3-none-any.whl (sha256 10937e333a514a83d555d41b216bffc3835145a842d6203bd06c71ef001c455a): `py_wake/validation/data/Lillgrund_WFdata_wd{105,120,207,222}_Row{4,6,B,D}.dat` (measured rows) and `py_wake/validation/lillgrund.py` (layout, SWT-2.3-93 power and Ct table) | MIT, Copyright (c) 2018 TOPFARM | 19 Dec 2026 |

## Inputs of the `foundation` cost basis

Read 19 Dec 2026; the values sit in the case file under `cost_bases.foundation`.

- Soil: OC3 Phase II profile, NREL/TP-5000-48191 (December 2010), Fig. 17,
  https://www.osti.gov/servlets/purl/1004009: sand to 36 m, effective unit
  weight 10.0 kN/m3, friction angle 33.0, 35.0 and 38.5 degrees. The relative
  density class (medium dense) is an assumption. It is not the soil of the site.
- Sand p-y coefficients and initial modulus: OpenPile `api_sand`,
  https://openpile.readthedocs.io/en/latest/_modules/openpile/utils/py_curves.html.
- First-mode damping: Stamou et al., arXiv 2611.29334v1 (22 November 2026),
  https://arxiv.org/abs/2611.29334: 9.4% fore-aft in operation, 1.0% tower
  modal damping, used here for the parked turbine.

## Cost rates of the `quantities` cost basis

NREL ORBIT, PyPI package orbit-nrel 1.3.1 (https://pypi.org/project/orbit-nrel/1.3.1/,
wheel uploaded 21 Oct 2026, sha256
721d4654e6d728ba99f472f1835e4339ccaf708755b173250c8ac7bbc4b08ce4, Apache-2.0),
read 19 Dec 2026: `ORBIT/phases/design/oss_design.py` (substation sizing),
`ORBIT/phases/install/install_phase.py` (port months),
`ORBIT/core/defaults/common_costs.yaml` (rates, 2024 USD; CHANGELOG 1.2 states
procurement year 2024). The rates sit in the case file under
`cost_bases.quantities`. The package's monopile, transition piece, cable and
vessel rates equal those the reference case cites from ORBIT commit ed8f76cb.

Installation in the same basis (all read 19 Dec 2026):

| Item | Value | Money year | Source |
|---|---|---|---|
| Heavy feeder; scour protection vessel | 147,239; 149,907 USD/day | 2024 USD | ORBIT 1.3.1 `library/vessels/`, `ORBIT/core/defaults/costs_by_procurement_year.csv` |
| Onshore substation construction | 5,214,158 USD each (HVAC) | 2024 USD | ORBIT 1.3.1 `common_costs.yaml` `onshore_construction_rate` |
| Labour | 46.50 USD per hour worked | December 2023 | BLS, Employer Costs for Employee Compensation, USDL-24-0485, 13 Mar 2024, Table 4, construction, total compensation: https://www.bls.gov/news.release/archives/ecec_03132024.htm |
| Full-time year | 2,080 h | - | BLS, Occupational Employment and Wage Statistics: https://www.bls.gov/oes/2023/may/oes499081.htm |
| Crew sizes, onshore progress rates, landfall weeks | 25 port workers; 20 per onshore crew; 35 m/day; 2 + 6 per conduit + 1 weeks | - | Vineyard Northeast COP Appendix II-A (March 2024), Tables 2.2-10 and 2.2-11: https://www.boem.gov/sites/default/files/documents/renewable-energy/state-activities/VNE%20COP%20App%20II-A%20Air%20March%202024_PUBLIC_0.pdf |
| Comparison breakdown | 112, 172, 226, 305, 15 USD/kW (830) | 2023 USD | NREL/PR-5000-91775, slides 37 and 65: https://www.osti.gov/servlets/purl/2479271 |

## Processing of the NDBC file

- Missing value codes (99, 999, 9999) removed; missing fields stay empty.
- One record per hour: for each field, the valid record nearest the top of the
  hour within 30 minutes. Wind uses the :00 record; waves in 2023 were reported
  at :10 and :40, so wave values come from :10.
- Columns: `time_utc, wspd_ms, wdir_deg, wvht_m, dpd_s` (wind at anemometer
  height, direction the wind comes from, significant wave height, dominant
  period).
- Completeness 2023: wind speed 99.8%, direction 99.8%, Hs 99.3%, period 99.3%.
- Station page anemometer height 3.8 m; the NDBC metadata XML gives 5.0 m. The
  workflow uses 3.8 m and reports 5.0 m as a sensitivity.
- NDBC climatic summary 1982 to 2008: mean wind 12.6 kn (6.48 m/s) against the
  2023 mean of 6.04 m/s, hence the long-term factor 1.07 in the reference case.

The raw NDBC download is collected with the NDBC client in the worldenergydata
repository (`worldenergydata.metocean.ndbc`) or directly from the URL above.

## Lillgrund measured row power (wake check, #5199)

- Farm: Lillgrund, 48 Siemens SWT-2.3-93 turbines (92.6 m rotor, 65 m hub),
  4.3 D apart along rows B and D (aligned with 222 deg) and 3.3 D along rows
  4 and 6 (aligned with 120 deg). Positions are UTM easting and
  northing as packaged in PyWake.
- Measured data: one file per direction and row, columns turbine position,
  mean power over the first turbine's mean power, standard deviation over
  the first turbine's mean power, number of 10 minute samples. Header of each
  file: `wd=<direction>+-2.5 deg, U=9+-0.5 m/s`. Rows B and D at 207 and
  222 deg, rows 4 and 6 at 105 and 120 deg; turbines missing from the layout
  or without data are `nan` in the source and left out here (56 values, 48 of
  them downstream of the first turbine).
- The values are tabulated in the source files, not read off a figure; the
  reading error is the rounding to 4 decimals (0.00005). The statistical
  error of each mean, standard deviation over the square root of the sample
  count, is 0.004 to 0.019.
- PyWake's validation case runs these files at 9 m/s and turbulence intensity
  4.8 %. Its validation suite compares against the same three farms
  (Wieringermeer, Lillgrund, Horns Rev) as van der Laan et al., "The
  k-epsilon-fP model applied to wind farms", Wind Energy 18 (2015) 2065-2084,
  doi:10.1002/we.1804. That the files come from that paper is not
  established: the paper could not be read from this session (publisher and
  repository hosts blocked) and the PyWake files name no provenance beyond
  their headers, so the measurement filtering (stability, availability) is
  not established either.
- Turbine index of each row (layout order): B 14, 13, 12, 11, 10, 9, 8, 7;
  D 29, 28, 27, -, 26, 25, 24, 23; 6 2, 9, 17, 25, 32, 37, 42, 46;
  4 4, 11, 19, -, -, 39, 44 (from `py_wake/validation/validation.py`).
- Addresses tried and blocked from this session: osti.gov, orbit.dtu.dk,
  core.ac.uk, wes.copernicus.org, iopscience.iop.org, arxiv.org, zenodo.org,
  gitlab.windenergy.dtu.dk; the PyWake 2.6.20 wheel no longer carries the
  validation data.
