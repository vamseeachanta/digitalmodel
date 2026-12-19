# Data sources for digitalmodel.wind_energy

| File | Source | Licence | Fetched |
|---|---|---|---|
| `ndbc_44008_2023_hourly.csv.gz` | NOAA National Data Buoy Center, station 44008 (Nantucket, 3 m discus buoy, 40.50 N 69.25 W, 73 m water depth), standard meteorological data 2023: https://www.ndbc.noaa.gov/data/historical/stdmet/44008h2023.txt.gz | United States Government work, public domain (https://www.weather.gov/disclaimer) | 17 Dec 2026 |
| `iea15mw_power_ct.csv` | IEA Wind TCP Task 37, IEA-15-240-RWT, `Documentation/IEA-15-240-RWT_tabular.xlsx`, sheet "Rotor Performance", repository IEAWindTask37/IEA-15-240-RWT at commit 28ae083 | Apache-2.0 | 17 Dec 2026 |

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
