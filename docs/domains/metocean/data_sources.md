## Data Sources

The catalogue of open metocean data sources and open-source codes lives in
worldenergydata, not here:
`worldenergydata.metocean.open_catalogue`
(`worldenergydata/packages/worldenergydata-metocean/src/worldenergydata/metocean/open_catalogue.py`).
Each entry gives the licence, coverage, access (keyless or free account), the
publisher page the statement was checked against, and a runnable example.
Licence and coverage were last checked on 2026-12-17.

| Source | Kind | Period | Access | Licence |
| --- | --- | --- | --- | --- |
| ICOADS | ship observations | 1662 to present | keyless | United States Government, unrestricted |
| NOAA NDBC buoys (stdmet) | buoy observations | 1970s to present, by station | keyless | public domain |
| NDBC industry ADCP currents | buoy observations | by platform | keyless | public domain |
| IOOS and GCOOS ERDDAP | buoy observations | by dataset | keyless | by dataset |
| Copernicus Marine altimeter Hs (L3, L4) | satellite | 1991 to 2023 (L3) | free account | Copernicus Marine licence |
| ERA5 | reanalysis | 1940 to present | free account | CC-BY-4.0 |
| Copernicus Marine WAVERYS | reanalysis | 1980 to present | free account | Copernicus Marine licence |
| NCEP WAVEWATCH III hindcasts | hindcast | 1979 to 2009; 2005 to 2019 | keyless | public domain |
| WAVEWATCH III global (PacIOOS ERDDAP) | forecast archive | 2017 to present | keyless | free use, no warranty |
| ECMWF open data | forecast | recent runs | keyless | CC-BY-4.0 |
| HURDAT2 | storm tracks | 1851 to present | keyless | public domain |
| Open-Meteo Marine | aggregator | forecast and history | keyless | CC-BY-4.0 data; free API non-commercial only |

The streaming clients in
`digitalmodel.data_systems.data_procurement.metocean` remain for in-memory
use inside analyses. For new source entries, licences or fetch helpers, extend
the worldenergydata catalogue and its tests.
