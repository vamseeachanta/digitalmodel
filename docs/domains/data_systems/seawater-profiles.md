# Seawater reference profiles

Use these three casts to check how an analysis input changes with depth.
Site applicability is **not established**. The region labels are **assumed**
from the published coordinates. Each cast is a numerical reference at one
location. It supplies no seasonal distribution, design extreme or seabed depth.

| Region ID | Latitude °N | Longitude °E | Levels | Last sea pressure (dbar) | Last depth (m) |
| --- | ---: | ---: | ---: | ---: | ---: |
| western-north-pacific | 11 | 142 | 45 | 6131 | 6010.854960 |
| central-north-pacific | 9.5 | 183 | 45 | 6131 | 6011.145705 |
| baltic-sea | 59 | 20 | 8 | 101 | 100.031447 |

Table 1. [GSW-Python v3.6.23 check casts](../../../data/seawater_profiles/sources.yml),
columns 1 to 3. Longitude uses the source's 0 to 360° convention.

## Compare three casts at equal sea pressure

The [public check archive](https://github.com/TEOS-10/GSW-Python/blob/v3.6.23/gsw/tests/gsw_cv_v3_0.npz)
supplies in-situ temperature (ITS-90), absolute salinity, in-situ density
and height. Depth below the surface equals minus the published height.
The GSW function references for density and height cite IOC, SCOR and IAPSO,
TEOS-10 Manual (2010), §2.8 and Eq. 3.32.3 respectively.
The catalogue retains six decimal places for reproducibility. This precision
describes rounding only.

```python
import yaml
from digitalmodel.data_systems.seawater_properties import (
    seawater_profile_at, seawater_profile_cases,
)

regions = ["western-north-pacific", "central-north-pacific", "baltic-sea"]
cases = seawater_profile_cases(regions, [10, 50, 101])
print(yaml.safe_dump_all(cases, sort_keys=False))
level = seawater_profile_at("baltic-sea", 100.031447)
```

Three casts × three end pressures give nine cases. Each contains all levels
from the surface through its endpoint (2, 6 or 8 levels). At 101 dbar, row 8,
depths are 100.401399, 100.406258 and 100.031447 m respectively. The lookup
requires an exact stored depth. A request for 100 m fails in all three casts.

In the Baltic cast, rows 1 and 8 give the following changes by hand.

- Temperature changes by 4.4118 − 10.0460 = −5.6342 °C.
- Absolute salinity changes by 10.389468 − 6.669904 = 3.719564 g/kg.
- Density changes by 1008.687812 − 1004.881704 = 3.806108 kg/m³.

For a second check, 1 / (0.0009913870156730046 m³/kg) (specific volume,
`specvol_t_exact`, row 8, column 3) gives 1008.687812318 kg/m³.
This agrees with the rounded `rho_t_exact` within 0.0000005 kg/m³.
Both values come from GSW. This checks transcription and units only.

Viscosity is **not established** for these casts. The uniform ITTC catalogue
does not supply these pressure, temperature and salinity combinations.
The modular OrcaFlex environment builder uses constant density. The example
therefore emits only solver-neutral water blocks and makes no design decision.

## Reproduce the catalogue and checks

From the repository root with the test dependencies available, run

```sh
curl -fsSL https://raw.githubusercontent.com/TEOS-10/GSW-Python/v3.6.23/gsw/tests/gsw_cv_v3_0.npz | python scripts/metocean/build_seawater_profiles.py
python scripts/riser_capability/build_database_register.py --check
python -m pytest tests/data_systems/test_seawater_profiles_7314.py
```
