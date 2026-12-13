# WISDEM plant finance — evaluation

**Issue:** [#1690](https://github.com/vamseeachanta/digitalmodel/issues/1690)

**Date:** 13 Nov 2026

**Disposition:** Not Evaluated against the required real-package criterion; executable integration is deferred.

## Overview and source

WISDEM is an OpenMDAO-based wind-plant design package. The bounded evaluation concerns `PlantFinance`, rather than rotor, drivetrain or tower sizing. Release `v4.2.9`, commit `54353f00fab3861919a58ca57e161f16acc247ac`, carries the [Apache-2.0 licence](https://github.com/NLRWindSystems/WISDEM/blob/54353f00fab3861919a58ca57e161f16acc247ac/LICENSE), checked 13 Nov 2026.

The [pinned component source](https://github.com/NLRWindSystems/WISDEM/blob/54353f00fab3861919a58ca57e161f16acc247ac/wisdem/plant_financese/plant_finance.py#L74-L94) declares the inputs and LCOE units. Its installed source matched the pinned bytes: SHA-256 `44d82e7d6f73b2ce4d3011deb319be6cbc943d0c3a820b6d5f794e2442382685`. The [cost expression](https://github.com/NLRWindSystems/WISDEM/blob/54353f00fab3861919a58ca57e161f16acc247ac/wisdem/plant_financese/plant_finance.py#L205-L226) reduces to `(CAPEX × FCR + OPEX) / AEP` for whole-plant costs and energy.

## Installation and environment

The [release requirements](https://github.com/NLRWindSystems/WISDEM/blob/54353f00fab3861919a58ca57e161f16acc247ac/pyproject.toml) specify Python >=3.11 and OpenMDAO >=3.45.1. OpenMDAO 3.45.2 requires NumPy >=2, conflicting with the project's `numpy<2.0.0` runtime constraint. No project extra or lock change is supplied; the complete WISDEM dependency closure was installed in an isolated environment. The pytest version and asyncio plugin below match the project constraints and retain its warnings-as-errors policy.

```bash
WISDEM_ENV="$(mktemp -d)"
MPLCONFIGDIR="$(mktemp -d)"
export MPLCONFIGDIR
uv venv --python 3.12 "$WISDEM_ENV"
uv pip install --python "$WISDEM_ENV/bin/python" \
  "wisdem==4.2.9" "openmdao==3.45.2" pydantic pyyaml plotly \
  "pytest>=7.4.3,<9" "pytest-asyncio==0.21.1"
```

Recorded versions: Python 3.12.16; WISDEM 4.2.9; OpenMDAO 3.45.2; NumPy 2.5.4; SciPy 1.18.1; MoorPy 1.2.1; pytest 8.4.2. WISDEM explicitly requires `moorpy==1.2.1`.

## Evaluated API mapping

The proposed adapter will pass values through OpenMDAO `set_val(name, value, units=unit)` and request `get_val("lcoe", units="USD/(MW*h)")`, delegating conversions to OpenMDAO. The trial wiring was checked with a recording fake; the real component was not reached.

| Input | Project value | Supplied unit |
|---|---|---|
| `machine_rating` | Turbine rating | `MW` (native `kW`) |
| `turbine_number` | Turbine count | None; discrete |
| `tcc_per_kW` | Turbine CAPEX | `USD/kW` |
| `offset_tcc_per_kW` | 0.0 | `USD/kW` |
| `bos_per_kW` | Total CAPEX minus turbine CAPEX | `USD/kW` |
| `opex_per_kW` | Year-1 OPEX | `USD/kW/yr` |
| `plant_aep_in` | `annual_energy_production_mwh(econ)` | `MW*h` (native `kW*h`) |
| `fixed_charge_rate` | Capital recovery factor | None; dimensionless |

Table 1. Proposed mapping to WISDEM 4.2.9; backend execution remains unverified.

`plant_aep_in` is supplied explicitly to avoid the default 15% wake-loss fallback. The incorrectly dimensioned upstream `plant_aep` output is not read. Positive `inflation_rate` and `decomex_per_kw` were rejected by the trial mapping because these costs cannot be represented by this fixed-charge-rate comparison.

## Cross-check and stop condition

The basis is the unchanged [public Wood/OREC YAML](../../src/digitalmodel/base_configs/modules/floating_wind_economics/floating_wind_economics.yml), SHA-256 `c13964744481826177d8304d797baedea1de70fe816764a26551ab1d35a32efe`. Both cases set OPEX escalation and decommissioning to zero through `ProjectEconomics.from_mapping`, without editing the YAML. For the first case, CRF(0.06, 25) = 0.078226718, BOS = 5,498 USD/kW and AEP = 2,168,100 MWh. The reference is 172.235763662 USD/MWh, rather than the published approximately 184 USD/MWh case that includes those costs.

| Discount rate | Life (yr) | Capacity factor | Discounted reference (USD/MWh) | WISDEM (USD/MWh) | Relative difference |
|---|---|---|---|---|---|
| 0.06 | 25 | 0.50 | 172.235763661918 | Not Evaluated | Not Evaluated |
| 0.08 | 20 | 0.45 | 238.444253702949 | Not Evaluated | Not Evaluated |

Table 2. Existing `compute_lcoe` references; neither WISDEM result was obtained, so agreement to the required relative tolerance of 1e-9 is not established.

The trial tests were written before the adapter. Initial collection failed on the absent module; the project-environment run then gave **15 passed, 2 skipped** (both skips: `wisdem/openmdao not installed`). The required isolated run was:

```bash
PYTHONPATH=src "$WISDEM_ENV/bin/python" -m pytest -m "not solver" \
  -p no:cacheprovider tests/floating_wind/test_wisdem_finance.py -q -rs
```

Its summary was **2 failed, 15 passed in 14.82s**, with zero skips. Both `test_wisdem_plant_finance_reproduces_compute_lcoe` cases failed during import: WISDEM loads its glue code, which imports MoorPy; compilation of `moorpy/Catenary.py:847` raised **`SyntaxError: invalid escape sequence '\p'`** under the repository's warnings-as-errors policy. Source-only compilation reproduced the invalid escape. No licensed solver was involved.

The [approved revision 2 stop condition](https://github.com/vamseeachanta/digitalmodel/issues/1690#issuecomment-6858645617) requires the documentation-only fallback when this import fails. The trial adapter and its tests are therefore excluded from the change; the historical test command above records the experiment and does not name a shipped test file. Test thresholds and warning filters remain unchanged.

## Fit and later work

The existing discounted economics engine remains the consumer and reference. The fixed-charge-rate identity establishes the mapping's premise only; it does not establish a working backend integration. Adoption requires a passing fresh-environment run of both real-package cases, with zero skips and relative differences <=1e-9.

Later work will resolve the upstream import blocker, repeat the required gate, decide the project NumPy 2 migration and optional dependency extra, and establish isolated CI. Rotor, drivetrain and tower sizing, ORBIT/LandBOSSE balance-of-system models, and coupling to [FLORIS #1688](https://github.com/vamseeachanta/digitalmodel/issues/1688) or [WEIS #1692](https://github.com/vamseeachanta/digitalmodel/issues/1692) remain outside this evaluation. Issue [#1690](https://github.com/vamseeachanta/digitalmodel/issues/1690) remains open.
