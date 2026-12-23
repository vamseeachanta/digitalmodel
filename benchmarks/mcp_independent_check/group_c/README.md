# Independent MCP check, group C

Geotechnical, corrosion, fatigue, wells and economics tools of the Deckhand MCP service, each
checked against values worked out without the tool.

**161 of 167 cases pass on the 11 tools. The live service matched every one of its 143 cases;
the 6 findings are all in the ported Python functions (direct channel), on NaN, NumPy integer
and impossible-geometry inputs that the live tool's schema already stops.** Live capture at
service revision `c6f946f9`, 23 December 2026. Details in [results.csv](results.csv).

| Tool | Cases | Live (mcp) | Ported function (direct) | Assumed |
|---|---:|---:|---:|---:|
| pile_axial_capacity_clay | 17 | 13 / 13 | 15 / 17 | 4 |
| mudmat_bearing_capacity | 16 | 14 / 14 | 16 / 16 | 8 |
| cathodic_protection_anode_design | 14 | 12 / 12 | 14 / 14 | 4 |
| corrosion_capacity | 19 | 17 / 17 | 18 / 19 | 1 |
| sn_fatigue_life | 16 | 14 / 14 | 14 / 14 | 4 |
| casing_kick_tolerance | 12 | 10 / 10 | 11 / 11 | 0 |
| cash_flow_value | 18 | 16 / 16 | 18 / 18 | 0 |
| cost_escalation_factor | 12 | 10 / 10 | 11 / 12 | 0 |
| cost_scope_crosscheck | 17 | 15 / 15 | 16 / 17 | 10 |
| decline_and_eur | 13 | 11 / 11 | 11 / 12 | 0 |
| wind_lcoe | 13 | 11 / 11 | 13 / 13 | 1 |
| **Total** | **167** | **143 / 143** | **157 / 163** | **32** |

A row that only the tool's schema refuses counts as a pass on the direct channel ("not run").

| Finding | Case (direct channel) | Expected | Computed | Issue |
|---|---|---|---|---|
| `alpha_method_capacity` does not check D | `pile_axial_capacity_clay / unusual_nan_diameter_direct` | ValueError | NaN kN | digitalmodel #5988 |
| `piles._finite` refuses NumPy integers | `pile_axial_capacity_clay / unusual_numpy_integer_wall_direct` | 19,387.775 kN | ValueError | digitalmodel #5987 |
| F101 geometry check is `t >= D`, not `2t >= D` | `corrosion_capacity / unusual_wall_above_half_diameter_refused` | ValueError | 193,407.217 psi | digitalmodel #6250 |
| NaN rate dropped by the `rate > 0` filter | `decline_and_eur / unusual_nan_rate_direct` | ValueError | fit from the other 23 months | digitalmodel #6251 |
| escalation port refuses NumPy integers | `cost_escalation_factor / unusual_numpy_integer_inputs_direct` | factor 1.0264674 | McpInputError | worldenergydata #2654 |
| scope-crosscheck port refuses NumPy integers | `cost_scope_crosscheck / unusual_numpy_integer_inputs_direct` | wells range 2 to 23 | ScopeInputError | worldenergydata #2654 |

`results.csv` was written with worldenergydata importable (origin/main `c77dfeae4`). Without it,
the three economics tools' direct rows read "not run" and the offline replay reports a difference.

## What is checked

Each tool has a case file in [cases/](cases/). A case gives the tool arguments, the expected
result fields with units and a tolerance, the source and the arithmetic. The expected value is a
published worked example or an independent closed form, written from the published method and not
from the tool's code. A value or formula confirmed in fewer than two independent sources is marked
`assumed`. Each case runs on two channels:

- `mcp`: the live reply of the public service, captured in [capture/](capture/);
- `direct`: the digitalmodel function the tool is ported from (worldenergydata for the three
  economics tools), called in-process. NaN and NumPy integer inputs, which JSON cannot carry, run
  on this channel only.

A case passes when every row on every channel matches. Each file's `UNITS_AND_DEFAULTS` records the
check of the tool's stated units and defaults against the function signature.

## Reproduce

From the repository root, with digitalmodel importable:

```sh
python benchmarks/mcp_independent_check/group_c/check_c.py            # replay; confirms results.csv
python benchmarks/mcp_independent_check/group_c/check_c.py --strict   # also fails on findings
python benchmarks/mcp_independent_check/group_c/check_c.py --live "$MCP_URL" --write
```

The replay makes no network call. `--live` posts one JSON-RPC request per case (at most 150 a
minute) and rewrites the capture. `pytest tests/benchmarks/test_mcp_independent_check_group_c.py`
runs the same comparison; a case with a confirmed finding names its issue in `known_gap` and runs as
a strict xfail on the failing channel. The direct channel of the worldenergydata tools is skipped
when that package does not import.

Screening result. Verify with a qualified engineer before use.
