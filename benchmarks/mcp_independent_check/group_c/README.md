# Independent MCP check, group C

Geotechnical, corrosion, fatigue, wells and economics tools of the Deckhand MCP service, each
checked against values worked out without the tool.

**160 of 167 cases pass on the 11 tools, with 0 left unchecked. The live service matched all 143 of its
cases. The 7 findings are all in the ported Python functions (direct channel): 146 of 153 checked direct
cases pass. They fail on NaN, NumPy integer and impossible-geometry inputs that the live tool's schema
already stops.** Live capture at service revision `c6f946f9`, 23 December 2026. Details in [results.csv](results.csv).

| Tool | Cases | Live (mcp) | Ported function (direct) | Schema only | Assumed |
|---|---:|---:|---:|---:|---:|
| pile_axial_capacity_clay | 17 | 13 / 13 | 14 / 16 | 1 | 4 |
| mudmat_bearing_capacity | 16 | 14 / 14 | 15 / 15 | 1 | 8 |
| cathodic_protection_anode_design | 14 | 12 / 12 | 11 / 11 | 3 | 4 |
| corrosion_capacity | 19 | 17 / 17 | 15 / 17 | 2 | 1 |
| sn_fatigue_life | 16 | 14 / 14 | 14 / 14 | 0 | 4 |
| casing_kick_tolerance | 12 | 10 / 10 | 11 / 11 | 0 | 0 |
| cash_flow_value | 18 | 16 / 16 | 17 / 17 | 1 | 0 |
| cost_escalation_factor | 12 | 10 / 10 | 11 / 12 | 0 | 0 |
| cost_scope_crosscheck | 17 | 15 / 15 | 15 / 16 | 1 | 10 |
| decline_and_eur | 13 | 11 / 11 | 11 / 12 | 0 | 0 |
| wind_lcoe | 13 | 11 / 11 | 12 / 12 | 1 | 4 |
| **Total** | **167** | **143 / 143** | **146 / 153** | **10** | **35** |

"Schema only" counts refusals that only the tool's schema makes. The ported function has no such limit
and computes, so these cases carry no direct expectation. Each states its reason (`schema_only`) and is
reported as a `schema only` row. It is never counted as a direct pass. A required refusal on the direct
channel names its exception and a fragment of its message (`direct_expected`). A live refusal names a
fragment of its own reason (`refusal_match`); the "Input refused" prefix alone is not enough. The loader
refuses an empty or missing fragment. A normal return, another exception, or the right exception or
refusal for another reason (`wrong reason`), is a finding.

| Finding | Case (direct channel) | Expected | Computed | Issue |
|---|---|---|---|---|
| `alpha_method_capacity` does not check D | `pile_axial_capacity_clay / unusual_nan_diameter_direct` | ValueError | NaN kN | digitalmodel #5988 |
| `piles._finite` refuses NumPy integers | `pile_axial_capacity_clay / unusual_numpy_integer_wall_direct` | 19,387.775 kN | ValueError | digitalmodel #5987 |
| F101 geometry check is `t >= D`, not `2t >= D` (zero bore) | `corrosion_capacity / unusual_diameter_equal_twice_wall_refused` | ValueError | 125,449.610 psi | digitalmodel #6250 |
| F101 geometry check is `t >= D`, not `2t >= D` | `corrosion_capacity / unusual_wall_above_half_diameter_refused` | ValueError | 193,407.217 psi | digitalmodel #6250 |
| NaN rate dropped by the `rate > 0` filter | `decline_and_eur / unusual_nan_rate_direct` | ValueError | fit from the other 23 months | digitalmodel #6251 |
| escalation port refuses NumPy integers | `cost_escalation_factor / unusual_numpy_integer_inputs_direct` | factor 1.0264674 | McpInputError | worldenergydata #2654 |
| scope-crosscheck port refuses NumPy integers | `cost_scope_crosscheck / unusual_numpy_integer_inputs_direct` | wells range 2 to 23 | ScopeInputError | worldenergydata #2654 |

Source finding, not a failed case: the service's register row `inst-zinia2-subsea7-2018` attributes its
USD 150-300 million range (4.17 to 8.33 USD MM/km over 36 km) to the NS Energy article. That article gives
the 36 km length but no range. The band is Subsea7's own contract-size classification, footnote 1 of its
release. The captured reply is kept as received. The correction is filed upstream as worldenergydata #2656,
to be applied before the next recapture.

Source finding, not a failed case: the register row `inst-culzean-subsea7-2015` sets the lowest SURF bound,
2.88 USD MM/km (150 / 52 = 2.884615, rounded; x F(2015) 1.162588 = 3.3483 in 2026 money). Its note says the
condensate line length is not stated. The cited article gives 52 km of gas export line and a 3.6 km condensate
pipe-in-pipe. Counting both gives 150 / 55.6 = 2.697842. Export-only can be defended, but only as a stated
choice. The captured reply is kept as received, and the cases follow the register as held. The correction is
filed upstream as worldenergydata #2658, to be applied before the next recapture.

`results.csv` was written with worldenergydata `c77dfeae4` importable. Without that package, the three
economics tools' direct rows read `not run`. Those cases count as unchecked, never as passes, so the
replay reports a difference and `--strict` fails. A missing digitalmodel, or a missing part of
worldenergydata, is a finding, not a skip.

The capture passes through the repository's identifier gate redactor (`scripts/legal/check_identifiers.py`)
before it is stored, so company names on the deny list read `[redacted]`. The redacted fields are
source titles, URLs and record ids, which no case compares.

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
python benchmarks/mcp_independent_check/group_c/check_c.py --strict   # also fails on findings and unchecked cases
python benchmarks/mcp_independent_check/group_c/check_c.py --live "$MCP_URL" --write
```

The replay makes no network call. `--live` posts one JSON-RPC request per case (at most 150 a
minute) and rewrites the capture. `pytest tests/benchmarks/test_mcp_independent_check_group_c.py`
runs the same comparison; a case with a confirmed finding names its issue in `known_gap` and runs as
a strict xfail on the failing channel. The direct channel of the worldenergydata tools is skipped
only when that package itself is absent. Captured inputs must match the case inputs; floats are
compared to a relative 1e-12, because the platform's math library may differ in the last bit.

Screening result. Verify with a qualified engineer before use.
