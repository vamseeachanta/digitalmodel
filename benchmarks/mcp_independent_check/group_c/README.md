# Independent MCP check, group C

Geotechnical, corrosion, fatigue, wells and economics tools of the Deckhand MCP service, each
checked against values worked out without the tool.

**165 of 167 cases pass on 11 tools, with 0 unchecked.** All 143 live cases matched the capture
from 23 December 2026 (service revision `c6f946f9`). The ported functions passed 151 of 153 direct
checks. Both failures involve NumPy integers in the pinned economics package.
[Results by field](results.csv) contains 1,993 records.

| Tool | Cases | Live (mcp) | Ported function (direct) | Schema only | Assumed |
|---|---:|---:|---:|---:|---:|
| pile_axial_capacity_clay | 17 | 13 / 13 | 16 / 16 | 1 | 4 |
| mudmat_bearing_capacity | 16 | 14 / 14 | 15 / 15 | 1 | 8 |
| cathodic_protection_anode_design | 14 | 12 / 12 | 11 / 11 | 3 | 4 |
| corrosion_capacity | 19 | 17 / 17 | 17 / 17 | 2 | 1 |
| sn_fatigue_life | 16 | 14 / 14 | 14 / 14 | 0 | 4 |
| casing_kick_tolerance | 12 | 10 / 10 | 11 / 11 | 0 | 0 |
| cash_flow_value | 18 | 16 / 16 | 17 / 17 | 1 | 0 |
| cost_escalation_factor | 12 | 10 / 10 | 11 / 12 | 0 | 0 |
| cost_scope_crosscheck | 17 | 15 / 15 | 15 / 16 | 1 | 10 |
| decline_and_eur | 13 | 11 / 11 | 12 / 12 | 0 | 0 |
| wind_lcoe | 13 | 11 / 11 | 12 / 12 | 1 | 4 |
| **Total** | **167** | **143 / 143** | **151 / 153** | **10** | **35** |

"Schema only" counts refusals that only the tool's schema makes. The ported function has no such limit
and computes, so these cases carry no direct expectation. Each states its reason (`schema_only`) and is
reported as a `schema only` row. It is never counted as a direct pass. A required refusal on the direct
channel names its exception and a fragment of its message (`direct_expected`). A live refusal names a
fragment of its own reason (`refusal_match`); the "Input refused" prefix alone is not enough. The loader
refuses an empty or missing fragment. A normal return, another exception, or the right exception or
refusal for another reason (`wrong reason`), is a finding.

| Finding | Case (direct channel) | Expected | Computed | Issue |
|---|---|---|---|---|
| escalation port refuses NumPy integers | `cost_escalation_factor / unusual_numpy_integer_inputs_direct` | factor 1.0264674 | McpInputError | worldenergydata #2654 |
| scope-crosscheck port refuses NumPy integers | `cost_scope_crosscheck / unusual_numpy_integer_inputs_direct` | wells range 2 to 23 | ScopeInputError | worldenergydata #2654 |

Fixed on main since the first capture, now passing on the direct channel: the pile part of #5987
(NumPy integer wall, 7f27dbf64), #6250 (zero bore or thicker wall, 2a4a66105), #6251 (NaN rate,
8a8a29a81) and #5988 (NaN diameter, c9d24fa89).
Since commit 43a1ac1f6 (#6073) the ported mudmat function uses Brinch Hansen's k = arctan(D/B') for
D > B', while the live tool still holds k = 1. The case `limit_embedment_above_width_depth_factor_held`
therefore has a direct expectation of its own: dc 1.393117 and 1340.381 kN, against 1.4 and 1346.113 kN live.

Two source notes in the capture predate upstream corrections. The 36 km row uses a contractor's
classification for the 150 to 300 million USD band (4.17 to 8.33 million USD/km), corrected in
worldenergydata #2666. The 2015 lower bound uses only the 52 km export line. Including the
3.6 km condensate line gives 150 / 55.6 = 2.697842 instead of 150 / 52 = 2.884615.
The length note was corrected in worldenergydata #2676. The benchmark retains the captured basis
of 2.88 × 1.162587 = 3.3483 million USD/km in 2026 money.

`results.csv` was written with worldenergydata `c77dfeae4` importable and the versions in
`uv.lock`. Use these for replay. Pydantic 2.12.5 includes its minor version in the error link
for NaN resistivity. A different link changes the CSV text even when the refusal matches.
From worldenergydata #2675 the exception at −100% changed to `FinancialCalculationError`.
Without that package, the three economics tools' direct rows read `not run`. Those cases count as unchecked, never as passes, so the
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

## Independent arithmetic check

The recalculation covered 1,568 numeric rows. Cross-checks used OpenPile (`utils/misc.py`)
for clay shaft friction and unit tip resistance, geofound (`capacity_brinch_hansen_1970`) for
bearing factors and deep embedment, CRAN pipenostics (`dnvpf`) for pressure, py_fatigue
(`calc_pm`) for damage, NumPy Financial 1.0.0 for NPV and IRR, Python's inclusive quantiles
for deciles, CRAN aRpsDCA for rate laws and NREL SSC (`cmod_lcoefcr.cpp`) for fixed-charge LCOE.
At 2° the calculated Nγ is 0.0103013, which rounds to 0.01. The four-year IRR is −2.12448%,
which rounds to −2.1%.

For cash flows of −1, 2 and −1, the discounted sum is −(1 − x)² with x = 1/(1 + i).
The repeated root gives exactly one rate of 0%. Both channels check the first rate and
the absence of a second. The two- and three-root cases also check for extra rates.
For corrosion, `dnvpf` confirms the pressure equation but excludes d/t = 0.85.
The equality case checks the inclusive limit used by the captured service and the port.

Case status records the original sourcing. Independent confirmation of the licensed clauses,
pile plugging, the full mudmat correction set, anode geometry and constants, S-N tables,
kick example, original price-index releases, project articles and wind example inputs is
not established in this review. The arithmetic uses the stated inputs and historical capture.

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
a strict xfail only for its recorded exception and message. The offline CSV check compares
exact text, so library versions and last-bit floating-point differences can affect replay. The direct channel of the worldenergydata tools is skipped
only when that package itself is absent. Captured inputs must match the case inputs; floats are
compared to a relative 1e-12, because the platform's math library may differ in the last bit.

Screening result. Verify with a qualified engineer before use.
