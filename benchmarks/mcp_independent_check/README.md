# Independent MCP check

**10 of the original 11 tools fixed, 1 partly fixed, 0 unchanged.** Four new unit mistakes reversed failures without warning. A mixed-unit fatigue histogram changed 7.29 years to 6,754 years. Correct inputs also lost passing verdicts, including a stability check exactly at the stated 1% warning boundary.

[Faults, inputs and returned values](review.md) · [Results by field](results.csv) · [Selected responses](observations.json) · [Next release reference cases](expected.csv) · [Group C: geotechnical, corrosion, fatigue, wells and economics](group_c/README.md)

The 19 December 2026 run covered 253 cases on 34 tools, including all 170 previously captured cases, 10 prepared for previously unavailable tools and 73 new ones. The original check listed 32 tools. The service now also lists `thermal_growth` and `seabed_pressure`. Across both old and new probes, 27 tools had no findings and 7 had at least one. BSEE was previously inconclusive and passed the new checks.

Direct HTTP name resolution was unavailable in the shell. The connected AceEngineer MCP service supplied the responses. Every successful call identified revision `4d4ab0713d7f9dd9c31e5fde8977de3c8447acbf` (website PR #399). The capture keeps arguments, results excluding source metadata, warnings, refusals and the cost disclosure. No local server output substitutes for a live response.

## Reproduce

From the repository root, Python 3.11 or later needs only the standard library.

```sh
python3 -B benchmarks/mcp_independent_check/check.py
```

This command makes no network calls. It recomputes the field comparisons and the 15 pending reference cases, checks both CSV files and returns zero if they reproduce. Add `--strict` to fail on known findings too.

For a fresh run set `MCP_URL` to the public Streamable HTTP endpoint. The first command runs the full check. The second isolates the five revised interfaces for use when deployed.

```sh
python3 -B benchmarks/mcp_independent_check/check.py --live "$MCP_URL" > fresh.csv
python3 -B benchmarks/mcp_independent_check/check.py --live "$MCP_URL" --corrected > revised.csv
```

Live mode lists tools and issues one JSON-RPC POST per case, at most 150 requests per minute. A finding, missing tool, mixed revisions or unexpected tool in a full run gives a nonzero exit. The committed files stay unchanged. The full run recognises the new pressure type and pipe temperature inputs. When the S-lay safety factor appears, it checks geometry-only calls for an absent verdict and adds the 15 revised cases.

## Reading the results

[Reference calculations](cases.py) use the declared input units. The signed percentage is 100 × (returned − expected) / expected. A blank indicates a zero denominator or a nonnumeric comparison. Numerical checks use 1e−8 relative or 1e−10 absolute tolerance, with 0.005 kg allowed for rounded anode mass. Counts, volumes, verdicts, status and explicit nulls require exact matches. The original class D fatigue case retains both the rounded table intercept and the continuous knee.

The decision tests use exact equality, 2e−9 below, 0.5e−9 beyond and 2e−9 beyond the limit. The first three should be accepted under the service's 1e−9 relative rule. Domain checks should refuse the last point. An accepted input can still fail its engineering check.

A unit warning must identify the relevant input or relation. A warning and a withheld verdict are checked separately. A unit impact row compares a literal result with the intended physical quantity. The `slip_` cases ask whether a known mistake escapes detection, even when its magnitude looks ordinary. The `control_` cases ask whether a correct input keeps its verdict and avoids unit warnings. A general design caveat does not count as a unit warning.

## Five revised interfaces

[Independent calculations](corrections.py) and [expected values](expected.csv) use the proposed input and output names. These are prospective tests. All 15 matched an offline run against the proposed interface at website revision `0b9eb42`. No live finding is assigned to the pending changes. The following references identify the editions checked. No later edition is implied.

| Interface | Formula, reference and test assumptions | Expected result |
|---|---|---|
| `slay_strain` | Nominal strain D/(2R), MQ-852, 5 February 1988, Appendix 1, Bend Strain Determination. API RP 1111, fourth edition, December 2009, §§4.3.2.1–2, Eqs. (9)–(14), (17). Round seamless pipe, D/t = 25, no amplification, f₁ = 2, f_o = f_c = 0.7. Allowable strain = t/(2D) × (1 − Δp/(0.7 Pc))/2. | Overbend at zero head reaches 0.010 at R = 20 m. R = 19.9 m fails. Sagbend at 200 m water depth allows 0.00868760007. |
| `pipe_burst` | API RP 1111, fourth edition, December 2009, §4.3.1, Eqs. (1)–(3), (5). For D/t = 31, Pb = 0.90(S + U)/30. Use pipeline factor 0.90, weld and temperature factors 1, and the maximum test pressure. | Pb = 28.26 MPa. Test, design and incidental limits are 25.434, 20.3472 and 22.8906 MPa. At 24 MPa the test passes and incidental pressure fails. |
| `pipe_pressure_containment_dnv` | DNV-OS-F101, October 2013, §5 C200, C300 and D200, Eqs. (5.4)–(5.9), Tables 5-2 to 5-4 and 5-9, §3 Table 3-1. Low class, no head or deductions, non-governing mill test. Set system test pressure to Pb/(1.15 × 1.046) using operating strength factor 0.96. Divide by 1.03 and 1.10. | Pb = 40.002843 MPa and design limit = 29.351576 MPa. This case assumes a particular test pressure. The test itself permits strength factor 1.00. The current DNV-ST-F101 clause was not verified. |
| `propagating_buckle` | API RP 1111, fourth edition, December 2009, §4.3.2.3.2, Eq. (18). Pp = 24 S (t/D)^2.4. Compare external head at zero internal pressure with 0.80 Pp. | 3.880094878 MPa at 385.877515 m. The clause includes equality for considering arrestors. The strictly named `depth_exceeds_arrestor_limit` is false at equality. At 1.1 times this depth only the factored threshold is exceeded. |
| `corrosion_capacity` | DNV-RP-F101, October 2010, §2.6 Table 2-1 and Part B §8.2 step 1. Use fu = SMTS − reduction, Q² = 1 + 0.31 L²/(Dt), Pf = 2t fu/(D−t) × (1−d/t)/(1−d/(tQ)). | At 50 °C and 70,000 psi, Pf = 2,383.414 psi. At 100 °C with a supplied 4,000 psi reduction, Pf = 2,247.219 psi. The reduction is a synthetic input, with no implied material curve. Refusal without a reduction tests the proposed interface. |

Screening result. Verify with a qualified engineer before use.
