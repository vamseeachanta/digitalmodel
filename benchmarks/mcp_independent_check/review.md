**10 of 11 fixed, 1 partly fixed, 0 unchanged.** Four new unit mistakes turned a failure into an unqualified pass. Correct inputs triggered unit warnings on four tools. The stability warning at exactly 1% contradicts the stated inclusive limit.

## New findings, highest consequence first

| Tool and controlled change | Correct entry and live response | Mistaken entry and live response |
|---|---|---|
| `sn_fatigue_life` class D in air, 25.000 mm plate, annual histogram, 18 years, allowable damage 0.5 | 100 MPa × 100,000 cycles plus 60 MPa × 500. Damage 1.2352114, life 7.2862 years, FAIL | 0.1 GPa entered as 0.1 MPa in the first bin. Damage 0.00133259, life 6,753.77 years, PASS |
| `stability_weight` lift 87 N/m, weight 558.34 N/m, μ = 0.4, γ = 1.3 | Horizontal load 2,000 N/m. Required 6,613.1 N/m, unstable | 2 kN/m entered as 2 N/m. Required 119.6 N/m, stable |
| `pipe_combined_loading` D = 0.456 m, t = 0.019 m, strengths 415 and 527 MPa, pressures 21 and 3 MPa, operational | Tension 10,000 kN. Utilisation 1.1610034, FAIL | 10 MN entered as 10 kN. Utilisation 0.5425818, PASS |
| `weather_window` Hs = [0.6, 1.2, 1.7, 2.2, 1.3, 2.1, 1.7, 0.8] m, limit 1.7 m, two-hour steps, four hours required | Target 80%. Workability 62.5%, FAIL | Fraction 0.8 entered as 0.8%. Workability 62.5%, PASS |

All four mistaken entries returned empty warning lists. The fatigue range applies only to the largest occupied bin. A lone 0.1 MPa bin got CHECK_UNITS. Adding 500 cycles at 60 MPa removed that protection. The two force slips fall inside the published ranges. The workability target has no unit check. These are risks under known input mistakes. The literal calculations agree with the inputs. Explicit unit selection or a conversion preview would address ambiguity without expanding blanket warnings.

## Correct entries that raised unit warnings

| Tool and input | Expected | Live response |
|---|---|---|
| `stability_weight` H = L = 4 N/m, weight 1,820 N/m, μ = 0.4, γ = 1.3 | 1.3 × (4/0.4 + 4) / 1820 = 0.01, stable at the inclusive 1% minimum | 0.009999999999999998, warning and `is_stable=null`. Weight 1820.0000009100002 also lost the verdict inside tolerance. Weight 1819.9999963599998 returned true. |
| `pipe_collapse` 5 m nearshore depth, D = 0.456 m, t = 0.019 m, seamless, yield 415 MPa, E = 207000 MPa, ν = 0.3 | 0.05027625 MPa against 16.688299 MPa, PASS | Utilisation 0.003012665, depth warning, CHECK_UNITS |
| `weather_window` same Hs series and limit as above, 0.5 h samples, one 0.5 h operation, no target | Three usable runs, 75% workability, true and PASS | 75%, duration warning, null and CHECK_UNITS |
| `pipe_wall_thickness` NPS 1½, OD 48.300 mm, 13.6 MPa, yield 415 MPa, allowance 1.700 mm | Standard diameter per ASME B36.10M-2018 Table 2-1. Governing wall 3.118 mm | 3.118 mm with an inches warning |

The first case is a rounding defect. The unit check uses a strict comparison below 0.01. It should use the same relative tolerance as the engineering verdict. The other three follow the published cutoffs of 10 m, 1 h and 60 mm but flag correct units in these scenarios. All 34 original ordinary cases were free of unit warnings. Both 1 and 10,000 kN at 30° passed the sling range check without warning.

## Original findings on PR #399

Each row identifies the original failing case. The 13 rows cover 11 tools. The [results](results.csv) include complete arguments and unrounded returned fields. The [capture](observations.json) includes the warnings.

| Tool and original inputs | Status | Live response |
|---|---|---|
| `cost_escalation_factor` 43,672,500 cents in the USD field, 2014 to 2017 | Partly fixed | The assumption now repeats 43,672,500 whole dollars and mentions cents. No unit warning. USD 37,347,250.53 against USD 373,472.51 for the intended USD 436,725. |
| `stability_weight` H = 0.137 instead of 137 N/m, lift 87, weight 558.34 N/m, μ = 0.4, γ = 1.3 | Fixed | Horizontal unit warning, required 113.54525 N/m, `is_stable=null`. Correct entry required 558.35 N/m and failed. |
| `stability_weight` H = 137, lift 87, weight 0.682 instead of 682 N/m, μ = 0.4, γ = 1.3 | Fixed | Weight warning, lateral utilisation 818.695015, false retained |
| `sling_tension` 137000 N entered as kN, angle 32° | Fixed | Load unit warning, 80773.720630 kN per leg |
| `wave_number` 9300 ms entered as seconds, depth 23.7 m | Fixed | Period unit warning, wavelength 141780.785951 m |
| `pipe_burst` D = 0.403 m, t = 0.013 m, yield 415 MPa, tensile 527 MPa, factor 0.72, net 20.3472 MPa | Fixed | Allowable 20.347199999999997 MPa, PASS |
| `pipe_combined_loading` same dimensions and strengths, 28.434 MPa inside, 3 MPa outside, 0 kN, operational | Fixed | Ratio 0.9000000000000001, PASS |
| `stability_weight` H = 82, lift 87, weight 379.6 N/m, μ = 0.4, γ = 1.3 | Fixed | Required 379.6000000000001 N/m, true |
| `slay_strain` D = 0.234 m, radii 23.4 and 79 m | Fixed | Overbend strain 0.005000000000000001, PASS |
| `berthing_energy` 10000 t, 0.1 m/s, coefficients 1.5, 0.7 and 1, rating 52.5 kJ | Fixed | 52.50000000000001 kJ, `adequate=true` |
| `towline_load` 33.2 tf, other area, line 99.6 tf | Fixed | Required 99.60000000000001 tf, true |
| `pipe_bending_external_pressure` D = 0.224 m, t = 0.00448 m, yield 415 MPa, pressures 6.8 and 0 MPa, strain 0.24%, ovality 0.3%, ERW, in place | Fixed | D/t = 50 accepted, utilisation 3.405230558, FAIL |
| `corrosion_capacity` D = 22 in, wall 0.204 in, depth 0.1734 in, length 7.300 in, tensile 70400 psi | Fixed | d/t = 0.8500000000000001 accepted, 325.588404424 psi |

The six verdicts at equality returned utilisation 1.0000000000000002. All six passed at 0.5e−9 relative overload and failed at 2e−9. Both domain limits refused 2e−9 beyond. The same checks passed for collapse, normal-class containment, fatigue, weather duration and bending strain. The original verdicts assess rounding only. The five separate method changes have [prospective cases](expected.csv).

Out-of-range probes on yield strength, stress, Hs limit, fender energy, towline strength and fabrication tolerance produced specific warnings. Text passes became CHECK_UNITS and passing booleans became null. At 60 MPa entered yield and 60 MPa internal pressure the combined check retained FAIL with utilisation 2.82607.

## BSEE result, previously inconclusive

Volumes below are oil in bbl, gas in Mcf and water in bbl. Annual status, annual volumes and totals matched.

| Query | Annual response | Total |
|---|---|---|
| Field WR627, 2015 | `zero_reported`, 33 records | 0, 0, 0 |
| Lease G20361, 2019 | `no_record` | null, null, null |
| Lease G20361, 2018–19 | `zero_reported` then `no_record` | 0, 0, 0 |
| Field WR627, 2015–16 | `zero_reported` then `volumes_reported` | 3665204, 364348, 18829 |
| Lease G25251, 2016–17 | `no_record` then `volumes_reported` | 586945, 66749, 4185 |
| Field WR627, 2018–19 | Two `volumes_reported` years | 18737513, 2006961, 9564 |

The independent October 2026 OGOR-A field extract gives [monthly totals](wr627.csv) for 2015 and 2018–19. Grouping the same field extract by lease gives 12 G20361 records in 2018 and four G25251 records in 2017. The field extract alone cannot establish absence across other fields. Both bundled annual tables were also checked for those lease years. No independent full-archive recount was available. The service cites production files from 25 November and zero records from 19 December 2026.

The checks cover selected responses and unit handling. Screening result. Verify with a qualified engineer before use.
