# Compliance input completeness and heave response

The compliance report exposes missing evidence as `NOT_EVALUATED` and keeps
`overall_pass` false. The heave oscillator raises at undamped resonance.
These examples exercise input handling and a linear oscillator, not a design
approval or a class-rule assessment.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-21 | Record missing-data behavior and oscillator answers for #2597. |
| 2 | 2026-10-21 | Align direct and aggregate validation, require curve coverage and identify the limited stability scope. |
| 3 | 2026-12-18 | Add the IS Code 2008 Part A 2.3 weather criterion row for #4926. |
| 4 | 2026-12-19 | Apply the downflooding limit and check levers at or above 30 degrees for #199. |
| 5 | 2026-12-19 | Require the downflooding angle, or the reason it does not limit, for a Part A 2.2 pass (#2597). |

## Input contract

`run_compliance_checks` returns every intended check. Each row carries `pass`
and `status`; missing-data rows carry a `reason`. A missing field, `None`,
nonfinite scalar, nonpositive principal dimension, empty curve, mismatched
curve lengths or nonincreasing angles prevents evaluation of the affected row.
Curve inputs are lists or tuples of finite numbers. Zero trim and zero
freeboard are valid supplied values. No GM, propeller diameter or actual
section modulus is inferred from absent data. Direct `check_*` calls apply the
same validation and return `status` on evaluated and unevaluated rows. Finite
real scalars, including NumPy real scalars, are supported; booleans are rejected.
The block coefficient requires `0 < cb <= 1`; displacement is positive and
the supplied section modulus is nonnegative. Caller-supplied ratio bounds are
finite, positive and ordered.

For [IS Code 2008 Part A §2.2](https://wwwcdn.imo.org/localresources/en/KnowledgeCentre/IndexofIMOResolutions/MSCResolutions/MSC.267%2885%29.pdf#page=12),
GZ angles start at zero and cover 30 degrees and the lesser of 40 degrees
and the downflooding angle. A truncated interval returns `NOT_EVALUATED`
without criterion results. The direct call `check_imo_intact` takes
`downflooding_angle_deg`, or `downflooding_not_limiting` with the reason no
opening limits the curve. Without either, a curve that meets the criteria is
`NOT_EVALUATED` and a curve that fails one stays `FAIL`. The aggregate uses the
angle from `imo_weather`, which the weather screen also requires.

Example: GZ of 0, 0.36 and 0.40 m at 0, 30 and 40 degrees with GM 0.6 m. The
area from 30 to 40 degrees is 0.38 × 10° = 0.0663 m·rad, above the 0.030 m·rad
minimum. An opening that floods at 32 degrees leaves 0.364 × 2° = 0.0127 m·rad,
which fails. Before revision 5 the call without the angle returned `PASS`.

The screen interpolates GZ linearly at the integration limits. For §2.2.2
it reports GZ at 30 degrees when that value reaches 0.20 m. Otherwise it
reports the largest available lever from 30 degrees through downflooding
or the end of the table. The criterion label gives the angle used.
Downflooding at or below 30 degrees leaves zero area for the final
interval, below the §2.2.1 minimum of 0.030 m·rad.

| Check | Required input keys |
| --- | --- |
| Intact stability, Part A 2.2 | `angles_deg`, `gz_m`, `gm_m`, `imo_weather.downflooding_angle_deg` |
| Weather criterion, Part A 2.3 | `angles_deg`, `gz_m`, `gm_m`, `lwl_m`, `beam_m`, `draft_m`, `displacement_tonnes`, `cb`, `imo_weather` |
| Freeboard | `freeboard_m`, `lwl_m` |
| Beam/draft | `beam_m`, `draft_m` |
| Length/beam | `lwl_m`, `beam_m` |
| Draft/depth | `draft_m`, `depth_m` |
| Displacement/length | `displacement_tonnes`, `lwl_m` |
| Hull girder section modulus | `lwl_m`, `beam_m`, `draft_m`, `cb`, `actual_z_cm3` |
| Propeller immersion | `draft_m`, `prop_diameter_m` |
| Trim | `trim_m`, `lwl_m` |

Aggregate status is `FAIL` if an evaluated row fails; otherwise it is
`NOT_EVALUATED` if any intended row lacks usable data, and `PASS` only if all
rows pass. `failed` counts evaluated failures; `not_evaluated` counts missing
or invalid rows. Their sum with `passed` equals `total`. Consumers that used
`not row['pass']` to count failures can now distinguish unknown evidence.
An empty input produces only unevaluated rows.

The stability rows and aggregate name identify the Part A 2.2 and 2.3 scope.
`imo_weather` is a mapping with `windage_area_m2` (A), `windage_lever_m` (Z),
`kg_m`, `deck_edge_immersion_deg`, `downflooding_angle_deg`, `bilge`
(`"round"` or `"sharp"`) and, for a round bilge, `bilge_keel_area_m2` (0 when
there are no bilge or bar keels). `roll_period_s` is optional; without it the
Part A 2.3.4 estimate `T = 2CB/sqrt(GM)` is used. `wind_pressure_pa` defaults to
504 N/m2; another value requires `wind_pressure_basis`. A missing mapping, an
unknown key or any missing value leaves the row `NOT_EVALUATED`. The weather
row returns its levers, table factors, angles and areas a and b under `values`,
and the phi0 and b >= a rows under `checks`
(`naval_architecture/imo_weather_criterion.py`). A passing aggregate denotes
these preliminary screens only; it does not establish full intact-stability
compliance (Part B and ship-type criteria are not screened).

## Worked example: partial compliance input

The dimensions below are synthetic arithmetic inputs. Draft/depth is a
geometrical ratio: 7.0 m / 10.0 m = 0.7. This one row can be computed; the
remaining input sets are incomplete, so the aggregate cannot pass.
The legacy draft/depth bound remains an unqualified screening assumption.

```pycon
>>> from digitalmodel.naval_architecture.compliance import run_compliance_checks
>>> report = run_compliance_checks({'draft_m': 7.0, 'depth_m': 10.0})
>>> row = next(c for c in report['checks'] if c['name'] == 'Draft/depth ratio')
>>> row['value']
0.7
>>> (report['status'], report['overall_pass'])
('NOT_EVALUATED', False)
>>> (report['total'], report['passed'], report['failed'], report['not_evaluated'])
(10, 1, 0, 9)
>>> run_compliance_checks({})['status']
'NOT_EVALUATED'

```

## Worked example: heave oscillator

Source: Mechanics Map, 2021 online edition, section 15.5, magnification-factor
equation and resonance discussion ([public text](https://eng.libretexts.org/@go/page/55503)).
For frequency ratio r = omega / omega_n and damping ratio zeta,
H = 1 / sqrt((1 - r²)² + (2 zeta r)²). This is the normalized single-degree
oscillator magnitude; it omits hull geometry, radiation and wave excitation.

Synthetic omega = omega_n = 1.0 rad/s gives r = 1.0. Declared zeta = 0.05
is an illustrative input, not a recommended damping coefficient. Hand
substitution gives H = 1 / (2 × 0.05) = 10.0. With zeta = 0.0 the denominator
vanishes and no finite steady-state magnitude exists. Near resonance the
finite magnitude is preserved without a cap. The independent hand cases and
floating-point tolerances are written in `test_heave_rao_resonance.py`.

```pycon
>>> from digitalmodel.naval_architecture.seakeeping import simple_heave_rao
>>> simple_heave_rao(1.0, 1.0, damping_ratio=0.05)
10.0
>>> simple_heave_rao(1.0, 1.0, damping_ratio=0.0)
Traceback (most recent call last):
    ...
ValueError: Heave RAO is unbounded at undamped resonance

```

## Limits and way forward

The pre-existing freeboard, proportion, displacement/length, section-modulus,
propeller and trim screens retain approximate coefficients and bounds whose
edition and clause have not been qualified here. No new engineering limit is
introduced. A `PASS` denotes the implemented preliminary screen only. Supply
missing measurements, adopt the applicable published rule basis and obtain
an approved stability and structural assessment before drawing a compliance
conclusion. The section-modulus screen applies
`SM = C1 L^2 B (Cb + 0.7)` cm³, with `C1` the IACS UR S11 wave coefficient
and `C2 = 0.01` cm²·m converted at 100 cm³ per cm²·m; it is not evaluated
outside 90-500 m and assumes mild steel (#6241). Whether a 0.9 factor on `C1`
applies under IACS UR S7 is not established; the UR S7 text was not
retrieved. The displacement/length ratio is formed in long tons and feet; the
30-600 band has no established source. Per-clause stability citations remain
unqualified. GZ coverage is checked
over the implemented integration interval; downflooding applicability and the
weather criterion still require a separate assessment.
