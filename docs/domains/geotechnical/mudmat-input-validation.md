# Mudmat calculator input validation

The mudmat calculator checks every supplied number with
`digitalmodel.common.validate` before bearing or sliding arithmetic starts.
Type and finiteness checks apply even to unused soil arguments. The soil
friction angle (`friction_angle_deg`) must be in [0, 90) degrees for drained
soil. For undrained soil, the calculator accepts any finite value for this
argument or `None` and uses zero degrees in the calculation.

Python and NumPy real scalars and zero-dimensional numeric arrays are
converted to `float`. The calculator rejects NaN, infinities, Booleans
(including NumPy Booleans and zero-dimensional Boolean arrays), arrays with
one or more dimensions, masked values, time and date values, complex numbers
and text in numeric arguments. Only the three optional soil arguments listed
below may be `None`. Invalid inputs raise `ValueError`.

`condition` must be text matching `undrained` or `drained` after trimming
whitespace and ignoring case. `eccentricity_axis` must be `B` or `L`.
Neither accepts `None`.

A `Decimal` or `Fraction` is a real scalar to `digitalmodel.common.validate` and is
used as a float (#8204).

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-20 | Document the existing finite-input contract and add an executable geometry example to explain rejection before calculation. |
| 2 | 2026-10-20 | Validate horizontal load and safety factor before summary output, collect the examples in normal tests, and identify the example values as synthetic. |
| 3 | 2026-10-20 | Fail sliding screening when positive load has no positive resistance, check hand-derived capacities, and explain configuration coercion limits. |
| 4 | 2026-12-10 | Add the `horizontal_load_kn` calculator argument, which lowers the bearing capacity through the load-inclination factors. |
| 5 | 2026-12-23 | #5990: refuse negative strength, an interface angle outside [0, 90) deg, a drained soil angle of 90 deg or more, and any non-finite factor or capacity from overflow. |
| 6 | 2026-12-24 | #5990: check every numeric argument with the shared `digitalmodel.common.validate.finite`, so NumPy Booleans, `np.timedelta64`, `np.datetime64`, complex values and text are refused with `ValueError`; list `moment_other_axis_knm` (main's two-way eccentricity). |
| 7 | 2026-12-26 | #5990 review. Reject missing required numbers and Boolean configuration values, check both moments and retain precision near zero friction. |
| 8 | 2026-12-26 | #7896: check each numeric argument's domain with `validate.positive`, `validate.non_negative` or `validate.finite`, naming the argument; refuse a non-text `eccentricity_axis` (main already refuses 0-d Boolean and 1-element arrays since revision 6); treat B = L within rounding as square; re-record the atlas. |
| 9 | 2026-12-26 | Merge revisions 5 to 7 with revision 8: type refusals keep the `ValueError` of revision 6, and every non-finite factor or capacity is refused as in revision 5, so no inf or nan result remains below 90 deg. |
| 10 | 2026-12-31 | Combined geotechnical PR: keep revision 8's checks (#7896) for the domain #8204 also proposed; add `unsupported_area_fraction` in [0, 1) through `validate.in_range` (#6494); drained dc = 1 + 0.4 k (#6300, source assumed). |

## Input contract

`bearing_capacity_factors(phi_deg)` accepts a finite `phi_deg` in [0, 90) deg
(`validate.non_negative`, then a check below 90 deg from #5990). `mudmat_bearing_capacity(...)` checks its
12 numeric arguments with these `digitalmodel.common.validate` domains:

- positive (`validate.positive`): `width_b_m`, `length_l_m`,
  `vertical_load_kn`;
- zero or positive (`validate.non_negative`): `embedment_depth_m`,
  `submerged_unit_weight_kn_m3`, `horizontal_load_kn`;
- finite (`validate.finite`), then a sign or range check (#5990):
  `undrained_shear_strength_kpa` and `effective_cohesion_kpa` zero or positive,
  `interface_friction_angle_deg` in [0, 90) deg, and `friction_angle_deg` in
  [0, 90) deg through `bearing_capacity_factors` in the drained condition;
- finite only (`validate.finite`): `moment_knm`, `moment_other_axis_knm`.

Width must be at most the length. The calculator accepts a slightly larger
width when `math.isclose(width_b_m, length_l_m, rel_tol=1e-9)` holds.
For example, `3 * 0.1` m by `0.3` m passes the square check. The calculation
uses the supplied dimensions without rounding them.

A negative drained `friction_angle_deg` is refused by
`bearing_capacity_factors`, so the message names `phi_deg`. `moment_knm`,
`moment_other_axis_knm` and `effective_cohesion_kpa` default to 0; passing
`None` for them raises a `ValueError` that names the argument (since
revision 7).

The three optional arguments `undrained_shear_strength_kpa`, `friction_angle_deg`,
and `interface_friction_angle_deg` may be `None` where the selected condition
permits it. Undrained calculation requires shear strength; drained calculation
requires friction angle. A missing interface angle defaults to the soil friction
angle in the drained sliding calculation. With a positive horizontal load,
the drained calculation rejects zero friction angle and zero effective
cohesion together.

Python's [3.11 `math.isfinite` reference](https://docs.python.org/3.11/library/math.html#math.isfinite)
defines NaN and both infinities as non-finite, and zero as finite. Each value must
also be a Python or NumPy real scalar (a zero-dimensional numeric array is
accepted), as `digitalmodel.common.validate.finite` checks; Boolean rejection is
part of that check. The existing physical range checks still
apply after this validation. The range limits added by #5990 (negative strength,
interface angle, drained soil angle below 90 degrees) and the overflow refusal are
described below. The submerged unit weight must remain nonnegative.

## Worked example

The synthetic inputs below reproduce the geometry in issue #2105 and the soil
inputs in issue #2330. These are synthetic values for this example; not site data
or calibrated parameters. The method is the existing effective-area construction in
`src/digitalmodel/geotechnical/mudmat.py`: equilibrium gives eccentricity
`e = abs(M)/V`; removing two eccentricity strips from the selected dimension
gives `B_eff = B - 2e` or `L_eff = L - 2e`. These dimension reductions and the
area product are given in [FHWA NHI-06-089, *Soils and Foundations, Volume II*
(December 2006)](https://www.fhwa.dot.gov/engineering/geotech/pubs/nhi06089.pdf),
Section 8.4.3.1, page 8-25, Equations 8-7 through 8-9; the same passage defines
eccentricity as moment divided by vertical load. The coefficient two is geometric,
not an empirical soil coefficient. This citation supports the effective-area
construction only. No bearing-capacity equation is changed or independently
qualified by this example.

For width 3.0 m, length 4.0 m, vertical load 800.0 kN and moment 400.0 kNm,
the hand calculation is `e = 400.0/800.0 = 0.5 m`. Width eccentricity gives
`B_eff = 3.0 - 2*0.5 = 2.0 m` and `A_eff = 2.0*4.0 = 8.0 m2`.
Length eccentricity gives `L_eff = 4.0 - 2*0.5 = 3.0 m` and
`A_eff = 3.0*3.0 = 9.0 m2`. These are geometry results, not design acceptance
limits. The following examples are exercised as doctests.

```pycon
>>> from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
>>> inputs = dict(width_b_m=3.0, length_l_m=4.0, embedment_depth_m=0.0,
...               condition="undrained", submerged_unit_weight_kn_m3=8.0,
...               vertical_load_kn=800.0, moment_knm=400.0,
...               undrained_shear_strength_kpa=25.0)
>>> result = mudmat_bearing_capacity(**inputs)
>>> (result.effective_width_m, result.effective_length_m, result.effective_area_m2)
(2.0, 4.0, 8.0)
>>> result = mudmat_bearing_capacity(**inputs, eccentricity_axis="L")
>>> (result.effective_width_m, result.effective_length_m, result.effective_area_m2)
(3.0, 3.0, 9.0)

```

A NaN moment has no usable eccentricity. Replace the moment with NaN to obtain
the named input error instead of an area or capacity result:

```pycon
>>> mudmat_bearing_capacity(**(inputs | {"moment_knm": float("nan")}))
Traceback (most recent call last):
    ...
ValueError: moment_knm must be a finite number

```

Configuration-based calls through `MudmatBearingCapacityWorkflow` also reject
numeric strings representing NaN or infinities for the calculator arguments
listed above before writing a summary. Their error names use the calculator's
argument names. The workflow additionally requires a finite, nonnegative
`loads.horizontal_kN` and a finite, positive `design.factor_of_safety`, including
when supplied as numeric strings. Errors name `horizontal_kN` or
`factor_of_safety` and leave the configuration unchanged without writing a
summary. Omitted values retain the defaults of zero horizontal load and a safety
factor of 2.0. Invalid values must be corrected from an input source; they are
not replaced with zero or interpreted as missing values.

The workflow accepts numeric strings. Boolean values, malformed text and
explicit nulls in required numeric fields raise a named `ValueError`.
Omit optional keys to use their defaults. The three optional soil fields
retain their existing `None` handling. Both `loads.moment_kNm` and
`loads.moment_other_axis_kNm` default to zero. Each effective dimension and
their product must remain finite and positive.

The positive safety-factor check accepts values below 1.0; it is an input
constraint, not a design recommendation. The representative screening test
uses a factor of 2.0, a vertical load of 100.0 kN, no moment, and a horizontal
load of 10.0 kN. The hand-derived area is 12.0 m2; undrained sliding resistance
is `25*12 = 300.0 kN`, and drained resistance is `100*tan(30 degrees)`, or
57.7 kN. The corresponding sliding utilizations are `1/15` and `sqrt(3)/5`. A separate
regression retains acceptance of a factor of 0.5 without endorsing its use. A
horizontal load above the sliding resistance fails the screen for any factor,
because no bearing capacity is left once the base slides.

For a positive horizontal load, zero or negative sliding resistance now gives
infinite sliding utilization and a `fail` screening status. Zero horizontal
load gives zero sliding utilization, including when resistance is nonpositive;
bearing screening still applies. This prevents a missing sliding resistance
from being reported as a sliding pass.

Since #5990 the calculator refuses, with `ValueError`, a negative
`undrained_shear_strength_kpa` or `effective_cohesion_kpa`, an
`interface_friction_angle_deg` outside [0, 90) degrees, and a
`friction_angle_deg` of 90 degrees or more in drained mode. Zero strength and
a zero interface angle remain accepted. In undrained mode the calculator uses
phi = 0 and ignores any supplied `friction_angle_deg`, so that angle is not
range-checked there. These limits define the calculation domain. They do
not establish design limits.

Near zero, with t = tan(phi), the calculator uses
`Nq - 1 = expm1(pi t + 2 asinh(t))` to avoid subtracting nearly equal
numbers. Nc tends to 2 + pi. The depth and inclination corrections cancel
the common t before division. A positive angle that rounds to zero radians
raises `ValueError`.

Close to 90 degrees the drained result overflows binary64 (maximum
1.79769e308) before the angle reaches 90 degrees. A float product returns
infinity without raising, which would report unlimited capacity and a `pass`.
The calculator therefore refuses with `ValueError` any non-finite bearing
factor, `q_ult_kpa`, vertical capacity or sliding capacity, and the config
workflow refuses a non-finite allowable capacity before it writes a summary.
For the 4 m x 4 m drained fixture (gamma' = 9 kN/m3, no embedment):

| phi (deg) | Overflowing quantity |
| --- | --- |
| 89.9 | exp(pi tan phi): exponent 1799.998 > ln(max float) = 709.783 |
| 89.745 | Nq = 3.62065e306 x 201940.516 |
| 89.74 | Ngamma about 2.958e308 (Nq = 8.94754e305 is finite) |
| 89.738 | vertical capacity = q_ult (1.582e307 kPa) x A' (16 m2) |

Overflow points for the 4 m x 4 m drained fixture.

## Scope and remaining audit

The tests cover both drainage conditions, both moment axes, invalid scalars,
optional soil inputs and workflow screening limits. Normal pytest collection
runs the worked geometry example through `doctest.testfile`.
Revision 8 adds the named domain checks and the square-within-rounding test.

Other geotechnical calculators require a separate audit. Reading the current
source gives the following inventory; it does not establish exhaustive input
validation or change any of these modules.

| Module | Observation | Follow-up |
| --- | --- | --- |
| `pile_capacity.py` | Capacity wrappers perform geometry arithmetic and call stress and strength helpers without a shared finite-input guard. | Audit public scalar entry points. |
| `piles.py` | Range warnings use chained comparisons; axial-capacity dimensions use positivity comparisons. | Audit warnings, scalars and layer fields. |
| `anchors.py` | Weight, dimensions and strength use positivity comparisons. | Audit every numeric argument. |
| `scour.py` | Sediment-motion helpers check finiteness; pipeline, monopile and rock inputs include comparison-only guards. | Audit the remaining entry points. |
| `liquefaction.py` | Acceleration, magnitude, stress and required safety factor include positivity comparisons. | Audit scalar and layer inputs. |

Finite input alone does not guarantee finite output: extreme finite values may
overflow. Since #5990 this calculator refuses such an overflow (see above) rather
than report it. Wider physical validity limits, such as a realistic upper soil
angle, and validation in other calculators remain outside this change.
Revision 8 changes the calculator source, so the mudmat atlas is re-recorded
under a new fingerprint; the undrained atlas retains its grid values.
