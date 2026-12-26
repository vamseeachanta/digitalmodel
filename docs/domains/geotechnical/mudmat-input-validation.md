# Mudmat calculator input validation

The mudmat calculator passes every numeric argument through
`digitalmodel.common.validate` before bearing or sliding arithmetic starts. NaN,
positive infinity, negative infinity and out-of-domain values raise a
`ValueError`; Booleans (including `np.bool_` and 0-d Boolean arrays), arrays
with one or more elements, masked values, `timedelta64`, `datetime64`, complex
values, text, and `None` for `condition` or for any numeric argument other than
`undrained_shear_strength_kpa`, `friction_angle_deg` and
`interface_friction_angle_deg` raise a `TypeError`. Both name
the argument. NumPy integer and float scalars and 0-d numeric arrays are
accepted and converted to `float`. `condition` must be `'undrained'` or
`'drained'`, and `eccentricity_axis` must be `'B'` or `'L'`; any other
`eccentricity_axis`, including `None`, raises a `ValueError`. This applies to soil
arguments even when the selected drainage condition does not use them.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-20 | Document the existing finite-input contract and add an executable geometry example to explain rejection before calculation. |
| 2 | 2026-10-20 | Validate horizontal load and safety factor before summary output, collect the examples in normal tests, and identify the example values as synthetic. |
| 3 | 2026-10-20 | Fail sliding screening when positive load has no positive resistance, check hand-derived capacities, and explain configuration coercion limits. |
| 4 | 2026-12-10 | Add the `horizontal_load_kn` calculator argument, which lowers the bearing capacity through the load-inclination factors. |
| 5 | 2026-12-25 | Route the numeric arguments through `digitalmodel.common.validate` (#7896): 0-d Boolean and 1-element arrays are refused, and Booleans now raise `TypeError`. |
| 6 | 2026-12-25 | State the domain of each argument, the `None` change for defaulted arguments, and the re-recorded atlas; remove text that predates revision 5. |
| 7 | 2026-12-26 | Merge the #5990 sign and range checks (non-negative shear strength and cohesion, interface and friction angles below 90 deg) with the revision 5 validation, and re-record the atlas. |
| 8 | 2026-12-26 | Correct the overflow and `None` cohesion history statements; no code or atlas change. |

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

A negative drained `friction_angle_deg` is refused by
`bearing_capacity_factors`, so the message names `phi_deg`. `moment_knm`,
`moment_other_axis_knm` and `effective_cohesion_kpa` default to 0; passing
`None` for them raises a `TypeError` that names the argument. Before revision 5,
`moment_knm` and `moment_other_axis_knm` read `None` as 0; `None` cohesion
already raised a `TypeError` in both conditions after #5990, from a comparison
that did not name the argument.

The three optional arguments `undrained_shear_strength_kpa`, `friction_angle_deg`,
and `interface_friction_angle_deg` may be `None` where the selected condition
permits it. Undrained calculation requires shear strength; drained calculation
requires friction angle. A missing interface angle defaults to the soil friction
angle in the drained sliding calculation.

Python's [3.11 `math.isfinite` reference](https://docs.python.org/3.11/library/math.html#math.isfinite)
defines NaN and both infinities as non-finite, and zero as finite. Boolean rejection
is an additional calculator contract. The existing physical range checks still
apply after this validation (for example B <= L and the overturning check). No additional engineering coefficient or unit-weight
sign limit is introduced.

Sign and range checks (#5990): `undrained_shear_strength_kpa` and
`effective_cohesion_kpa` must be non-negative, `interface_friction_angle_deg` must
lie in [0, 90) deg, and the friction angle must be below 90 deg. Each violation
raises `ValueError`. Before this check a negative strength or interface angle gave
a negative capacity, and a friction angle of 89.9 deg ended in `OverflowError`,
because `exp(pi tan(phi))` in Nq exceeds the float range above about 89.75 deg;
that overflow now also raises `ValueError`. These are input-domain limits, not
design limits on the friction angle.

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
ValueError: moment_knm must be finite, got nan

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

The calculator's Boolean rejection applies to direct calls. The configuration
workflow converts numeric fields with `float()` first, so YAML `true` and `false`
become 1.0 and 0.0 and then undergo numeric range checks. For example, `true` is
accepted as a horizontal load or safety factor; `false` is rejected as a safety
factor because zero is not positive. Use numeric values rather than Booleans
in configuration files. Explicit YAML `null` for `horizontal_kN`,
`factor_of_safety`, or `effective_cohesion_kpa` raises a `TypeError` without a
field name. Omit these keys to obtain their defaults instead. The three optional
soil fields named above retain their existing `None` handling.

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
from being reported as a sliding pass. A negative interface angle or effective
cohesion is refused before this point (#5990), so nonpositive resistance arises
only from zero strength and zero interface angle.

## Scope and remaining audit

The runtime guard and its original tests are already present from #2404.
The expanded tests cover every numeric argument under both drainage conditions
and eccentricity axes, both Boolean values, optional `None` defaults, and
configuration strings, including horizontal load and safety factor. Normal
pytest collection runs this document through `doctest.testfile`. The finite
eccentricity regressions are retained. The workflow adds horizontal-load and
safety-factor validation and corrects screening for nonpositive sliding
resistance. Revision 5 replaces the calculator's own finite-input guard with
`digitalmodel.common.validate`.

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
overflow. Where Nq itself overflows (above about 89.746 deg, atan(ln(float max) / pi))
the #5990 `OverflowError` handler raises `ValueError`; the check below 90 deg
refuses only angles of 90 deg and above. Just below that limit, from about
89.74 to 89.746 deg, a bearing factor or the vertical capacity can still be inf
or nan without an error; this behaviour predates this change and is left to a
follow-up issue. Wider physical validity limits and validation in other
calculators remain outside this change.
Revision 5 changes the calculator source, so the mudmat atlas is re-recorded
under a new fingerprint; its grid values are unchanged.
