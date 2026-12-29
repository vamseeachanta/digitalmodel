# Drilling riser module report: tension chain, heave and riser travel

The [module report](index.html) reviews `stackup`, `assembly`,
`heave_response`, `motion_clearance`, `section`, `riser_properties`, `tool_passage`,
`landing_string`, `oilfield_weight_buildup`, `drift_off`, `damping`, `response_correction`, `conductor_response`, `conductor_capacity`, `operability`, `operability_screening`, `integrity` and `operations_envelope` in `src/digitalmodel/drilling_riser`. It works the minimum
slip-ring tension, the minimum top tension with one tensioner lost and the rig
capacity check by hand and sweeps the mud weight (revision A). It works the
heave period with risers, the stroke budget, riser travel at the tensioner and
the deck clearance against downward heave by hand (revision B), and the
tubular section properties of `section` (revision C), and the joint
properties, buoyancy diameter and tension balance of `riser_properties`
(revision D), and the clearance, minimum bore and connector spacing of
`tool_passage` (revision E), and the landing-string tension ledger, bore stress
and oilfield weight tally of `landing_string` and `oilfield_weight_buildup`
(revision F), and the drift-off screen of `drift_off` (revision G), with the F16 fix of revision H, and the Rayleigh damping of `damping` (revision I), and the flex-joint response correction of `response_correction` (revision J), and the wellhead conductor moment of `conductor_response` (revision K), and the
jetted conductor capacity of `conductor_capacity` (revision L), and the Hs limit,
operability fraction and watch circle of `operability` (revision M), and the
atlas and direct verdicts of `operability_screening` (revision O), and the
tension, collapse, utilisation and fatigue screens of `integrity` (revision P), and the
tension budget and shedding frequency of `operations_envelope` (revision Q). It records thirty-four fixed defects (a negative failure count read
PASS; a fractional failure count was truncated; a huge integer heave raised
OverflowError; a float overflow in the section properties raised OverflowError
or gave inf; a float overflow in the joint properties gave inf; a float overflow in the
tool-passage sums gave inf; the oilfield tally returned NaN, inf or negative
values without input checks, F13 and F14; a negative drift-off lead-time margin read
drift_off, F15; a sweep end reported as a limit, F16; an unknown damping key raised KeyError, F17;
Rayleigh coefficient units, F18; a negative decision angle gave a negative utilisation, F20;
an unchecked maximum-limit override, F21; conductor moments that overflowed to NaN or inf, F22;
an overstated stand-off moment factor in a docstring, F23; a huge integer raised
OverflowError, F24; a boolean or -inf section length, F25; negative widths and
diameters, F26; unchecked scatter entries, F28; an Hs limit or watch circle
that overflowed to inf, F29; an empty scatter read 0.0, F30, revision N; boolean and string inputs read as
numbers, F32; a negative current screened as positive, F33; overflow and a zero
length raised the wrong error, F34; booleans read as 1 in the integrity
screens, F37; tensions and moments that overflowed to inf, F38; an infinite
collapse pressure, F39; a utilisation overflow raised OverflowError, F40; a
boolean, text or missing cycles to failure and an infinite damage, F41;
unchecked tensioner counts, densities and factors, F35; unchecked shedding
inputs, F36; a riser string with a NaN, infinite or boolean length or a NaN or
negative depth or height, F42; an infinite tension budget, F43; unchecked joint
properties, F44; a NaN current-profile depth or ratio, F45; a depth share above
1, F3, and a fractional joint count, F4, revision U; no clearance criterion in
tool_passage, F11, revision V) and six open findings. The other drilling_riser modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_drilling_riser_module_report.py --output-dir docs/reports/modules/drilling_riser
```

The builder reads the offline public incident snapshot. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_drilling_riser_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare predicted disconnect margins with documented drift trajectories and disconnect times.
