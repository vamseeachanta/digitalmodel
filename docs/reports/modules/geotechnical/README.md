# Geotechnical module report: pile capacity, resistance components and CPT readers

The [module report](index.html) reviews `pile_capacity`, `piles` and
`pile_resistance`, the CPT file readers `gef_cpt` and `ags4_cpt`, and the
CPT corrections and stress normalisation of `cpt`, in
`src/digitalmodel/geotechnical`. It works a single-layer and a three-layer clay pile, a clay over
sand profile and the rigid-pile resistance components by hand, checks the
readers' unit conversion on synthetic soundings, and sweeps Su/sigma_v' in
clay and sigma_v' in dense sand. It records fourteen fixed defects (a negative
diameter and a negative layer thickness were accepted; `tip_resistance`
accepted a negative diameter or bearing and a NaN shaft friction;
`pile_resistance` raised OverflowError for a huge integer and AttributeError
for plain tuples, and returned inf for overflowing inputs; the CPT readers
accepted a boolean cell and a boolean area ratio, raised TypeError for a text
cell and OverflowError for a huge integer; an infinite u2 gave a wrong
message; `sand_state` evaluated Dr for a NaN Ic; `pile_drivability` read a
boolean as 1 and raised OverflowError or TypeError for a huge integer or text;
`reese_sand_coefficients` read a boolean as a number) and twelve open findings.
Revision G works `undrained_strength` and `sand_state`. Revision H works the
drainage screen and `to_database_rows`. Revision `I` works `pile_drivability`
(discretisation, free rod, impact momentum and energy ledger) and fixes F23
(a boolean was read as 1) and F24 (OverflowError and TypeError instead of
ValueError). Revision J works `pipeline_scour` against the published example
(F 0.797, Se 0.143 m against the printed 0.80 and 0.14 m) and records F25, the
steps of the source fit at m = 0.4 and 0.7. Revision K works the Reese sand
coefficients, the equivalent depths and the post-scour stress of
`monopile_scour_lateral` (far-field limit at 200 m) and fixes F26. Revision L
works the `scour.py` sediment-motion and pipeline screens by hand and fixes F27.
Revision M works the HEC-18 pier scour screen by hand and fixes F28.
Revision N works the legacy monopile scour and rock armour screens by hand and
fixes F29. Revision O works the soft-clay p-y backbone of `py_curves` by hand
and fixes F30. Revision P works its t-z and Q-z backbones by hand and fixes
F31 to F33. Revision Q works the two-layer p-y family assembly by hand and
fixes F34. Revision R works `liquefaction` on a synthetic three-layer profile
by hand, fixes F35 and records F36 (the MSF constant). Revision S works
`gravity_anchor_sliding` on a synthetic deadweight anchor by hand and fixes F37
(booleans, huge integers and unchecked inputs). Revision T works `anchors` (the
assumed NAVFAC drag power law and a synthetic suction caisson) by hand and fixes F38.
Revision U works the `tabulated_py` adapter by hand and fixes F39 and F40.
Revision V works `tabulated_py_curves` (force and depth interpolation, unit
conversions and the odd spring table) by hand and fixes F41 and F42.
Revision W works `lateral_soil_springs` (static and cyclic clay and static
sand spring tables) by hand and fixes F43 to F45. Revision X works the rest of
`lateral_soil_response` (cubic sand coefficient fits and the layer property
interpolation) by hand and fixes F46 to F48. Revision Y works the
`slope_profile` preflight on the synthetic two-layer profile of the preflight
example by hand and fixes F49 to F51. Revision Z fixes F3 and F8 (layer input
errors now name the layer); no computed value changes. Revision AA fixes F5
(per-layer alpha, unit friction and shaft friction in the result).
Revision AB works the `spudcan` clay and sand reference pressures by hand and
fixes F52 (huge integers raised OverflowError). Revision AC works
`mudmat_bearing_capacity` (undrained with inclination and eccentricity, drained
at 1 m embedment) and the `size_mudmat` grid by hand; no defect is found.
Revision AD works `gravity_base` by hand (rectangle, circle, outside load and the
width grid) and records F53 as open. Revision AE qualifies the hard
group in Table 4ah and corrects complex anchor inputs, unsigned spring
reflection and zero layer values. Revision AF refuses Decimal and
out-of-range pile layer values in `axial_capacity`, naming the layer, and caps alpha for a subnormal
Su (#9586). Revision AG refuses an F3 layer given as a dict or set and
names the F8 layer when `sand_parameters` is empty, incomplete or not a
mapping (a missing set was already named in AF). Computed
capacities are unchanged. Revision AH fixes F36: the MSF uses 10^2.24 from
Youd et al. (2001) Eq. 24 in place of 174 (#9689). Revision AI works the `spudcan`
Hu et al. (2015) peak, clay branch and punch-through screen by hand on the
paper's Case history 1 inputs and records F54 as open: the engine peaks are
about 7 % below the printed range. Revision AJ works the `spudcan` layered
envelope by hand on a synthetic stiff clay crust over soft clay: the peak is
at the mudline and the capacity recovers at 7.286 m. Revision AK checks both
sides of the scour boundaries and excludes clean sand with a corrected
blow count of at least 30 from the liquefaction triggering check.
The other geotechnical modules are not worked yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir docs/reports/modules/geotechnical
```

The builder uses the standard library, pandas (for the AGS4 tables) and the
public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Check each equation boundary at every supported precision and test each
report table with missing, duplicate and extra rows.
