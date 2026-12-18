# OrcaFlex benchmark plan: laterally loaded monopile on nonlinear soil springs

Status: plan only, 16 December 2026. Run on the OrcaFlex machine; not run here.

## 1. Purpose

Check `py_curves.solve_lateral_pile` (and through it the p-y curves) against
OrcaFlex for the same pile, springs and load. The comparison isolates the beam
and spring solution: both sides use the same spring tables, so a difference
points to the solver or the model set-up, not to the soil model.

## 2. Model

- The pile is one OrcaFlex line (homogeneous pipe), End A at the load point
  and End B at the pile toe, vertical. Segment length 0.5 m below the mudline
  and 1 m above. Bending stiffness from OD, ID and E as in section 3. Seabed
  contact off for the line (soil comes only from the springs).
- Soil: one nonlinear lateral spring per node at the spacing of the spring
  table, in both horizontal directions. Two ways, in order of preference:
  1. The line's P-y model (`PyModel` in the line data; K02 sets it to
     `(none)`), loaded with the tabulated curves if the installed version
     accepts user tables per depth.
  2. Otherwise a chain of constraints per node, as in the OrcaFlex K02 example
     (`docs/domains/orcaflex/examples/raw/K02/`), which uses linear
     translational stiffness 9.408e6 kN/m at 5 m spacing. Replace the
     coefficient with a nonlinear force against displacement table.
- Axial: toe fixed vertically; no axial load. Torsion fixed.
- Load: horizontal point load at End A, applied in statics in steps of
  10 percent (or ramped in dynamics with high damping if statics will not
  converge on the softening branch).

## 3. Inputs

Spring tables come from `geotechnical.crosscheck.py_spring_table(case,
spacing_m=...)`: per node the depth, tributary length and (displacement m,
force kN) pairs. Write them to CSV for transfer.

| Case | Pile | Soil | Load | Curve | Spacing |
|---|---|---|---|---|---|
| A, published | Equivalent 0.582 m diameter, EI 110,839 kN m2, 17.282 m embedded, load 3.048 m above the mudline | Uniform soft clay, Su 19.15 kPa, gamma' 17.28 kN/m3, e50 0.02, J 0.5 | 44.48 kN | Matlock | 0.432 m (40 parts) |
| B, monopile | 8 m OD, 80 mm wall, E 210 GPa (EI 3.278e9 kN m2), 40 m embedded, load 30 m above the mudline | Uniform clay, Su 60 kPa, gamma' 8 kN/m3, e50 0.01, J 0.5 | 1, 2 and 4 MN | Matlock, and API table | 1.0 m |
| C, linear check | As B | Each spring linearised at its 0.1 y50 secant | 1 MN | Linear | 1.0 m |

Table 1. Benchmark cases. Case A is University of Florida BSI Example 2-3
(LPILE comparison report); B and C are illustrative.

## 4. Outputs to record

For each case and load step: head and mudline displacement, mudline rotation,
bending moment along the pile, peak moment and its depth, spring force at each
node, sum of spring forces, OrcaFlex version and solver settings. Store as CSV
beside the model file, with the spring table it used.

## 5. Expected values from digitalmodel (same spring definitions)

| Case | Load | Head deflection | Mudline deflection | Peak moment | Peak moment depth below the load |
|---|---|---|---|---|---|
| A, Matlock | 44.48 kN | 50.5 mm | 21.9 mm | 187.1 kN m | 5.21 m |
| B, Matlock | 1 MN | 12.8 mm | 2.92 mm | 32.74 MN m | 35.3 m |
| B, Matlock | 2 MN | 30.1 mm | 7.84 mm | 67.63 MN m | 37.3 m |
| B, Matlock | 4 MN | 95.6 mm | 32.3 mm | 138.59 MN m | 38.8 m |
| B, API table | 1 MN | 26.5 mm | 9.13 mm | 33.29 MN m | 36.7 m |
| B, API table | 4 MN | 122.6 mm | 44.5 mm | 137.10 MN m | 38.2 m |

Table 2. Expected values from `crosscheck.ours_lateral_head` (241 nodes).
openpile gives the API table values within 2 percent. Recompute with the
spring table spacing used in OrcaFlex before comparing.

## 6. Acceptance check

1. Equilibrium: the sum of spring forces equals the applied load within
   0.5 percent; the moment of spring forces about the load point equals zero
   within 0.5 percent of load times embedded length.
2. Case C (linear): head deflection, mudline rotation and peak moment within
   1 percent of `solve_lateral_pile` with the same linear springs.
3. Cases A and B (nonlinear): head and mudline deflection within 5 percent,
   peak moment within 3 percent, depth of peak moment within one segment.
4. Case A also against the published LPILE plot: head deflection 2.0 to 2.1 in
   (50.8 to 53.3 mm) and peak moment about 137 kip-ft (186 kN m), within the
   accuracy of reading the plot.
5. A failed check is reported with both numbers and the cause found; the
   tolerance is not widened to pass.

## 7. What this benchmark does not cover

Soil model accuracy at monopile scale (PISA needed), cyclic and dynamic
response, soil damping, axial load and P-delta, and group or scour effects.
