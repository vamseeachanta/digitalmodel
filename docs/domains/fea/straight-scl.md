# Straight stress classification lines

`interpret_scl` reports section resultants and face stresses for one straight,
constant-width wall. Classification needs a reviewed load origin and rationale.
Code acceptance is **not established**. The design basis and applicable limits
are missing. ASME BPVC VIII-2 (2025), Annex 5-A, *Linearization of Stress
Results for Stress Classification* — **to verify**.

## Inputs and evidence

Declare the inner and outer face coordinates independently of the stress
samples. The rows of `StraightSCL.axes` are the local unit vectors in global
coordinates. They form a right-handed orthonormal frame with z pointing
through the wall from the inner face. Supply global xyz points in mm and
signed global stresses in MPa in xx, yy, zz, xy, yz, zx order.

Use one material, side, load case and recovery method per line. Identify the
field in `source`, including the frame and element references for solver data.
Keep integration-point, unaveraged element-nodal and averaged nodal results
separate. The wrapper rotates each tensor before calling the CalculiX
`linearize` and `equivalent` helpers. It performs no stress recovery.

Both faces must be present. `coverage_fraction` measures the sampled span
relative to the declared thickness. The field is piecewise linear between
successive points. Check for unmapped segments and material or contact
interfaces before supplying samples. Sampling convergence remains a separate
check. Curved paths and variable section weights are outside this calculation.

`line.peak` retains the signed residual. `total_faces` and `linearized_faces`
give von Mises and Tresca values in inner, outer order. Without categories,
`classification_status` is `CLASSIFICATION_REVIEW_REQUIRED`. Each supplied
`ReviewedCategory` records the contribution, label (Pm, PL, Pb, Q or F), load
origin, rationale and review reference. `REVIEWED_CATEGORIES_SUPPLIED` covers
only those entries. It makes no decision on completeness or utilization.

## Hand check

[Mesh plan #5585, step 4](https://github.com/vamseeachanta/digitalmodel/pull/5585)
uses a 10.000 mm strip. Set σx = 100 + 12z MPa for −5 ≤ z ≤ 5 mm,
with z measured from midwall. The other five components vanish.

- The odd term integrates to zero. N = 100 × 10 = 1000 N/mm, so the membrane
  stress is 100 MPa.
- M = 12 × (5³ − (−5)³) / 3 = 1000 N mm/mm. The face bending stresses
  are ±6M/t² = ±60 MPa. The totals are 40 and 160 MPa and the residual is zero.
- Removing the constant term gives zero membrane stress. The two triangles
  under |12z| give an average von Mises stress of 2 × 5 × 60 / (2 × 10) = 30 MPa.
- Turning the axes 90° about z moves the normal stress to local yy. The face
  von Mises values remain 40 and 160 MPa.

Run the synthetic fixture and the existing linearizer checks with Python 3.12.

```sh
PYTHONPATH=src python -m pytest tests/solvers/fea/test_straight_scl.py tests/solvers/calculix/test_stress_linearization.py
```
