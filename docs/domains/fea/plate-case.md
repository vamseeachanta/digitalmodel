# Uniform pressure on a plate

The synthetic square in [the mesh machine plan](https://github.com/vamseeachanta/digitalmodel/pull/5585)
carries **1000 N** through its centroid. Section 3, step 1 supplies the hand
check. Step 5 supplies the support, design thickness and elastic properties.

```python
from digitalmodel.fea.mesh_machine.schema import PlateCase

case = PlateCase(
    length={"value": 1, "unit": "m"},
    width={"value": 1000, "unit": "mm"},
    design_thickness={"value": 10.000, "unit": "mm"},
    youngs_modulus={"value": 200, "unit": "GPa"},
    poissons_ratio=0.3,
    support="simply_supported",
    pressure={"value": 1, "unit": "kPa"},
)
print(case.resultant_n, case.classification_status, case.code_status)
```

One metre is 1000 mm. A pressure of 1 kPa is 0.001 MPa, or 0.001 N/mm².
The force is 0.001 × 1000 × 1000 = 1000 N along the positive plate normal.
Reversing the pressure reverses the force. The fingerprint includes the units
as entered, so changing a declaration changes the input record.

An allowable needs provenance. A classification needs a category, load
origin, rationale and review reference. Without that record, classification
requires review. Any supplied standard basis remains **to verify**. Code
acceptance is **not established** because no failure modes have been assessed.

Run `python -m pytest tests/structural/mesh_machine/test_schema.py` to repeat
the hand check and input validation.

## Simply supported square benchmark

The step 5 hand solution gives **0.221676 mm** center deflection along +z.
Use the case above and Python 3.12 to generate the three decks.

```python
from pathlib import Path
from tempfile import TemporaryDirectory

from digitalmodel.fea.mesh_machine.components.plate import MESH_LADDER, square_mesh
from digitalmodel.structural.plate_capacity.elastic_bending import simply_supported_square

print(simply_supported_square(case))
with TemporaryDirectory() as folder:
    for n in MESH_LADDER:
        mesh = square_mesh(case, n)
        print(mesh.h_mm, mesh.write_deck(Path(folder) / f"plate{n}.inp"))
```

For the 1000 mm square at 0.001 MPa, use the rounded coefficients in
[the plan](https://github.com/vamseeachanta/digitalmodel/pull/5585), section 1,
which cites NASA TM-100928 (1988), Tables I–II. The moment coefficient applies
at Poisson's ratio 0.3. This is a small-deflection, isotropic thin-plate comparison.

- With thickness 10.000 mm, D = 200000 × 10³ / (12 × 0.91) = 18,315,018.315 N mm.
- At center, w = 0.00406 × 10⁹ / D = 0.221676 mm. The span and deflection
  divided by thickness are 100 and 0.0221676 respectively.
- Mx = My = 0.0479 × 1000 = 47.9 N mm/mm. Both normal stresses on the +z
  face are 6 × 47.9 / 100 = 2.874 MPa. The opposite face has the reverse sign.
- Applied force is +1000 N. Equilibrium requires −1000 N in support reactions
  and zero net moment about the centroid.

The 8, 16 and 32 divisions per side give square S8R elements of side 125,
62.5 and 31.25 mm. All perimeter nodes have zero transverse displacement.
Only the origin is fixed in x and y. The other end of the bottom edge is
fixed in y. Rotations remain free. Positive pressure follows the +z normal.

Run `python -m pytest -rs tests/structural/mesh_machine/test_supported_square.py`.
Native agreement is **not established** without a completed CalculiX 2.22
ladder. The [CalculiX manual](https://www.dhondt.de/ccx_2.22.pdf#page=111)
describes shell expansion and output. Use original-node displacements and
integrate signed global DAT stresses at both thickness points. Extrapolate
each of the four adjacent cell moments bilinearly to the center before
averaging. The point order follows
[gauss3d2](https://github.com/Dhondtguido/CalculiX/blob/master/src/gauss.f#L93-L106).

Nodal RF includes distributed loads. The check recovers reactions by virtual
work with unit translation and two unit rotations on the boundary, tapering
to zero across the adjacent cells. Compare force and moment residuals on
each mesh against 1% of 1000 N and 1% of 1,000,000 N mm. Check positive
strain energy and pressure work separately. A numerical limit on their
difference and independent locking sensitivity are **not established**.

Require two successive changes within 2% for w and 5% for each moment and
the same tolerances against the reference on the finest mesh. For each
quantity the absolute reference error allowance defines the near-zero
scale. The absolute change limit there is the same percentage of that scale.
These are project screening criteria from the plan.

## Ideal center support and beam-strip limit

A rigid center support divides the predicted midspan deflection by 16 and
the bending moment by 4 **for independent, identically supported half spans**.
A continuous plate carries moment across the support and has a different
solution. Finite-stiffener validity is **not established**. These benchmarks
omit stiffener flexibility, eccentricity and joint coupling.

[Plan #5585, section 3, step 7](https://github.com/vamseeachanta/digitalmodel/pull/5585)
specifies an infinite-width strip with zero Poisson ratio, E = 200000 MPa,
t = 10.000 mm and q = 0.001 MPa along +z. The fixture uses 1 mm tributary
width. Positive moment puts the +z face in tension. For this width, the
full load is 0.001 × 1000 × 1 = 1 N.

```python
from digitalmodel.fea.mesh_machine.beam_strip import solve_strip
from digitalmodel.fea.mesh_machine.schema import PlateCase

case = PlateCase(
    length={"value": 1000, "unit": "mm"},
    width={"value": 1, "unit": "mm"},
    design_thickness={"value": 10.000, "unit": "mm"},
    youngs_modulus={"value": 200000, "unit": "MPa"},
    poissons_ratio=0,
    pressure={"value": 0.001, "unit": "MPa"},
    support="simply_supported",
)
print(solve_strip(case))
print(solve_strip(case, center_support=True))
```

Per unit width, I = t³/12 = 83.3333 mm³ and EI = 16,666,666.667 N mm.
At L = 1000 mm, qL⁴/(384EI) = 0.15625 mm for fixed ends. Free end
rotation increases this by a factor of 5. Symmetry gives a reaction of
−qL/2 per unit width at each end and a moment rise of qL²/8 from end to
center. Zero integrated curvature between fixed ends requires an end
moment of −qL²/12, leaving qL²/24 at midspan.

| End condition per bay | Span (mm) | Midspan w (mm) | Midspan M (N mm/mm) | End M (N mm/mm) |
|---|---:|---:|---:|---:|
| Simply supported | 1000 | 0.78125 | 125 | 0 |
| Simply supported | 500 | 0.048828125 | 31.25 | 0 |
| Clamped | 1000 | 0.15625 | 41.6667 | −83.3333 |
| Clamped | 500 | 0.009765625 | 10.4167 | −20.8333 |

Table 1. Hand calculations for one span and each of two independent bays.

The beam calculation uses two Euler-Bernoulli elements per bay. Each bay
has its own end rotations. At the simple center support the left and right
slopes are −0.0003125 and +0.0003125 rad from qL³/(24EI) at L = 500 mm.
The fixed comparison clamps each bay separately, including its center-line end.

The independent CalculiX 2.22 fixture uses four C3D8 layers, 1 mm cells
along the span and separate nodes on coincident ends. The width direction
is restrained for cylindrical bending. The test integrates signed DAT
stress as ∫zσₓ dz with the [CalculiX Gauss point order](https://github.com/Dhondtguido/CalculiX/blob/master/src/gauss.f).
It checks both cells adjacent to midspan and the end cells for clamped
bays. The project comparisons allow 2% for displacement, 5% for nonzero
moments and 1% for total reaction. Native agreement is **not established**
without a solver run. These comparisons do not establish mesh convergence.

Run the hand, deck and native tests with Python 3.12. Missing `ccx` produces
explicit skips for the four native comparisons.

```sh
python -m pytest -rs tests/structural/mesh_machine/test_beam_strip.py tests/solvers/calculix/test_strip_native.py
```
