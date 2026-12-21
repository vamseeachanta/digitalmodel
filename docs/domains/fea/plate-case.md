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
