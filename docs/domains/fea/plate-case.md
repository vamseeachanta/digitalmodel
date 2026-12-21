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
