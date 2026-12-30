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
The [native results below](#native-results) use CalculiX 2.21.
The [CalculiX 2.22 manual](https://www.dhondt.de/ccx_2.22.pdf#page=111)
describes shell expansion and output. Use original-node displacements and
integrate signed global DAT stresses at both thickness points. Extrapolate
each of the four adjacent cell moments bilinearly to the center before
averaging. The point order follows
[gauss3d2](https://github.com/Dhondtguido/CalculiX/blob/master/src/gauss.f#L93-L106).

Nodal RF includes distributed loads. The check recovers reactions by virtual
work with unit translation and two unit rotations on the boundary, tapering
to zero across the adjacent cells. Compare force and moment residuals on
each mesh against 1% of 1000 N and 1% of 1,000,000 N mm. Strain energy
and ramped pressure work must both be positive and finite. Their absolute
difference must be at most 1% of the work on each mesh. Independent
locking sensitivity is **not established**.

Require two successive changes within 2% for w and 5% for each moment and
the same tolerances against the reference on the finest mesh. For each
quantity the absolute reference error allowance defines the near-zero
scale. The absolute change limit there is the same percentage of that scale.
These are project screening criteria from the plan.

## Clamped square and plate comparison

Clamping reduces the analytic center deflection from **0.221676 mm** to
**0.068796 mm**. The largest of the two clamped moment magnitudes is at
the edge midpoint.

### Native results

**Both 32×32 deflections meet the 2% hand comparison. Mesh convergence
is not established for either support.** The simply supported result is
0.8774% above the hand value. The clamped result is 0.7447% below it.

| Support | Divisions per side | Center w (mm) | Change (%) | Hand error (%) |
|---|---:|---:|---:|---:|
| simply supported | 8 | 0.224023 | — | 1.0588 |
| simply supported | 16 | 0.223619 | 0.1807 | 0.8765 |
| simply supported | 32 | 0.223621 | 0.0009 | 0.8774 |
| clamped | 8 | 0.0651333 | — | 5.3240 |
| clamped | 16 | 0.0673694 | 3.3192 | 2.0737 |
| clamped | 32 | 0.0682837 | 1.3390 | 0.7447 |

Center displacement along +z from the original shell nodes, CalculiX 2.21,
21 December 2026. Center node IDs are 113, 417 and 1601 in mesh order.
Change is 100 × |w_new − w_old| / |w_new| for these
nonzero deflections. Hand error is absolute and uses the fixed reference
for each support. The first mesh has no previous value.

- **Simply supported.** Both changes are within 2%. The last step increases
  by 0.000002 mm after the first decrease. The convergence check flags a
  reversal at the reported precision.
- **Clamped.** The 8×8 and 16×16 hand errors exceed 2%. The first change
  also exceeds 2%, leaving only one qualifying refinement. The edge moment
  changes from −51.0190 to −51.7120 to −51.6050 N mm/mm.
  This accounts for the oscillation in the combined check.

**What explains the difference from the hand value.** For the simply
supported plate, the finest mesh is 0.001945 mm above the hand value. Two
known effects cover about 12.5% of that gap:

| Effect | Size (mm) | Share of the gap (%) |
|---|---:|---:|
| Rounding of the hand coefficient, 0.221804 against 0.221676 | 0.000128 | 6.6 |
| Shear flexibility, which thin-plate theory leaves out | 0.000115 | 5.9 |
| Not explained | 0.001702 | 87.5 |

The shear estimate is the [Navier solution for a Mindlin
plate](https://sigmaepsilonsolidfourier.readthedocs.io/en/latest/theory_guide/mindlin_plates_navier.html)
with an assumed shear correction factor of 5/6. It is a diagnostic. The hand
value and its limits stay as they are, and the cause of the remaining
0.001702 mm is **not established**. The estimate does not apply to the clamped
plate: shear flexibility raises deflection, and that result is below the hand
value. The clamped result still moved 1.339% at the last step. It needs a
finer mesh before its difference can be explained.

| Quantity | Simply supported analytic | Supported FE 32×32 | Clamped analytic | Clamped FE 32×32 |
|---|---:|---:|---:|---:|
| Center w (mm) | 0.221676 | 0.223621 | 0.068796 | 0.0682837 |
| Center Mx (N mm/mm) | 47.9 | 48.2224 | 23.1 | 22.8131 |
| Center My (N mm/mm) | 47.9 | 48.2224 | 23.1 | 22.8131 |
| Center σx (MPa) | 2.874 | 2.89335 | 1.386 | 1.36879 |
| Center σy (MPa) | 2.874 | 2.89335 | 1.386 | 1.36879 |
| Reaction (N) | -1000 | -1000 | -1000 | -1000 |
| Edge Mx (N mm/mm) | — | — | -51.3 | -51.605 |
| Edge σx (MPa) | — | — | -3.078 | -3.0963 |

Square plate analytic and FE results. Bending stresses refer to the +z face. The edge midpoint (0, a/2) applies only to the clamped comparison.

All six S8R jobs finished at full load in one increment. Each met the
1% force and moment balance checks. The finest moments met the 5% hand
comparisons. CalculiX warned about the request for plastic strain (PEEQ)
in a linear elastic analysis. These comparisons use displacement and
stress only. Agreement with CalculiX 2.22 is **not established** because
that version was unavailable.

The 27 December 2026 CalculiX 2.21 rerun reproduced the six deflections
and both convergence decisions. The largest energy imbalance occurred on
the simply supported 16×16 mesh. Strain energy was 46.90498945 N mm and
ramped pressure work was 46.90381102 N mm. The difference was
100 × |46.90498945 − 46.90381102| / 46.90381102 = **0.00251%**, below 1%.
The largest clamped imbalance was 0.00111% on the 8×8 mesh.

### Hand check and sampling

Use the same square, pressure, thickness, modulus and Poisson's ratio as
above. The rounded coefficients come from [the plan, sections 1 and 3,
step 6](mesh-machine-plan.md), which cites ADINA Verification Manual A.25.

- Center w = 0.00126 × 10⁹ / 18,315,018.315 = 0.068796 mm.
  The ratio w/t is 0.0068796.
- Center Mx = My = 0.0231 × 1000 = 23.1 N mm/mm, sagging.
  At (0, 500) mm, Mx = −0.0513 × 1000 = −51.3 N mm/mm, hogging.
- On the +z face, 6M/t² gives 6 × 23.1 / 100 = 1.386 MPa at center
  and 6 × (−51.3) / 100 = −3.078 MPa at the edge. These are bending
  components recovered from section moments. The −z face reverses both signs.
- The applied force remains +1000 N. Symmetry gives zero net moment about
  the centroid and equilibrium requires a total reaction of −1000 N.

Keep the same perimeter nodes, transverse restraint and three in-plane
restraints. Fix rotations about x and y on every edge node, including
midsides, and leave rotation about z free. See the [CalculiX 2.22 shell
description](https://www.dhondt.de/ccx_2.22.pdf#page=108) and
[boundary conditions](https://www.dhondt.de/ccx_2.22.pdf#page=213).

At each refinement, use the same signed integration and extrapolation as
at the center. Average the two cells sharing the midpoint of the x = 0
edge for the moment normal to that edge. A corner maximum cannot enter
either sample. Require opposite signs at center and edge on each mesh.
Apply the same 1% equilibrium limits at every level, the 2% deflection
and 5% moment limits for both successive changes and the finest reference
comparison. The constant factor 6/t² gives identical relative tolerances
for the surface bending stresses.

### Repeat the comparison

Use `simply_supported_square(case)` and `clamped_square(case)` for
callers that require a specific restraint. Use `square_bending(case)`
for dispatch by support. The optional `edge_mx_n_mm_per_mm` and
`edge_sigma_x_mpa` fields identify the clamped midpoint. Buckling
formulas and interfaces stay unchanged.

Run the following after the case definition above to reproduce the analytic columns.

```python
from digitalmodel.fea.mesh_machine.plate_comparison import comparison_table
from digitalmodel.structural.plate_capacity.elastic_bending import clamped_square

fixed = case.model_copy(update={"support": "clamped"})
print(clamped_square(fixed))
print(comparison_table(case))
```

For completed runs, pass `simply_supported=` and `clamped=` lists of
`PlateResult` from `read_plate_result` in 8, 16, 32 order. The table checks
the full ladders before displaying the finest values and convergence status.
To repeat the six solves with Python 3.12, run these commands from the
repository root with CalculiX 2.21, 2.22 or 2.23 on the search path.

```sh
ccx -v  # Version 2.21 returns status 201 for this probe.
PYTHONPATH=src python3.12 -m pytest -s -rs tests/structural/mesh_machine/test_supported_square.py -k native
```

The tests print the solver version, both ladders and any quantity that
misses the convergence criteria. A skipped test leaves the native results
for that run **not established**.

The hand error is 100 × |w − w_hand| / |w_hand|. Multiplying each hand
value by 0.98 and 1.02 gives the inclusive 32×32 limits in millimetres.
The simply supported range is 0.21724248 to 0.22610952 mm. The clamped
range is 0.06742008 to 0.07017192 mm. The 8→16 and 16→32 changes use
the newer deflection magnitude, subject to the near-zero scale above.
Compare unrounded values with the limits.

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

The independent CalculiX 2.21 and 2.22 fixture uses four C3D8 layers, 1 mm cells
along the span and separate nodes on coincident ends. The width direction
is restrained for cylindrical bending. The test integrates signed DAT
stress as ∫zσₓ dz with the [CalculiX Gauss point order](https://github.com/Dhondtguido/CalculiX/blob/master/src/gauss.f).
It checks both cells adjacent to midspan and the end cells for clamped
bays. The project comparisons allow 2% for displacement, 5% for nonzero
moments and 1% for total reaction. All four cases met those limits with
CalculiX 2.21. Mesh convergence for the strip is **not established**
because the fixture uses one resolution.

Run the hand, deck and native tests with Python 3.12. Missing `ccx` produces
explicit skips for the four native comparisons.

```sh
python -m pytest -rs tests/structural/mesh_machine/test_beam_strip.py tests/solvers/calculix/test_strip_native.py
```

## Continual improvement

Compare the energy balance and deflection history across solver versions on finer meshes before assigning a convergence result to either support.
