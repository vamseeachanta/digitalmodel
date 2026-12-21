# Radial nozzle on a closed cylinder

At 2 MPa, the remote hoop and axial membrane stresses differ from Lamé by
**+0.351% and −0.004%**. Refining the last two meshes raised the crown hoop
membrane stress by **0.078 MPa (0.053%)**. The comparison applies to the
specified stress classification line (SCL). Convergence of a point stress
at the sharp intersection is **not established**.

## Reproduce the calculation

Run from the repository root with the project dependencies and the
`gmsh` and `ccx` executables available. The example used Python 3.12,
Gmsh 4.15.1 and CalculiX 2.21.

```sh
PYTHONPATH=src python3.12 examples/calculix/nozzle_vessel.py "${TMPDIR:?}/nozzle"
PYTHONPATH=src python3.12 -m pytest tests/solvers/calculix/test_{stress_linearization,nozzle_vessel}.py
```

The [driver](../../../examples/calculix/nozzle_vessel.py) writes the decks,
solver files and plot under the supplied directory. Its
[Gmsh geometry](../../../examples/calculix/nozzle_vessel.geo) extrudes
conforming quadratic bricks through the shell and the nozzle. The driver
wraps the developed mesh around the x axis, keeping the nozzle bore parallel
to z, and converts the edge order to C3D20R. The wrapped geometry is in the
INP file. The MSH file holds the developed coordinates.

The synthetic cylinder has a 1,000 mm bore, 10.000 mm wall and 2,400 mm
length. The centred nozzle has an 80 mm bore, 10.000 mm wall and 100 mm
projection above the crown. The model omits the pad and weld fillet. The
elastic inputs are 200,000 MPa modulus, 0.30 Poisson ratio and
12 × 10⁻⁶/K expansion coefficient. Two symmetry planes at x = 0 and y = 0
and one remote z restraint permit free expansion.

## Pressure and far-field balance

Pressure acts on both bores. A tensile traction equal to pressure times
bore area divided by metal area replaces each cap. The shell and nozzle
tractions are 49.505 and 3.556 MPa, respectively. The deck uses negative
pressure on the end faces under the [CalculiX face convention](https://web.mit.edu/calculix_v2.7/CalculiX/ccx_2.7/doc/ccx/node190.html).

At x = y = 0 on the side opposite the nozzle, y is circumferential and
x is axial. With radii a = 500 and b = 510 mm, axial equilibrium gives
A = p a²/(b² − a²). Lamé gives axial stress A and hoop stress
A(1 + b²/r²). Integrating the hoop stress from a to b and dividing by
b − a gives p a/t. The Barlow comparison uses the outside diameter.
The [thin-wall axial balance](https://mechref.engr.illinois.edu/sol/pressure.html)
uses the bore diameter.

| Quantity | Hand (MPa) | Fine mesh (MPa) | FE minus hand (MPa) | Difference |
|---|---:|---:|---:|---:|
| Lamé hoop at bore | 101.00990 | 101.46900 | +0.45910 | +0.455% |
| Lamé hoop at outside | 99.00990 | 99.25180 | +0.24190 | +0.244% |
| Lamé hoop mean | 100.00000 | 100.35058 | +0.35058 | +0.351% |
| Lamé axial mean | 49.50495 | 49.50298 | −0.00197 | −0.004% |
| Barlow hoop, p Dₒ/(2t) | 102.00000 | 100.35058 | −1.64942 | −1.617% |
| Thin-wall axial, p Dᵢ/(4t) | 50.00000 | 49.50298 | −0.49702 | −0.994% |

All three meshes meet the 2% comparison criterion. The tests also check
each sampled hoop and axial stress against Lamé at its radius.

## Linearisation and refinement

The crown SCL runs from z = 500 to 510 mm at x = 60 mm and y = 0, one
shell wall thickness beyond the nozzle outside radius. CalculiX reports
extrapolated, averaged nodal stresses. The [line integral](../../../src/digitalmodel/solvers/calculix/stress_linearization.py)
uses a common Cartesian frame. Let q vary from −1 at the bore to +1 at the
outside. For each stress component the membrane is its thickness average
and the bending term is q times three times the average of q times stress.
The integration is exact for piecewise linear samples. The peak is the
remaining signed residual. Equivalent stresses follow tensor combination.

Two hand cases use a strip 6.000 mm thick. A tensile force of 480 N/mm
gives 80 MPa membrane and zero bending. A moment of 360 N mm/mm gives
zero membrane and face stresses of −60 and +60 MPa from 6M/t². Both
fields give zero peak within 10⁻¹² MPa. A separate thick-cylinder test
integrates the 1/r² term analytically to check a nonzero residual.

![Axial stress at the crown increases from 23 to 89 MPa across the wall.](nozzle-scl.png)

The axial pressure component on the fine mesh has membrane 56.504 MPa
and bending amplitude 33.110 MPa. The points show the nine nodal samples.

| Layers | Bricks in quarter | Spacing t/n (mm) | Crown hoop mean (MPa) | Change from preceding mesh |
|---:|---:|---:|---:|---:|
| 2 | 1,120 | 5.000 | 147.006875 | — |
| 3 | 3,780 | 3.333 | 147.269417 | +0.26254 MPa (+0.179%) |
| 4 | 8,960 | 2.500 | 147.347563 | +0.07815 MPa (+0.053%) |

All directions refine together. The [mesh-independence helper](../../../src/digitalmodel/verification.py)
gives observed order 2.448, extrapolated stress 147.424 MPa and fine-grid
GCI 0.065%. The final change and GCI both fall below the example's 1%
target. Three layers give the coarsest qualifying spacing. The study
measures discretisation error for this one pressure quantity.

## Thermal case and elastic screen

A uniform 60 K rise gives 12 × 10⁻⁶ × 60 × 1,200 = 0.864 mm axial
motion at the cut end. CalculiX gives 0.864 mm. The second static case
prescribes a steady rise of 60 K at the bore and 40 K outside. The rise
varies linearly through each wall. In the overlap it uses the smaller
normalised distance from either bore. Heat-transfer conditions are
not established.

The illustrative screen uses ASME VIII-2, 5-A, 5.2.2 and 5.5.6. Pressure
supplies the primary terms. The zero-to-loaded range includes the thermal
tensor at the same face. All six membrane components enter the screen.
Only the two tangential normal stresses contribute bending. The maximum
face von Mises value governs. The specified S = 120 MPa and S_PS = 360 MPa
are example inputs. Material allowables and full code compliance are
not established.

| Category | Location | Stress (MPa) | Limit (MPa) | Stress minus limit (MPa) |
|---|---|---:|---:|---:|
| Pm | Remote | 88.069 | S = 120 | −31.931 |
| PL | Crown | 129.670 | 1.5 S = 180 | −50.330 |
| PL + Pb | Crown | 143.557 | 1.5 S = 180 | −36.443 |
| PL + Pb + Q | Crown | 158.687 | S_PS = 360 | −201.313 |

All four values fall below the supplied limits. For comparison, the general
six-component decomposition gives maximum von Mises and Tresca pairs of
129.670 and 148.525 MPa for membrane, 144.140 and 155.413 MPa for membrane
plus bending, and 5.119 and 5.908 MPa for the residual. The general result
retains the radial and shear first moments omitted from the screen.

## Separate nozzle loads

Each external case clamps the distant shell ends and uses symmetry or
antisymmetry on each cut. Use `solve(directory, v, xyz, cells, external=("MT", 1e6))`
for a pure torque at the nozzle tip. The force components VL, Vc and P act
along x, y and z in N. ML, Mc and MT act about those axes in N mm.
Reflecting the quarter loads recovers each requested force and moment.
The cases use the tip centre as the moment origin.

For MT = 1,000,000 N mm alone, the same torque reaches the junction.
The [round-attachment calculation](https://kezareng.com/doc/wrc) for
WRC 537, 4.3.4 gives nominal shear magnitude MT/(2πr₀²t) =
6.366 MPa at r₀ = 50 mm. At x = 50 mm and y = 0 the solid model gives
mean xy shear of −5.230 MPa. Its magnitude is **1.136 MPa lower (17.84%)**.
The hand balance distributes torque uniformly around a ring. The open
bore, deformable neck and curved shell redistribute shear, and nodal
averaging spans the junction. A local agreement limit is not established.
