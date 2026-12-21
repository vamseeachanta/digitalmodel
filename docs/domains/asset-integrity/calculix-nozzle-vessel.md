# Radial nozzle on a closed cylinder

**The sharp edge is singular in this elastic model.** At 2 MPa pressure
the maximum edge stress rises from 146.677 to 278.531 MPa as the local
spacing falls from 2.5000 to 0.3125 mm. On the junction line the membrane
and membrane plus bending stresses reach 145.414 and 193.403 MPa with
fine-grid GCI below 1%. Under torque, the local mean shear differs from
the nominal ring shear even as the shell transfers the full moment.

The remote hoop and axial membrane stresses differ from Lamé by
**+0.351% and −0.004%**. On the separate offset crown line, the last
two global meshes differ by **0.078 MPa (0.053%)** in hoop membrane stress.

## Reproduce the calculation

Run from the repository root with the project dependencies and the
`gmsh` and `ccx` executables available. The example used Python 3.12,
Gmsh 4.15.1 and CalculiX 2.21.

```sh
PYTHONPATH=src python3.12 examples/calculix/nozzle_vessel.py "${TMPDIR:?}/nozzle"
PYTHONPATH=src python3.12 -m examples.calculix.nozzle_corner "${TMPDIR:?}/corner" pressure
PYTHONPATH=src python3.12 -m examples.calculix.nozzle_corner "${TMPDIR:?}/corner" torsion
PYTHONPATH=src python3.12 -m pytest tests/solvers/calculix/test_{stress_linearization,nozzle_vessel,nozzle_corner}.py
```

Each case runs sequentially with one CalculiX thread and a 180 s
timeout per solve. Add `--n 2` to either corner command for a separate
six-level study on a coarser background mesh.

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

The crown stress classification line (SCL) runs from z = 500 to 510 mm
at x = 60 mm and y = 0, one shell wall thickness beyond the nozzle outside
radius. CalculiX reports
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

## Pressure at the sharp edge

The [corner study](../../../examples/calculix/nozzle_corner.py) starts with
the four-layer mesh. Each refinement bisects the intervals touching the
nozzle OD in the radial and vertical directions. The added layers continue
through the connected blocks. The angular and remote in-plane divisions
stay fixed. The local spacing h is the brick edge length at (50, 0, 510)
in mm. Angular midsides on the graded annuli follow their circles to
prevent chords crossing the thin strips.

The edge maximum covers the nodes where the two outside surfaces meet.
The other four quantities use **one fixed line** at x = 50, y = 0 from
z = 500 to 510 mm. The point value uses the full outer tensor. The residual
uses that tensor less the linearised outer tensor. M is the membrane and
M+B is the larger face value including all six bending components.
Each column uses von Mises after tensor operations.

| h (mm) | Bricks | Edge maximum | Point | Residual | M | M+B |
|---:|---:|---:|---:|---:|---:|---:|
| 2.5000 | 8,960 | 146.677 | 135.006 | 58.065 | 146.440 | 190.830 |
| 1.2500 | 11,440 | 174.814 | 154.563 | 93.795 | 146.001 | 191.986 |
| 0.6250 | 14,016 | 217.255 | 189.781 | 142.779 | 145.653 | 192.817 |
| 0.3125 | 16,688 | 278.531 | 246.590 | 210.497 | 145.414 | 193.403 |

Pressure of 2 MPa on the closed vessel. All stresses are in MPa.

For the finest three meshes, p = log₂(Δprevious / Δlast) with signed
changes in refinement order. For positive p the
[grid convergence index](https://www.grc.nasa.gov/www/wind/valid/tutorial/spatconv.html)
uses the correction Δlast/(2ᵖ − 1) and a factor of 1.25. Adding the
correction to the fine value gives the Richardson estimate.

| Quantity | p | Extrapolated (MPa) | Fine GCI |
|---|---:|---:|---:|
| Edge maximum | −0.530 | not established | not established |
| Point | −0.690 | not established | not established |
| Residual | −0.467 | not established | not established |
| M | 0.540 | 144.886 | 0.453% |
| M+B | 0.503 | 194.807 | 0.908% |

The final changes in M and M+B are −0.164% and +0.304%. Both changes
and both GCI estimates fall below the example's 1% target. The edge
maximum rises another 28.2%. Negative p precludes a finite Richardson
estimate or a meaningful GCI for any of the three peak measures.

The increasing point and residual increments indicate a singularity.
At this [270° re-entrant corner](https://mechanics.ju.se/SolidMechanics/FiniteElementAnalysis.html)
the elastic wedge solution admits a stress term proportional to distance
raised to −0.456. Its integral and first moment are finite. The wedge
exponent explains the trend. An exact exponent for this three-dimensional
junction is not established. A physical peak is not established without
the actual fillet geometry. The GCI estimates measure sensitivity to
these two directions of refinement only. The elastic screen below still
uses the offset crown line.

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

### What the torque comparison measures

For MT = 1,000,000 N mm alone, moment equilibrium of a uniform shear
around a ring gives MT = (2πr₀) t τ r₀. With the attachment outside radius
r₀ = 50 mm and shell thickness t = 10.000 mm this gives 20/π =
**6.366 MPa**, the [round attachment result](https://kezareng.com/doc/wrc)
of WRC 537, 4.3.4. This is a shear magnitude. The original FE value
of **−5.230 MPa** is the signed through-wall mean of xy at a single
azimuth (x = 50, y = 0). Its magnitude is 1.136 MPa or 17.84% lower.

For positive torque both cuts use antisymmetry. Each plane permits only
motion normal to it, subject to any other restraints.
The reflected tangential loads (−y, x, 0) times a common scale and the
nodal weights give zero net force and MT about z. Each quarter supplies
250,000 N mm. Two separate changes to the original four-layer case check
the sensitivity of local xy shear.

| End restraint | Tip nodes carrying torque | Mean xy (MPa) |
|---|---|---:|
| Clamped | Whole annulus | −5.230229 |
| Free axially, fixed transversely | Whole annulus | −5.206147 |
| Clamped | Outer rim only | −5.230230 |

Releasing the axial restraint changes the magnitude by 0.024 MPa.
Moving the torque to the rim changes it by less than 0.00001 MPa.
Neither accounts for the 1.136 MPa difference.

To check transmission independently, cut the shell on a vertical cylinder
of radius R about the nozzle. With c = cos θ and s = sin θ, the tangential
traction on its outer normal is (σyy − σxx)sc + σxy(c² − s²).
The resisting moment is −R² times its integral over z and θ. The
trapezoidal rule uses the actual height of the curved wall at each
of 17 rays, then reflects the quarter. The ring shear below divides
the magnitude of the recovered moment at R = 50 mm by 2πr₀²t.
The cut at R = 60 mm avoids the sharp edge.

| h (mm) | Local xy (MPa) | Ring shear (MPa) | Torque at 50 mm | Torque at 60 mm |
|---:|---:|---:|---:|---:|
| 2.5000 | −5.230 | 5.949 | 93.45% | 100.24% |
| 1.2500 | −5.406 | 6.110 | 95.97% | 100.25% |
| 0.6250 | −5.517 | 6.211 | 97.57% | 100.25% |
| 0.3125 | −5.587 | 6.276 | 98.58% | 100.25% |

Recovered moments as percentages of applied MT, clamped ends and
whole-annulus loading. These are integrals of extrapolated nodal stresses,
so exact equilibrium is not enforced in the recovery.

On the original mesh, **0.417 MPa** of the gap is between the nominal
value and the recovered ring shear. The other **0.719 MPa** is between
the ring and one local mean. Refinement reduces the first difference.
The second persists because the solid transfers shear nonuniformly around
the opening. The outer cut confirms torque transmission throughout.

On the finest mesh the local magnitude is **0.779 MPa (12.23%) below**
the nominal value. Only 0.090 MPa separates the recovered ring shear
from nominal. The local shear has p = 0.658 and an extrapolated value
of −5.709 MPa. Its **2.724% GCI exceeds the 1% target**. Local mesh
independence and a local agreement limit are not established. The
comparison gives no basis for rescaling the applied torque.

As a sensitivity check the separate `--n 2` series halves the spacing
from 5 to 0.15625 mm with eight angular sectors per quarter. Its edge
maximum grows from 129.794 to 368.251 MPa while M and M+B finish at
145.568 and 194.768 MPa. It recovers 100.17% of MT at the junction
with a local xy mean of −5.691 MPa. This series has different background
and angular resolution and is excluded from the four-level GCI.

## Figures and pressure fatigue screen

![Component and separate loads](nozzle-component.svg)

![Saved pressure refinement](nozzle-pressure.svg)

![Saved torque recovery](nozzle-torsion.svg)

Regenerate the small figures with `python -m examples.calculix.nozzle_figures`
and `python -m examples.calculix.nozzle_schematics`. For wrapped mesh sections,
pass four saved coarse-to-fine decks to `--mesh-decks`; no synthetic mesh is substituted.
The large mesh SVG and duplicate HTML report are omitted.

## Pressure cycling at the junction

The illustrative fatigue screen gives **201,656
cycles** for an assumed pressure cycle from 0 to 2 MPa and back to 0.
Pressure and cap tractions vary together, with no torque or thermal load.
The unloaded tensor is zero, so the von Mises stress of the tensor change
equals the loaded value at each face. The larger linearised face value
in the 0.3125 mm row above gives the full range Δσ = 193.403 MPa.
The singular edge maximum and the offset crown stresses are excluded.

The [example](../../../examples/calculix/nozzle_fatigue.py) reads that
table and calls [`get_library_curve("DNV-RP-C203:D:air").cycles`](../../../src/digitalmodel/fatigue/sn_library.py).
Run from the repository root with the fatigue dependencies, without a solver.

```sh
PYTHONPATH=src python3.12 -m examples.calculix.nozzle_fatigue
PYTHONPATH=src python3.12 -m pytest tests/solvers/calculix/test_nozzle_fatigue.py
```

Class D in air is an illustrative welded steel comparison. The
[public digitalmodel parameters](../../../src/digitalmodel/fatigue/c203_sn_tables.py)
cite DNV-RP-C203 (October 2011), Table 2-1. The same D coefficients appear
in the [public 2014 table](https://wiki.unece.org/download/attachments/26902968/R55_11_03-C203_DNVGL-RP-0005_2014-06.pdf#page=21).
All three ranges exceed the 52.63 MPa knee. By hand, N = 10^12.164 / Δσ³
= 1.45881426 × 10¹² / 7,234,185.14 = 201,655.64 cycles at the saved range.
Miner damage for one cycle is 1/N. Scaling the range by f scales this
damage by f³ and divides N by f³.

| Range factor | Δσ (MPa) | S-N cycles N | Damage per cycle |
|---:|---:|---:|---:|
| 0.90 | 174.0627 | 276,620 | 3.6151 × 10⁻⁶ |
| 1.00 | 193.4030 | 201,656 | 4.9589 × 10⁻⁶ |
| 1.10 | 212.7433 | 151,507 | 6.6004 × 10⁻⁶ |

The ±10% variation tests sensitivity to the range. It is independent of
the mesh GCI. A 10% increase raises damage per cycle by 33.1%.

The linearised equivalent range is a proxy. A weld hot-spot stress and
the applicable detail class are not established without the weld profile,
orientation and fabrication details. No weld strength reduction factor is applied (implicit factor 1.0).
This is not a qualified weld assessment; see issue #5621. The input is
full stress range, not amplitude. The calculation applies no additional
stress concentration, thickness or design factor. Service damage, life in
years and code compliance are not established. They require the material,
environment, load history and governing design criteria.
