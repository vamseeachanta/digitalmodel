# Quarter nozzle and plate with a hole

Native agreement is **not established** until the Gmsh and CalculiX tests
run. These numerical screens implement step 8 of PR #5585. Classification
requires review and code acceptance is **not established**.

## Closed cylinder with a radial nozzle

`QuarterNozzle.build` takes the [existing geometry](../asset-integrity/calculix-nozzle-vessel.md)
in mm, a positive `Pressure` with units, the layer count and optional corner
splits. The mesh exposes zero-based C3D20R connectivity, restrained degrees
of freedom, four pressure face groups and three full-wall lines.
The default deck retains the two symmetry planes, one rigid-translation
restraint along z, pressure on both bores and tensile tractions at both cuts.
Only the pressure case enters this adapter.

For a remote thin cylinder under 1 MPa, mean radius 500 mm and wall thickness
10.000 mm, longitudinal force balance gives hoop stress
`1 × 500 / 10 = 50 MPa`. Closed-end balance gives axial stress
`1 × 500 / (2 × 10) = 25 MPa`. Plane-stress von Mises is
`sqrt(50² + 25² − 50 × 25) = 43.3013 MPa`.
The original example uses **bore** radius 500 mm, so its mean radius is
505 mm. At 2 MPa the remote targets are 101 MPa hoop and 50.5 MPa axial.
Only the line opposite the nozzle uses these targets.

`nozzle_study.run_pressure_study` applies the following project screens.

- Compare all three remote membrane quantities, including von Mises of the
  signed FE tensor, within 5% on each mesh.
- Add only an RF output request for equilibrium. CalculiX
  [nodal forces](https://www.feacluster.com/CalculiX/ccx_2.18/doc/ccx/node201.html)
  include applied loads and reactions. Sum each node once and take moments
  about the origin. Require opposing symmetry reactions and residual norms
  within 1% of the half-end thrust `p π a² / 2` and that thrust times the
  half-length, respectively. Here `a` is the bore radius.
- Refine globally through 2, 3 and 4 layers for crown hoop membrane stress.
  Reuse the last mesh and bisect the corner twice for junction membrane
  and maximum face membrane-plus-bending von Mises. Each quantity needs
  two successive changes within 5% and a convergent history. The stress
  scale is the applied pressure, with absolute tolerance 5% of that scale.
- Retain the edge maximum and its signed order separately. A rising
  divergent maximum has no finite extrapolated limit. The
  [straight lines](straight-scl.md) use averaged FRD nodal tensors.
  Integration-point recovery and general mesh quality qualification are
  **not established**.

## Uniaxial tension through a gross section

`components.plate_with_hole.run_hole_study` reuses the FEMChain quarter
plate at 100 MPa gross tension, hole diameter 20 mm and thickness 1.000 mm.
The [Kirsch solution](https://doc.comsol.com/6.3/doc/com.comsol.help.models.sme.kirsch_plate/kirsch_plate.html)
gives the infinite-plate transverse rim stress
`100 × (1 − 2 cos π) = 300 MPa`, hence `Kt = 300 / 100 = 3`.

Double the square side from 200 to 400 to 800 mm at fixed local sizing.
This changes width/diameter from 10 to 20 to 40 and moves the loaded end
away from the hole. As a study choice, reuse the example's 5% comparison
tolerance for both successive domain changes, relative to the larger
domain's Kt. Withhold the reference error until both changes qualify.
Compare the largest domain within 5% and retain the original 200 mm
regression. Independent mesh convergence for this plate is **not established**.

`run_hole_study` takes `rim_size_mm` and `element_order`. On C3D10
(CalculiX 2.21, Gmsh 5.0.0) Kt at the 2.5 mm rim is 3.056 / 2.994 / 2.980
at W/d = 10 / 20 / 40, and at the 1.25 mm rim 3.100 / 3.035 at W/d = 10 / 20
([receipt](../../validation/calculix-plate-width-ladder-1675.json)).
Widening 200 to 400 mm removes 0.065 of the 0.100 excess over Kirsch at the
converged rim mesh, so most of that excess comes from the finite square
domain, not from the rim read-out. Width and length change together, and a
published finite-width Kt is **not established** here.

## Reproduce

Run from the repository root. Native checks need Gmsh and ccx, including
the Gmsh Python module for the plate. Missing tools leave explicit skips.

```sh
PYTHONPATH=src python3.12 -m pytest -rs tests/solvers/fea tests/solvers/calculix tests/structural/mesh_machine
```
