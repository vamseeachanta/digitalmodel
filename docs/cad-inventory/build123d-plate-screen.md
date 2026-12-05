# build123d plate capability screen (issue #1786, first slice)

Scope: one deterministic capability screen for one tool (build123d) on one
synthetic part. This slice ranks no CAD library and does not score the five
axes of the #1786 protocol.

## Part and independent expectation

| Quantity | Value |
|---|---|
| Plate length (x) | 100.000 mm |
| Plate width (y) | 60.000 mm |
| Plate thickness (z) | 10.000 mm |
| Through-hole diameter | 20.000 mm |
| Hole axis position (x, y) | 30.000 mm, 30.000 mm |
| Closed-form volume | 60000 - 1000*pi = 56858.407 mm3 |
| Closed-form centroid | (51.105, 30.000, 5.000) mm |
| Solid count | 1 |

Table 1: Synthetic plate (corner at the origin) and closed-form expectation.
These are synthetic screen dimensions, not a design case.

The centroid is the volume-weighted difference of the block centroid
(50, 30, 5) mm and the cylinder centroid (30, 30, 5) mm.

## Method

1. `scripts/cad/build123d_plate_screen.py` records the interpreter, OS and the
   installed versions of `build123d` and `cadquery-ocp`.
2. If either package is absent, the run stops with status `not_run`; no
   capability is claimed.
3. Otherwise build123d builds the plate (block minus a cylinder twice the
   plate thickness) and writes STEP in mm.
4. OCP reads the STEP back in mm. The screen then checks B-rep validity with
   `BRepCheck_Analyzer`, counts solids and integrates volume and centre of
   mass with `BRepGProp`.
5. Pass requires all four checks: valid B-rep, one solid, volume relative
   error at most 1.0e-6, and centroid error at most 1.0e-4 mm on each axis.

The tolerances are screen thresholds, not values from a code. Plane and
cylinder faces are exact analytic surfaces in B-rep and STEP, so the
integration is expected to meet them by a wide margin. A wider tolerance
would need a stated reason.

STEP write time and readback time are recorded separately. No meshing or
solve takes place.

Packages for a run are listed in `scripts/cad/requirements-build123d-screen.txt`
and shall be installed in a separate environment.

## Status

| Item | Result |
|---|---|
| Runtime recorded | CPython 3.12.13, Windows Server 2025, AMD64 |
| build123d | not installed |
| cadquery-ocp | not installed |
| Screen status | `not_run`; build123d capability not established |

Table 2: Result of the run when this report was written.

The build123d capability is not established. The run needs an environment
with build123d and cadquery-ocp, and none was available. The kernel test
`test_kernel_screen_matches_closed_form` skips when these packages are
absent. A skipped test is not evidence of readiness.

## Deferred (unchanged from the issue protocol)

- The three protocol parts: flange with bolt pattern, swept pipe bend and
  lofted transition. No nominal dimensions are specified for them.
- CadQuery, ReplicAD and OpenPythonSCAD trials, and scoring on all five axes.
- Intentional-failure scoring, gmsh mesh-quality study, and the
  first-attempt-validity code-generation benchmark.
- Any adopt/adopt-two/adopt-none recommendation. The "Adopt" entry for
  build123d in `oss-and-ai-leverage-research.md` remains unsupported by
  measurement until a screen run passes.
