# 2-D forced-roll CFD of hull sections

Checks the Ikeda component prediction of roll damping with a 2-D Navier-Stokes calculation of the hull section.

## 1. What the case is

- **Sections.** Three generic sections of a 30 m beam, 5 m draught prismatic hull with KG 7 m and depth 9 m:
  - a box with sharp bilges;
  - a rounded bilge of radius 1.5 m;
  - a box with bilge keels. Each keel is a plate 0.45 m deep on the 45 deg bisector of the bilge, modelled with a thickness of one tenth of its depth.
- **Motion.** Forced harmonic roll of 10 deg about G, 2 m above the waterline, at the strip-theory natural period of the box (about 8.46 s full scale).
- **Scale.** 1:50 Froude model scale in fresh water, laminar (`roll_cfd_2d` docstring gives the reasons). The `kOmegaSST` option writes a turbulent setup.
- **Solver.** OpenFOAM v2312 (ESI) `interFoam`.
  - Mesh: blockMesh slab, then snappyHexMesh round an STL of the section, then extrudeMesh to one cell.
  - Mesh motion: the hull rolls by `solidBodyMotionDisplacement`. The interior follows by `displacementLaplacian` and the tank stays fixed.
  - The tank is long enough that reflected waves cannot return within the 8 simulated periods. Cells grow towards the ends.
- **Output.** The roll moment on the hull (forces function object, pressure and viscous parts) every step, plus four snapshots of the last period.
- **Damping.** Equivalent linear damping over cycles 3 to 8, in phase with roll velocity. It is reported as `B44_hat = B44' / (rho B^4 sqrt(g/B))`, which does not change with Froude scale, and compared with the Ikeda components for the same full-scale section.

## 2. How to run

```bash
# write the six cases and the Ikeda references only
PYTHONPATH=src python examples/hydrodynamics/roll_damping/cfd_2d/run_roll_cfd_2d.py --work /scratch/roll2d

# run them in sequence, 16 cores, each run limited to 2 hours of solver time
PYTHONPATH=src python examples/hydrodynamics/roll_damping/cfd_2d/run_roll_cfd_2d.py --work /scratch/roll2d --run --cores 16 --hours 2
```

- The cases need the OpenFOAM v2312 binaries (`interFoam`, `snappyHexMesh` and the others) and `mpirun`.
  - `Allrun` sources `/usr/lib/openfoam/openfoam2312/etc/bashrc`, or the file named in `FOAM_BASHRC`.
  - It stops with exit code 3 and a message if a binary is missing.
- Each case can also be run by hand with `bash <case>/Allrun` (environment `CORES`, `HOURS`).

## 3. Time box and status

- `interFoam` runs under `timeout <HOURS>h`.
- `results/STATUS` reads `completed`, `timed_out` (partial moment history kept), or `failed: <step>`.
- `results.json` reports each case as run or not run with its reason. A run that does not converge or hits the time box is reported as such; nothing is tuned to match.

## 4. What is deleted

After the run, `Allrun` performs these steps:

1. Copies `postProcessing/rollMoment/*/moment.dat` and `force.dat` to `results/`.
2. Reconstructs the four kept snapshot times and converts them to VTK in `results/snapshots/`.
3. Deletes `processor*`, every time directory except `0`, and the 3-D snappy slab mesh `mesh3d/constant/polyMesh`.

All geometry is generic; no vessel, client or project data.
