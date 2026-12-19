# CFD road map

Four tracks feed the CFD stream: free surface and sloshing, roll damping and
hull hydrodynamics, wind and offshore loads, and heat transfer. Free surface
and sloshing is the most mature track: verified, with a validation campaign
done. The other tracks are verified on canonical cases (cylinder, flat plate,
airfoil, MacCamy-Fuchs). Heat transfer now has four first cases. Each case
has a hand calculation or published comparator. None is a full validation
against measurements yet.

Status as of 16 Dec 2026. Verification compares against analytical or
benchmark values. Validation compares against measurements.

```mermaid
flowchart LR
    OF["OpenFOAM, newest OpenCFD release<br/>resolved at run time, recorded per run"]
    OF --> FS["Free surface and sloshing"]
    OF --> HH["Roll damping and hull hydrodynamics"]
    OF --> WL["Wind and offshore loads"]
    OF --> HT["Heat transfer"]
    FS --> FS1["dam break, wave tank, Kleefsman,<br/>tank sloshing, SPHERIC Test 10"]
    HH --> HH1["heave decay, wave-excited body, RAO,<br/>KCS resistance gate, roll screening"]
    WL --> WL1["flat plates, cylinder Re 100,<br/>NACA0012, MacCamy-Fuchs"]
    HT --> HT1["engine room (ISO 8861)"]
    HT --> HT2["data center pod (ASHRAE TC 9.9)"]
    HT --> HT3["GPU cold plate (CHT)"]
    HT --> HT4["subsea vessel (Project Natick)"]
    FS1 --> A["Articles and client studies"]
    HH1 --> A
    WL1 --> A
    HT1 --> A
    HT2 --> A
    HT3 --> A
    HT4 --> A
```

| Track | What exists now | Validation case | Solver | Hardware | Status | Next step | Articles it feeds |
|---|---|---|---|---|---|---|---|
| Free surface and sloshing | `docs/api/cfd/` dam break, wave tank, Kleefsman impact, tank sloshing study, dual-tank study; `scripts/cfd/run_sloshing_*.py`, `run_spheric_test10.py` | Martin and Moyce dam break; Kleefsman (MARIN) green water; SPHERIC Test 10 sloshing pressure | interFoam (VOF), waveModels | 8-thread workstation, 6 ranks | Verified and validated (sloshing frequency within 0.30 %, SPHERIC peak within 2 sigma) | 3-D tank benchmark convergence; LNG-type tank fills | Ballast and LNG tank sloshing; green water on deck |
| Roll damping and hull hydrodynamics | Floating-body heave decay, wave-excited body (overset), heave RAO against capytaine, free-decay damping, generic hull roll screening; KCS calm-water step 1 gate (`scripts/cfd/readback_kcs_step1.py`); `src/digitalmodel/hydrodynamics/roll_damping_*.py` | Tokyo 2015 KCS Case 2.1 (gate prepared, 0 runs); capytaine BEM for RAO | interFoam + sixDoF, overInterDyMFoam | GPU or Grace-class host planned for hull cases | Verified on simple bodies; hull resistance not yet run | KCS coarse run through the step 1 gate; forced-roll damping of a hull section against Ikeda | Roll damping without model tests; resistance CFD with a QA gate |
| Wind and offshore loads | Flat plate (laminar, turbulent), cylinder Re 100, NACA0012 polar, MacCamy-Fuchs wave load on a monopile | Williamson cylinder; NACA0012 experiment; MacCamy-Fuchs diffraction | simpleFoam, pimpleFoam, interFoam + forces | 8-thread workstation | Verified | Wind load on a topside block against published wind-tunnel coefficients (#1175 to #1177) | Wind loads on offshore topsides; monopile wave loads |
| Heat transfer: engine rooms | `docs/api/cfd/cases/heat_transfer/engine_room` (this change) | ISO 8861 hand calculation (air flow, 12.5 K rise) | buoyantSimpleFoam, radiation off | 8-thread workstation, 6 ranks, 15 min | First case run; bulk rise within 16 % of the energy balance | fvDOM radiation check (attempted, diverged); platforms, casing and real supply ducting | Engine room ventilation: ISO 8861 against CFD |
| Heat transfer: data centers | `docs/api/cfd/cases/heat_transfer/datacenter_row` (this change) | Energy balance; ASHRAE TC 9.9 ranges; RCI and RTI | buoyantSimpleFoam | 8-thread workstation, 6 ranks, 4.5 min per run | Three runs: 40 kW (supply ratio 1.1 and 1.3), 100 kW with 80 % liquid; return temperature within 4.2 % | Containment and in-row cooler variants; rear-door heat exchanger | Cooling AI racks: air limits and liquid share |
| Heat transfer: chips | `docs/api/cfd/cases/heat_transfer/gpu_cold_plate` (this change) | Thermal resistance network (Shah and London, Lee et al. spreading) | chtMultiRegionSimpleFoam | 8-thread workstation, 6 ranks, 3.3 min | First case run (700 W); R_ja within 1.7 %, pressure drop -17 % | Channel mesh study; production fin pitch and manifold; vendor cold plate curve as validation | GPU cold plates: hand calculation against CHT |
| Heat transfer: subsea | `docs/api/cfd/cases/heat_transfer/natick_vessel` and `src/digitalmodel/thermal/natick.py` (this change) | Project Natick Phase 2 published figures | buoyantSimpleFoam, axisymmetric wedge | 8-thread workstation, 4 ranks, about 75 min (transient) | 1-D network and axisymmetric hull and wake case run; internal data not public | 3-D cross-flow case with seabed and discharge plume | Undersea data centers: what Natick showed |
| Meshing (cross-cutting) | `docs/api/cfd/cases/mesh_topology` (CFDMESH1): structured hex, hex-dominant (snappyHexMesh), triangular and polygonal prisms (2-D tet and poly analogues), poly-hex (cfMesh) on two cases, 28 runs | de Vahl Davis (1983) cavity, Ra = 1e5; linear sloshing theory, h/L = 0.3; Celik et al. (2008) GCI | blockMesh, snappyHexMesh, cfMesh cartesian2DMesh; buoyantBoussinesqSimpleFoam, interFoam | 8-thread workstation, 1 core per run, up to 6 at a time, 13 min longest | Verified in 2-D: all topologies within 1.71 % of the cavity benchmark and 0.13 % of the sloshing frequency; hex-dominant at 53 to 80 % of the structured hex cells | 3-D curved geometry (cylinder or hull section) with prism layers and a turbulence model; scheme sensitivity | Mesh topology for offshore CFD: what the poly-hex paper does and does not show |

Table 1. CFD tracks, evidence in the repository, and next steps.

## Meshing policy

Basis: `docs/api/cfd/cases/mesh_topology/README.md` (CFDMESH1, 16 Dec 2026),
which repeats the Ranjbari, Ein-Mozaffari and Upreti (2026, CHERD 236,
852-882) topology comparison in OpenFOAM v2606 with a GCI and a structured
hex baseline.

- Default: hex-dominant octree mesh (snappyHexMesh where the case already
  uses it; cfMesh `cartesianMesh` poly-hex as an equal alternative).
- Structured hex (blockMesh) for verification, benchmark and GCI studies on
  block geometry, and for transient free-surface cases in simple tanks.
- Polyhedral (dual of a tet mesh) when no hex core fits the geometry; check
  boundary non-orthogonality and add non-orthogonal correctors above about
  40 degrees.
- Tetrahedral cells are not used as a solution mesh.
- A GCI study uses three levels refined by whole levels from one background
  mesh. Independently re-meshed unstructured levels gave non-monotone
  sequences.
- Open: 3-D curved geometry with prism layers, turbulence models and scheme
  sensitivity.

This section and the Meshing row depend on branch `desk/cfdheat1` (draft
PR #4745), which adds this road map. The meshing branch is stacked on it and
should merge after it.

## OpenFOAM version policy

- The newest installed OpenCFD (openfoam.com) release is used. It is
  resolved at run time by `docs/api/cfd/cases/heat_transfer/common/openfoam_env.sh`,
  which picks the highest `openfoamNNNN` under `/usr/lib/openfoam`.
  `DM_OPENFOAM_DIR` pins a run when a comparison needs a fixed release.
- Each run records the release, install path, CPU, MPI ranks, mesh size and
  wall time in `run_manifest.json`, written by `common/run_manifest.py`.
- Older cases (the solve-host chain in `scripts/cfd/`) were run under v2312.
  They are re-run under the current release only when a result is reused.
- Case setup, scripts, sampled data, plots and manifests are committed.
  Time directories and meshes are not committed.

## Shared-host limits

The workstation is shared with other users. A job uses at most 6 MPI ranks
and should finish in under about 2 hours of wall time. Cases larger than
that go to the GPU or Grace-class host when it is available.
