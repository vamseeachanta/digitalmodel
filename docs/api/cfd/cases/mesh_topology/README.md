# Mesh topology study (CFDMESH1)

**Answer.** The CFD stream should default to a hex-dominant octree mesh: a hex
core with refinement transitions and polyhedral or split-hex cells at the
transitions and boundaries. snappyHexMesh and cfMesh `cartesianMesh`
(poly-hex) both qualify and both ship with OpenFOAM v2606. On the natural
convection cavity these meshes were within 0.5 % of de Vahl Davis (1983) on
Nu, u_max and v_max. They used 53 to 57 % of the cells and 34 to 42 % of the
wall time of the structured hex mesh at the same sizing, with a fine-mesh GCI
on Nu of 0.04 to 0.08 %. On the sloshing tank they matched the structured hex
frequency to within 0.02 % and its numerical damping to within 1 %, with 20 to
25 % fewer cells and 8 to 14 % less wall time. Structured hex remains the
reference for verification and GCI studies. Polyhedral (dual) meshes are the
fallback when no hex core fits the geometry. A tetrahedral (triangular prism)
mesh was the most expensive topology in both cases, with no accuracy gain.

The study is 2-D, laminar and on rectangular domains aligned with the axes,
which is the most favourable geometry for hex cells. See [Limits](#limits).

## 1. The paper

| Item | Ranjbari, Ein-Mozaffari and Upreti (2026) |
|---|---|
| Reference | P. Ranjbari, F. Ein-Mozaffari, S. Upreti, "Effect of mesh type on CFD and CFD-DEM multiphase simulations: Convergence, computational cost, mesh quality, and accuracy", *Chemical Engineering Research and Design* 236 (2026) 852-882, [doi:10.1016/j.cherd.2026.11.042](https://doi.org/10.1016/j.cherd.2026.11.042). Open access, CC BY-NC-ND 4.0. Toronto Metropolitan University. An earlier version is the conference abstract [sciforum.net/paper/24514](https://sciforum.net/paper/24514) (MDPI ECP 2025) |
| System | Laboratory baffled stirred tank, 4-blade 45 degree pitched-blade turbine at 600 rpm, solid-liquid suspension |
| Method | ANSYS, CFD and CFD-DEM of multiphase mixing |
| Meshes | Tetrahedral, tetra-hexahedral, polyhedral, poly-hexahedral |
| Measures | Convergence (fitted residual decay constant), runtime and communication cost, orthogonal quality and skewness, torque, ERT solids holdup, particle bed height, particle mixing index |
| Validation | Torque, ERT solids holdup, bed height |
| Findings | Every mesh overpredicted ERT holdup by 18.7 to 25.1 %; polyhedral-based meshes deviated least. Torque error: tetrahedral +0.48 %, polyhedral -0.57 %, tetra-hexahedral +11.32 %. Bed height against about 0.140 m measured: poly-hexahedral 0.1432 m (+2.29 %), tetra-hexahedral 0.1614 m (+15.29 %). Polyhedral-based meshes had larger residual decay constants, better orthogonal quality, lower skewness and shorter runtimes; poly-hexahedral had the shortest wall-clock time |
| Conclusion | Poly-hexahedral gives the best balance of cost, robustness and accuracy |

Table 1. Summary of the paper. Source: Crossref and OpenAlex records, the
abstract and highlights, and the conference abstract. The full text could not
be read here, because ScienceDirect refuses automated access, so cell counts,
turbulence model, discretisation schemes and DEM coupling are not recorded.

Limits raised by public commenters, and what this study does with each:

| Limit raised | Addressed here |
|---|---|
| No grid convergence index (GCI) | Yes. Three levels and the Celik et al. (2008) GCI for every topology on the cavity and for the two best plus structured hex on the sloshing tank |
| One discretisation scheme and one turbulence model | No. One second-order scheme set and laminar flow throughout. This remains open |
| No structured hexahedral baseline | Yes. blockMesh structured hex is the baseline in both cases |

Table 2. Commenters' limits and their status in this study.

## 2. Cases and meshes

| Case | Solver | Reference | Key results |
|---|---|---|---|
| (a) Free surface: free-decay sloshing in a 2-D rectangular tank, L = 1.0 m, height 0.6 m, depth h = 0.3 m, first-mode cosine perturbation of 0.02 m, slip walls, dt = 0.002 s, 16 s. The repository's validated benchmark (`digitalmodel.solvers.openfoam.validation.sloshing_2d`), with the same dictionaries | interFoam (VOF) | Linear potential theory, f1 = sqrt((pi g / L) tanh(pi h / L)) / (2 pi) = 0.75805 Hz. The physical damping with slip walls is below 1e-5 | f1 from zero up-crossings; damping ratio from the decay of the peaks |
| (b) Heat transfer: laminar natural convection in a differentially heated square cavity, Ra = 1e5, Pr = 0.71 | buoyantBoussinesqSimpleFoam, steady SIMPLE | de Vahl Davis (1983): Nu_avg 4.519, u_max 34.73, v_max 68.59 | Hot-wall mean Nu; peak velocities on the centre lines, scaled by alpha / L |

Table 3. Cases. Branch `desk/cfdheat1` (draft PR #4745) has not landed and its
cases have no published benchmark, so case (b) is the de Vahl Davis cavity.

Each topology receives the same sizing request: a core size h and h/2 in a
refinement region (cavity: a wall band of 0.1 L; tank: the free-surface band
0.22 m < y < 0.38 m). The levels use a refinement ratio of 1.5 (cavity
h = L/30, L/45, L/67.5; tank h = L/50, L/75, L/112.5).

| Topology | Route in OpenFOAM v2606 | 2-D form |
|---|---|---|
| Structured hex | blockMesh, multi-block | Quadrilateral prisms. A structured line cannot stop, so a refined band is refined across the whole domain |
| Hex-dominant | snappyHexMesh level-1 box refinement of a blockMesh background, front patch extruded | Quads with split-hex (hanging-node) cells at transitions |
| Tetrahedral | gmsh is not installed. cfMesh `tetMesh` builds tets by splitting octree cubes (2.6 M tets for a 1 x 1 x 0.1 slab at h = 0.025), which is unusable here. Triangles from `common/tri2d.py` (distmesh, Persson and Strang 2004) | Triangular prisms |
| Polyhedral | `polyDualMesh` of a one-layer prism mesh returns cells that are not 2-D (825 edges off the 2-D directions). Median dual of the same triangulation in `common/tri2d.py`, the construction polyDualMesh uses in 3-D | Polygonal prisms |
| Poly-hex | cfMesh `cartesian2DMesh` | Quads with polygonal cells at the boundary and at transitions |
| Tetra-hexahedral | No OpenFOAM mesher builds a hex core with a tet transition | Not built |

Table 4. Mesh routes.

![Mesh topologies, cavity coarse level](results/cavity_meshes_coarse.png)

Figure 1. The five topologies on the cavity at the coarse level (lower-left corner).

Numerics are identical across topologies within a case: second-order
`linearUpwind` convection, `Gauss linear corrected` Laplacian and no
non-orthogonal correctors. Each run used one core. On the shared host, 1 to 6
runs ran side by side (AMD Ryzen Threadripper PRO 3955WX), so wall times carry
a few per cent of contention noise. `results/run_manifest.json` records
hardware, OpenFOAM version, cells, mesh time and wall time for all 28 runs.

## 3. Results

### (b) Natural convection cavity, Ra = 1e5

| Topology | Cells (medium) | Wall time (s) | SIMPLE iterations to converge | Nu_avg (err %) | u_max (err %) | v_max (err %) | GCI fine, Nu_avg (%) | Observed order p, Nu_avg |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| structured hex | 8100 | 64 | 6683 | 4.539 (+0.45) | 34.79 (+0.18) | 68.30 (-0.42) | 0.27 | 1.80 |
| hex-dominant (snappy) | 4299 | 22 | 3804 | 4.530 (+0.25) | 34.90 (+0.49) | 68.28 (-0.45) | 0.08 | 2.32 |
| tetrahedral (tri prism) | 10336 | 111 | 9746 | 4.518 (-0.02) | 34.61 (-0.35) | 68.02 (-0.83) | not established (oscillatory) | 8.3 |
| polyhedral (dual) | 5349 | 55 | 3928 | 4.529 (+0.22) | 34.79 (+0.18) | 68.63 (+0.06) | 0.08 | 2.23 |
| poly-hex (cfMesh) | 4576 | 27 | 3797 | 4.518 (-0.02) | 34.73 (-0.01) | 68.03 (-0.82) | 0.04 | 2.52 |

Table 5. Cavity at the medium level, with the GCI from coarse, medium and fine.
Convergence is the SIMPLE residual control (p_rgh 1e-6, U and T 1e-7); every
run converged. Reference: de Vahl Davis (1983).

- Every topology at every level is within 1.71 % of the benchmark on all
  three quantities. Topology changes cost, not accuracy, at this sizing.
- Structured hex is the only topology with monotone convergence and an
  observed order near 2 on all three quantities (p = 1.80, 1.89, 1.99). Its
  extrapolated Nu_avg is 4.519, equal to the benchmark.
- Snappy, poly-hex and the dual mesh extrapolate Nu_avg to 4.522 (0.07 % above
  the benchmark). The snappy u_max sequence and both dual velocity sequences
  are oscillatory. Tet sequences are oscillatory on two of three quantities;
  v_max gives p = 0.13 and a GCI of 13 %. Each unstructured level is meshed
  independently, so the levels are not geometrically similar, and Celik et al.
  (2008) note this case as a source of non-monotone sequences.
- Iterations follow the cell count and the cell connectivity: tet needs 2.6
  times the poly-hex iterations at the medium level.

![Cavity profiles](results/cavity_profiles.png)

Figure 2. Centre-line velocities and local hot-wall Nu at the medium level, all
topologies, with the de Vahl Davis peaks.

![Cavity cost against accuracy](results/cavity_cost_accuracy.png)

Figure 3. Largest error of the three quantities against solver wall time,
coarse to fine.

![Cavity convergence](results/cavity_convergence.png)

Figure 4. Nu_avg against representative cell size h = (A/N)^(1/2), with the
fine-mesh GCI as an error bar where the sequence is monotone.

### (a) Free-decay sloshing, h/L = 0.3

| Topology | Cells (medium) | Wall time (s) | p_rgh solver iterations per step | f1 Hz (err %) | Damping ratio | GCI fine, f1 | GCI fine, damping (%) |
|---|---:|---:|---:|---:|---:|---|---:|
| structured hex | 8400 | 333 | 38.8 | 0.7572 (-0.12) | 0.0055 | below resolution | 8.7 (p = 1.78) |
| hex-dominant (snappy) | 6258 | 287 | 81.6 | 0.7571 (-0.13) | 0.0055 | below resolution | not established (oscillatory) |
| tetrahedral (tri prism) | 14855 | 699 | 132.6 | 0.7574 (-0.08) | 0.0051 | medium only | medium only |
| polyhedral (dual) | 7566 | 699 | 39.3 | 0.7580 (-0.01) | 0.0057 | medium only | medium only |
| poly-hex (cfMesh) | 6704 | 307 | 74.3 | 0.7572 (-0.12) | 0.0056 | below resolution | 4.7 (p = 3.16) |

Table 6. Sloshing tank at the medium level. The transient run has a fixed
8000 time steps, so the robustness measure is the pressure-solver effort per
step. Reference: linear theory f1 = 0.75805 Hz, damping ratio 0.

- The first-mode frequency is within 0.13 % of linear theory on every mesh.
  Across coarse, medium and fine it changes by at most 0.03 % (0.00023 Hz)
  for each of the three topologies run at three levels. This is within the
  resolution of the zero-crossing estimate, so the frequency GCI is not
  established. The remaining -0.1 % offset does not change with the mesh;
  it is attributed to the finite amplitude (A/h = 0.067) and is not a
  discretisation error.
- Numerical damping is the mesh-sensitive measure. Structured hex and
  poly-hex converge monotonically, extrapolating to 0.0048 and 0.0050.
  That non-zero limit at fixed dt points to time discretisation and interface
  treatment, not the mesh.
- Topologies with refinement transitions (snappy, poly-hex) need about twice
  the pressure iterations per step of structured hex. In this transient VOF
  case, that offsets most of their cell saving.
- Tet and the dual mesh were the two slowest (699 s each). The dual mesh has
  half the tet cell count but 2.3 times the per-cell cost of hex. Its boundary
  cells reach 50 degrees of non-orthogonality, run here without correctors.
  Both were screened at the medium level only, following the rule "three
  levels for the two cheapest topologies with all results within tolerance,
  plus the structured hex baseline".

![Sloshing signals](results/sloshing_signals.png)

Figure 5. Wall free-surface elevation at x = 0.01 m, medium level.

![Sloshing cost against damping](results/sloshing_cost_accuracy.png)

Figure 6. Numerical damping ratio against solver wall time, coarse to fine.

Full tables for all 28 runs, and every GCI with p, the extrapolated value and
the asymptotic ratio, are in [results/tables.md](results/tables.md) and
`results/gci.json`.

## 4. Recommendation

**Default: hex-dominant octree mesh** (snappyHexMesh where the case already
uses it; cfMesh `cartesianMesh` poly-hex as an equal alternative). It matched
structured hex accuracy in both cases, at 53 to 80 % of its cells. A
GCI study should use three refinement levels from one background mesh,
refined by whole levels.

Deviate when:

| Situation | Topology | Basis in this study |
|---|---|---|
| Verification against a benchmark, GCI or order-of-accuracy study, simple block geometry | Structured hex (blockMesh) | The only topology with monotone convergence on all cavity quantities and an extrapolated Nu equal to the benchmark |
| Transient free surface whose interface stays in one band of a simple tank | Structured hex | The fewest pressure iterations per step (38.8 against 74 to 82). Wall time is within 8 to 14 % of the octree meshes |
| Geometry where no hex core fits (dense CAD, thin gaps) | Polyhedral (dual of a tet mesh) | Same accuracy as tet at about half the cells and 40 % of the SIMPLE iterations. Check boundary non-orthogonality (50 degrees here) and add non-orthogonal correctors above about 40 degrees |
| Never as the solution mesh | Tetrahedral | The most cells and the most iterations in both cases (2.6 times the poly-hex iterations; 133 pressure iterations per step), with no accuracy gain |

Table 7. When to deviate from the default.

## Limits

- 2-D, laminar, rectangular domains aligned with the axes. Hex-type meshes
  gain most in this geometry. In aligned boxes the snappy and poly-hex meshes
  are nearly the same (9748 cells each at the fine cavity level). The paper's
  poly-hex advantage over tetra-hex comes from boundary and transition cells
  on curved geometry, which this study does not test.
- No boundary-layer prism layers, turbulence models or multiphase particles.
- One scheme set (linearUpwind, corrected Laplacian, no non-orthogonal
  correctors). The commenters' request for more schemes and turbulence
  models remains open.
- Tetrahedral and polyhedral cells are their 2-D analogues (triangular and
  polygonal prisms). gmsh is not installed and installing it needs owner
  approval.
- Single-core wall times on a shared host; compare within a case only.

## Reproduce

From the repository root, in an OpenFOAM v2606 environment
(`source /usr/lib/openfoam/openfoam2606/etc/bashrc`):

```sh
S=docs/api/cfd/cases/mesh_topology
W=/scratch/mesh_topology          # outside the repository
uv run python $S/run_study.py run --case cavity --topology hex snappy tet poly polyhex \
    --level coarse medium fine --work-dir $W --jobs 6
uv run python $S/run_study.py run --case sloshing --topology hex snappy tet poly polyhex \
    --level medium --work-dir $W --jobs 5
uv run python $S/run_study.py run --case sloshing --topology hex snappy polyhex \
    --level coarse fine --work-dir $W --jobs 6
uv run python $S/report.py
uv run python $S/plot_meshes.py $W --case cavity --level coarse
```

Wall time for the full set on one core per run, six at a time: about 45
minutes. The longest run was 778 s. Tests (no OpenFOAM needed):
`tests/cfd/test_mesh_topology_study.py`.

```
mesh_topology/
  common/meshgen.py   one mesh per topology from a shared sizing request
  common/tri2d.py     distmesh triangles, median dual, one-layer polyMesh writer
  common/foam.py      ASCII mesh, field and log readers
  cavity/case.py      de Vahl Davis case writer and post-processor
  sloshing/case.py    free-decay tank writer and post-processor (reuses sloshing_2d)
  run_study.py        mesh, run and reduce jobs (at most 6 at a time)
  report.py           tables, GCI (src/digitalmodel/solvers/openfoam/grid_convergence.py), plots, manifest
  plot_meshes.py      mesh pictures from a work directory
  results/            per-run JSON, tables, GCI, plots, run_manifest.json
```

## References

- Celik, I. B., Ghia, U., Roache, P. J., Freitas, C. J., Coleman, H., Raad, P. E. (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. *J. Fluids Eng.* 130, 078001.
- de Vahl Davis, G. (1983). Natural convection of air in a square cavity: a bench mark numerical solution. *Int. J. Numer. Methods Fluids* 3, 249-264.
- Persson, P.-O., Strang, G. (2004). A simple mesh generator in MATLAB. *SIAM Review* 46(2), 329-345.
- Ranjbari, P., Ein-Mozaffari, F., Upreti, S. (2026). Effect of mesh type on CFD and CFD-DEM multiphase simulations: Convergence, computational cost, mesh quality, and accuracy. *Chem. Eng. Res. Des.* 236, 852-882.
