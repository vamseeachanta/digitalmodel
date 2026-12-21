# Parametric hull generator

`digitalmodel.naval_architecture.parametric_hull_generator` produces closed hull
surfaces for CFD case set-up and hydrostatics. Each hull is scaled to a requested
length between perpendiculars `L`, beam `B` and draught `T`. The generator writes a
binary STL and an offsets table. It reuses the existing Wigley fixture mesh
(`hull_fixtures.wigley_mesh`), the KCS workshop-grid tessellation (`kcs_geometry`) and
the mesh hydrostatics adapter (`mesh_hydrostatics`). It does not add a third copy of
either geometry.

```python
from digitalmodel.naval_architecture.parametric_hull_generator import generate_hull

hull = generate_hull("wigley", 100.0, 10.0, 6.25, resolution="fine")
hull.write_stl("hull.stl")
hull.offsets(n_stations=21, n_waterlines=11).write_csv("offsets.csv")
print(hull.hydrostatics())  # volume, waterplane_area, lcb_m, lcb_pct_lpp, ...
```

## Forms

| Form | Inputs | Block coefficient | Surface resolution | Definition source |
|---|---|---|---|---|
| `wigley` | L, B, T, deck height | 4/9, fixed by the equation | `coarse` (40 x 12), `medium` (80 x 24), `fine` (160 x 48) | Wigley (1934), Proc. R. Soc. A 144; ITTC cooperative hull |
| `kcs` | L, B, T (affine scaling) | 0.6505, fixed by the published hull | workshop grid, fixed | Gothenburg 2000 / Tokyo 2005 structured surface grid |
| `series_60` | none | none | none | not generated (see below) |

Table: hull forms available from `generate_hull`.

A `block_coefficient` argument is a consistency check only: neither form can reach a
different C_B by scaling L, B and T, so a value more than 5e-4 from the form's own is
refused.

**Series 60 is left out.** The parent offsets are published in Todd, DTMB Report 1712
(1963), Table 3. The report's host was outside this session's network policy, and the
repository holds no verified offsets table (`docs/domains/hull_library/public-benchmark-hull-sources.yaml`,
row S7). The form is listed in `UNAVAILABLE_FORMS`, and requesting it raises
`NotImplementedError`. Adding it requires a transcription of Table 3 that has been
checked against the report's sectional-area column.

## Frame and outputs

- Metres; x forward, y to port, z up; keel at z = 0; midships at x = 0; design
  waterline at z = T. This is the frame of `mesh_hydrostatics.TriMesh`.
- `write_stl` writes binary STL in float32. It first builds a `TriMesh`, which refuses a
  mesh that is open, non-manifold or inconsistently oriented.
- `offsets()` samples half-breadths from the submerged sections of the generated mesh,
  so the table describes the STL as tessellated. Stations run AP to FP; waterlines run
  keel to T. CSV columns are heights above the keel.

## Verification

Results for `tests/naval_architecture/test_parametric_hull_generator.py` (Python 3.12):

| Check | Comparator | Result | Tolerance |
|---|---|---|---|
| Wigley V, medium grid | (4/9) L B T | -0.097 % | 0.2 % |
| Wigley A_WP, medium grid | (2/3) L B | -0.026 % | 0.05 % |
| Wigley LCB, medium grid | midships | -0.007 % L | 0.02 % L |
| Wigley V error, per grid doubling | second-order rate | ratios 4.0 and 4.0 | ratio > 3 |
| KCS V, full scale | 52 030 m^3 (published) | 52 033 m^3, +0.006 % | 0.05 % |
| KCS C_B | 0.6505 (published) | 0.65054 | 5e-4 |
| KCS LCB | -1.48 % Lpp (published) | -1.480 % Lpp | 0.02 % Lpp |
| Written STL, both forms | edge use | 0 open, 0 non-manifold, 0 misoriented edges | exact |

Table: generator checks and their comparators.

The Wigley residuals are discretisation error: the mesh interpolates the analytic
surface linearly. The convergence-rate check establishes that the error falls with the
grid and does not plateau.

The KCS waterplane area (6 153.3 m^2 at full scale, C_WP = 0.831 on Lpp) is pinned as a
regression value only. It is not validated, because no published KCS waterplane area
was available. KCS wetted surface is a separate matter, documented in `kcs_geometry`.
The generated surface's area is +1.3 % above the published S_DWL while its volume
agrees to 0.01 %, and published resistance coefficients shall be normalised by the
published area, not the generated one.

These checks establish topological validity (watertight) and geometric fidelity
(hydrostatics against the analytic or published comparator). They do not establish
CFD mesh convergence or any flow result.
