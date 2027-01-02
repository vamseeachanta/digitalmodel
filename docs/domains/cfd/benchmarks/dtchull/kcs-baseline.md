# DTC baseline for the KCS resistance investigation

**The KCS fault remains open, and the first desk chain run places it in the
fitted wall mesh at one mesh size.** The desk ran four chain cases on
2 January 2027 (OpenCFD v2606, 8 ranks). The unchanged DTC baseline has
still not been solved: it needs a writable run directory and working local
MPI. The earlier
DTC run misses the 0.2% drift limit in [PR #9294](https://github.com/vamseeachanta/digitalmodel/pull/9294)
by 1.03 percentage points even though its final 400-iteration mean is within
0.27% of the tank force.

| Case | Steps | Pressure (N) | Viscous (N) | Total (N) | vs tank 80.93 N |
|---|---:|---:|---:|---:|---:|
| V3b: #9294 domain and waterline grid, snappy with layers | 4,000 | 26.27 | 57.88 | 84.15 | +4.0% |
| V4: same block, hull cutout fitted, no layers | 4,000 | 28.32 | 22.66 | 50.99 | −37.0% |
| V5: V4 with the #9294 dictionaries | 2,000 | 28.31 | 21.93 | 50.24 | −37.9% |
| CONTROL: DTC surface in V5 | 2,000 | 29.77 | 21.29 | 51.05 | no tank value |

Table 0. KCS chain forces from the desk run, whole model. The tank force is
Ct 0.00356 at 998.8 kg/m³, 2.1962 m/s and 9.4379 m². Details and the case definitions
are in the [case chain](kcs-chain.md).

The V3b to V4 step removes 35.22 N of shear while pressure rises by 2.05 N;
the #9294 dictionaries (V4 to V5) change the total by 0.75 N. This is shown
for one mesh size only. The fine cases V1, V2 and V2D have not yet given a
force, so grid dependence is not established. The DTC CONTROL runs at the
KCS flow condition and has no tank value. None of these runs is the unchanged
DTC baseline below.

Screening result. Verify with a qualified engineer before use.

## Local mesh check, 1 January 2027

The job mounted the run directory and its CFD storage read-only. A two-rank
`mpirun` probe failed at PMIx listener startup with socket error 1. The
[stage 1 driver](../../../../../scripts/cfd/stage1_dtchull.sh) ran in temporary
storage at nice +10 to check the serial steps. A first attempt ended with
signal 15 during layer addition. The retry used a fresh copy.

All 28 entries in the [template inventory](template-md5.txt) matched, including
`Allrun`, the eight-way hierarchical decomposition and the 4,000-step
`localEuler` controls. The staged DTC surface also matched the installed
resource. The base grid had 134,064 cells. Six horizontal refinements gave
968,112 cells before hull cutting, 766,876 after snapping and 845,539 after
layer insertion. The 27,438 hull faces averaged 2.87 of three requested
layers. Mean and peak non-orthogonality were 6.62° and 69.96°.

**The default mesh fails one check.** The [mesh log excerpts and checksums](mesh-check.txt)
show why a successful mesher exit is insufficient. The tutorial allows
boundary skewness up to 20. The separate `checkMesh` run flagged one face
at 5.23784. This is the expected baseline state. The stage 1 driver and the
chain runner now judge it by one rule, `cfd_mesh_verdict` in
`scripts/cfd/lib/cfd_chain.sh`: it reads WAIVED, because the skewness check
is the only failure, snappyHexMesh's final check counts zero faces beyond its
limits of 4 (internal) and 20 (boundary), and 5.23784 is within 20. Any other
failed check stops both drivers. Repeating with `checkMesh -writeSets obj` located face 2581191
on the hull, with all four vertices at z = 0.56451 to 0.57229 m, above
the initial waterline. This is a baseline mesh issue. Its effect on drag is
unknown. It cannot identify the cause of the KCS deficit.

`setFields` completed. Eight-rank `redistributePar -decompose` stopped on
the same socket error as the probe. No solver ran, so the local y+, force
components, drift, residuals and tank difference are **not established**.
There are no retained solution fields. No KCS variant was run in this job;
the desk runs in Table 0 came later.

The waterline at z = 0.244 m splits two four-cell bands, 0.185 to 0.244 m
and 0.244 to 0.300 m. Their nominal vertical pitches are 14.75 and 14.00 mm.
The six passes split x and y only. These are background pitches before
snapping and layer insertion. Near x = 3 m, y = −0.5 m, the recorded final
mesh points give vertical separations of 14.79 and 14.06 mm. One location
does not characterise the full hull. Cells per wave height are **not established**.
This calm-water case has no incident wave and no solved ship wave was retained.
Do not infer a height from the band thickness or a wavelength from LTS steps.

## Independent readback of the archived case

The [University of Duisburg-Essen publication, §3.3 and Table 4, PDF pages 3–4](https://www.uni-due.de/imperia/md/content/inam/paper_post_panamax_container_ship.pdf#page=4)
by el Moctar, Shigunov and Zorn reports **31.83 N** at 1.668 m/s
(Fr 0.218 in the table, Ct 0.003670). The row is selected by speed because the
text in §3.3 gives a different upper Fr. The test water density and kinematic
viscosity match the tutorial at 998.8 kg/m³ and 1.090 × 10⁻⁶ m²/s. The tank
model could sink and trim. The tutorial fixes attitude and uses a rough wall.
Table 4 calculates friction from the ITTC line. It supplies no measured
pressure and shear split for comparison.

The [previous run](README.md) used 16 ranks, scotch decomposition, changed
writes and extra function objects. Its [manifest](manifest.json) records
845,539 cells. The [saved summary](summary.json) gives final hull y+ of
2.79 / 66.31 / 1,019.60 (minimum / mean / maximum). The [archived forces](forces.csv.gz)
cover all 4,000 iterations. Multiply each x component by −2 for negative-x
flow and half-domain symmetry.

| Window ending at 4,000 | Prior total (N) | Total (N) | Pressure (N) | Viscous (N) | Drift | SD / mean | vs tank |
|---|---:|---:|---:|---:|---:|---:|---:|
| 400 iterations | 32.1401 | 31.7448 | 5.9462 | 25.7986 | 1.230% | 0.970% | −0.268% |
| 1,549 iterations | 31.0800 | 31.9516 | 5.9729 | 25.9787 | 2.804% | 2.041% | +0.382% |

Table 1. Diagnostics from the archived run only. Drift is the absolute change
between adjacent non-overlapping means divided by the earlier mean. The older
summary splits the last 400 samples into halves and divides by their combined
mean. The first row uses the windows in #9294. The second uses the estimated
pressure period. Neither is a physical time period.

![Archived resistance and absolute drift for successive 400-step windows](archive-drift.png)

The [cycle estimator](../../../openfoam/force_convergence.md) gives a central
mean of 31.51 ± 0.50 N (one block standard error, two periods) and a verdict of
**not settled**. There are fewer than four complete estimated periods.
The initial k residual at iteration 4,000, 1.409 × 10⁻⁴, exceeds the last-100 peak
limit of 10⁻⁴. Only endpoint residuals survive, so the exact peaks are unknown.
One grid gives no grid uncertainty. The agreement in total force cannot
establish a working control for a change of hull.

## Reproduce and resume

To repeat the archive comparison from the repository root with the project
environment and a writable `TMPDIR`, run

```sh
python scripts/reusable/dtc_resistance.py --archive --figure "$TMPDIR/archive-drift.png"
```

Next run the **unchanged DTC case** in a job with write access under
`~/ws/_runs/` and permission for local MPI sockets. Use a fresh output root,
keep fields there and enforce the 20 GB campaign cap. From the checkout run

```sh
export DM_CFD_ROOT="$HOME/ws/_runs/cfd/kcsbase1" OPENFOAM_VERSION=2606
mkdir "$DM_CFD_ROOT" &&
nice -n 10 mpirun -np 8 /usr/bin/true &&
nice -n 10 timeout 5h bash scripts/cfd/stage1_dtchull.sh &&
python scripts/reusable/dtc_resistance.py --case "$DM_CFD_ROOT/stage1-dtchull/DTCHull"
```

Monitor `stage1-dtchull/PROGRESS`, `DTCHull/log.interFoam` and disk use.
After reconstruction use `interFoam -postProcess -func yPlus -latestTime`
in the case with the v2606 environment. Read the first solve for each of
p_rgh, k and omega per iteration from the log and retain their last-100 peaks.
Measure the crest-to-trough range on the same hull-relative longitudinal
cut of the final alpha.water = 0.5 surface and report it in local vertical
cell pitches at each stage.

Keep the mesh failure visible in the baseline record. If the force settles,
replace the hull alone at matched model length
and waterline. Then change scale and speed, domain and waterline spacing,
near-wall mesh, and finally the case dictionaries. Keep the roughness
change separate from the layer change. Compare only with a test at matching
hull, scale, speed and constraints. The intermediate KCS hull at DTC speed
has no established tank reference here. Stop at the first reproducible
failure and retain both sides of the change.

## Continual improvement

Solve the unchanged DTC baseline and the fine KCS cases, so the chain has a
control at the tank condition and a second mesh size.
Retain pressure and shear histories, residual traces and waterline cuts with
every mesh so that future convergence checks can be repeated without fields.
