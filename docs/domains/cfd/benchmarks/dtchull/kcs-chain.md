# Where the KCS resistance went

**No checked input or reduction error explains the 38.02% deficit on its own.**
The fitted block case in [PR #9294](https://github.com/vamseeachanta/digitalmodel/pull/9294)
gave **50.161 N** against **80.932 N** at the tank coefficient. Its snappy
counterpart used the same KCS surface, speed, fluid and force convention and
gave **84.578 N**. The largest difference is in shear. Prioritise the V3 to V4
comparison while keeping the wall function fixed.

| #9294 at 7.2786 m | Pressure (N) | Viscous (N) | Total (N) | vs tank |
|---|---:|---:|---:|---:|
| Snappy | 34.193 | 50.385 | 84.578 | +4.51% |
| Fitted block | 28.289 | 21.872 | 50.161 | −38.02% |
| Snappy minus block | 5.903 | 28.514 | 34.417 | |

Table 1. Whole-model forces from the retained coefficients, calculated before
rounding. The 28.514 N difference is 92.7% of the 30.771 N shortfall.
It is a difference between computations. The tank gives no measured shear split.

Both histories were unsettled. The block run reported 1,148 hull faces,
no prisms and mean y+ 809, against 3,532 faces and mean y+ 263 for snappy.
Its peak initial pressure residual of 0.004045 was 40.45 times the 0.0001
limit. Those mesh and residual readings are reported values only. Native
fields and logs were unavailable. The [earlier DTC archive](kcs-baseline.md)
also missed the drift limit despite giving 31.745 N against 31.83 N.
No new mesh or solution underlies this comparison.

Screening result. Verify with a qualified engineer before use.

## Checks before running

The source is #9294 at commit `5375162ea1f5`, in
`docs/domains/openfoam/kcs-scaling/{trend.csv,manifest.json}` and the
`kcs_scaling` and `kcs_block_mesh` modules. The target is **kcs_block**.
The snappy run at this length used a different grid.

| Check | Calculation and finding |
|---|---|
| Half model | The domain ends at the symmetry plane y = 0. Flow is along −x. The implied half-model mean is −25.080411 N. One multiplication by −2 gives 50.160822 N. Omitting the doubling gives −69.01% against tank. Doubling twice gives +23.96%. The reducer uses one doubling. |
| Units and size | Multiply workshop coordinates by Lpp = 7.2786 m once. The placed STL spans 7.689986 m overall and 1.019019 m across. Its clipped wetted area is 9.560858 m² (+1.30% against 9.4379), displacement 1.649145 m³. Both #9294 cases and V5 have the same STL SHA-256, starting `8e3965081ceb`. |
| Draft and trim | Both setFields boxes and hRef use z = 0.298993 m. Lowest z = −0.042795288 m gives 0.341788288 m draft, within 0.012 mm of 0.3418 m. The lowest vertices within 0.1 m of stations ±2 m from midship are both at −0.042788009 m. The added trim is 0°. The placement reflects x to put the bow at +x and translates without pitch. |
| Area and speed | The case records forces in N. No forceCoeffs object sets an independent area or speed. The reducer uses ½ × 998.8 × 2.1962² × 9.4379 = 22,733.572 N. Multiplying by measured Ct = 0.00356 gives 80.931517 N. The block Ct is 0.002206465. Closing the gap by changing the denominator alone would require 5.84955 m² or 1.72900 m/s. The geometry page rounds speed to 2.196 m/s, a 0.0182% coefficient effect. |
| Density | Water 998.8 and air 1 kg/m³ in both cases. The tutorial supplies rhoInf 998.8 but leaves the density selector at its default rho. V5 explicitly selects rho. The installed v2606 `src/functionObjects/forces/forces/forces.C` uses multiplier 1 for dimensional p and local density for incompressible shear. The denominator alone would need 619.05 kg/m³ to erase the gap. |
| Patch coverage | The fitted cutout assigns all new boundary faces to one wall, hull. The forces object selects that one name. The reported whole wetted patch area, 9.424699 m², is 0.14% below the reference. Using it would still give −37.93%. Actual face membership awaits the new mesh. |
| Normals | On the placed KCS STL, 47,970 facets, zero nonpositive normal dot products with the vertex cross product, zero unpaired directed edges and positive closed signed volume 2.524952 m³ including the dry part. The source DTC has 116,062 facets, zero such defects and +2.436306 m³. This checks the surfaces. The fitted wall derives its orientation from fluid cell ownership. |
| Window | Average the first ten and last ten 40-step Ct means in the retained block trace. Steps 1,201–1,600 and 1,601–2,000 give 50.166344 and 50.160822 N. Absolute drift relative to the first is 0.011006%. All 800 steps give −38.017% against tank. Short-window agreement cannot establish settling. |

Table 2. Input checks and independent reductions of the retained trace.
The implied half force is back-calculated because the native force file was unavailable.

## What changes

| Case | Change from previous case | Expected cells | Ranks | Disk allowance (GB) |
|---|---|---:|---:|---:|
| V1 | KCS at the tutorial draft ratio, Froude and Reynolds numbers | ~845,539 | 8 | 3 |
| V2 | Tank speed 2.1962 m/s and water viscosity 1.141804 × 10⁻⁶ m²/s | ~845,539 | 8 | 3 |
| V2D | Increase KCS immersion by 44.603 mm to its design draft | ~845,539 | 8 | 3 |
| V3 | #9294 graded domain and waterline grid, retaining snappy and three requested layers | ~55,000 | 8 | 1 |
| V4 | Fit the cutout on the same block, with no added layers | ~51,910 | 8 | 1 |
| V5 | #9294 solver dictionaries including the smooth wall | ~51,910 | 8 | 1 |
| CONTROL | Substitute the DTC surface in V5, uniformly scaled to 7.690 m overall | ~51,910 | 8 | 1 |

Table 3. Planning estimates. The tutorial finished at 845,539 cells.
V3 starts with 80 × 21 × 32 = 53,760 before cutting and layer addition.
The fitted estimate uses #9294's 51,910 cells. The control cutout can differ.
The [archive](README.md) used 494 MB peak with one field write. The new
allowances include up to two writes, logs and decomposed fields. They total
13 GB. The runner checks space before starting and the 15 GB limit between
stages. It cannot enforce a filesystem quota inside a stage.

V1 uses s = 7.2786 / 5.976 = 1.217972. The tutorial's 0.244 m draft becomes
0.297185 m. Speed is 1.668 √s = 1.840834 m/s and water viscosity is
1.09 × 10⁻⁶ s^(3/2) = 1.465151 × 10⁻⁶ m²/s. Scale the domain and all six
refinement boxes about still water. A common vertical datum keeps the
surface byte-identical from V2D to V5. The DTC and KCS draft ratios differ,
so V2D isolates immersion without distorting the KCS offsets. V1 and V2
have no matching tank reference.

V3 uses #9294's overall-length scale 7.690 / 6.275594 = 1.225382.
Nominal vertical pitch just below still water increases from 17.965 to
73.523 mm. Six horizontal refinement passes give way to graded blocks.
V4 changes the wall mesh while retaining the rough wall with Ks = 100 µm.
The fitting step rejects area or displacement errors above 5% against the
staged hull. V5 switches to nutkWallFunction, changes gravity from 9.81
to 9.80665 m/s², moves the moment centre, selects rho explicitly and
ends at 2,000 steps. A difference at V5 requires separating these dictionary
changes before assigning a cause. The control uses the KCS flow condition,
so the DTC tank force does not apply.

## Desk procedure

Use the project Python environment with the public OpenCFD v2606 installation.
The [builder](../../../../../scripts/reusable/run_chain.py) checks all 28
tutorial digests and the DTC resource before writing a new directory.
Run the first two commands from the checkout to prepare and verify the
[166 input hashes](chain-inputs.sha256). The last command is for the desk
only, after the baseline review. Replace V1 with one case name per run.

```sh
python scripts/reusable/run_chain.py build "$TMPDIR/chain"
(cd "$TMPDIR/chain" && sha256sum -c -) < docs/domains/cfd/benchmarks/dtchull/chain-inputs.sha256
scripts/cfd/run_chain.sh "$TMPDIR/chain/V1"
```

The [runner](../../../../../scripts/cfd/run_chain.sh) checks each case's
`SHA256SUMS`, meshes serially, requires `Mesh OK.` and a populated hull,
then decomposes and solves with eight ranks. The original #9294 ran serially.
Keep the logs, processor fields and postProcessing together. A failed check
stops the case. Never interpret a missing result as a pass.

Compare the **step 2,000** section of each one-line `result.txt`. V1 through
V4 also report step 4,000 for the tutorial comparison. Each section gives
whole-model drag and its pressure and viscous parts over the last 400
iterations, absolute drift against the preceding 400, peak initial p_rgh,
k and omega residuals over the final 100 and mean hull y+ at that write.
These localEuler iterations measure solver progress, not physical time.

## Public inputs

- [NMRI geometry and surface grid](https://www.nmri.go.jp/study/research_organization/fluid_performance/cfd/cfdws05/Detail/KCS/kcs_g&c.htm).
  Both `kcs_bow2.dat` and `kcs_stn2.dat` matched the archive byte for byte.
- [Tokyo 2005 Case 1.1](https://www.nmri.go.jp/study/research_organization/fluid_performance/cfd/cfdws05/Detail/a1-1/index.html)
  and its [integral variables table](https://www.nmri.go.jp/study/research_organization/fluid_performance/cfd/cfdws05/Detail/KCS/kcs_integral_variables_table.htm).
  Use the fixed, bare hull at Re = 14 million.
- [OpenCFD v2606](https://www.openfoam.com/news/main-news/openfoam-v2606),
  `tutorials/resources/geometry/DTC-scaled.stl.gz` and the DTCHull tutorial.
  [DTC particulars and tests](https://www.uni-due.de/imperia/md/content/inam/paper_post_panamax_container_ship.pdf),
  Tables 1 and 4.

## Continual improvement

Archive native histories and wet-face y+ distributions with every grid.
Recheck force settling over multiple pressure cycles before using a mean
to judge a grid change.
