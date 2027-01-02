# KCS resistance at two lengths

**Stop before grid refinement.** Both snappy runs exceeded the 0.2% drift limit.
The fitted block mesh cut mean force drift from 5.865% to 0.011%, but its total
resistance was 38.02% below the tank reference. Neither mesh supports a resistance
prediction or an appendage decision.

![Total coefficient by iteration and viscous coefficient against ITTC for the three cases](comparison.png)

The dashed line separates the last two 400-iteration windows. Each point averages
40 iterations. The bars use the final 400. L is 7.2786 m. All values below are
diagnostics from unsettled histories. Time to convergence and the standard error
of a settled mean are **not established** for any run.

| Mesh | Lpp (m) | Re (million) | Total Ct | Pressure Cp | Viscous Cv | ITTC Cf | Cv vs Cf | Ct vs tank |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| snappyHexMesh | 7.2786 | 14.00 | 3.7204 | 1.5041 | 2.2163 | 2.8320 | −21.74% | +4.51% |
| snappyHexMesh | 14.5572 | 39.60 | 3.4393 | 1.5406 | 1.8987 | 2.3936 | −20.68% | No matching test |
| blockMesh | 7.2786 | 14.00 | 2.2065 | 1.2444 | 0.9621 | 2.8320 | −66.03% | −38.02% |

Table 1. Coefficients multiplied by 1,000. Doubling length at Fr 0.25995 reduced
Cv by 14.33% versus 15.48% for the correlation line. The similar direction does
not establish scaling accuracy. Both viscous deficits exceed the 5% limit.

| Mesh | Cells | Non-orthogonality mean / max (°) | Max skew | Hull y+ min / mean / max | Drift | SD / mean | Peak pressure residual | Solver s |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Snappy L | 51,335 | 10.20 / 70.67 | 3.565 | 8.6 / 263 / 4,310 | 5.865% | 2.555% | 3.880e−4 | 715 |
| Snappy 2L | 51,335 | 10.20 / 70.67 | 3.567 | 15.3 / 703 / 12,010 | 6.085% | 2.835% | 3.866e−4 | 718 |
| Block L | 51,910 | 1.66 / 44.65 | 3.259 | 18.2 / 809 / 6,153 | 0.011% | 0.164% | 4.045e−3 | 676 |

Table 2. Hull y+, exact SD / mean, residual peaks and solver times are **assumed**
as recorded because the native files are unavailable. Drift can be checked
from the retained means. Final y+ includes dry faces. Wall resolution is unqualified. All meshes
passed checkMesh, with 7, 6 and 0 faces above 70° respectively. The block mesh
used 1.12% more cells, all hexahedra. It had 1,148 hull faces against 3,532 (assumed),
no added prism layers and coarser free-surface spacing. This comparison cannot
isolate the effect of topology. Keep the free tools while resolving those differences.

## Criteria and limits

The predeclared screen required checkMesh success, [force settling](../force_convergence.md),
drift ≤0.2% of the preceding mean, final population SD ≤1% of the mean and peak
initial p_rgh, k and ω residuals ≤1e−4 over the last 100 iterations.
The reader checks every [solverInfo](https://doc.openfoam.com/2212/tools/post-processing/function-objects/utilities/solverInfo.md/)
row against the header before taking those peaks. It requires consecutive steps
from 1 to 2,000 and a finite, non-negative initial residual for each field at
every step. A missing value or extra field stops the reduction so a final
residual cannot stand in for a missing initial one.

The screen accepts only L and 2L. It requires Boolean check results, a settling
verdict and finite, non-negative drift, scatter and residuals. Only 2L may omit
the tank and pressure checks because it has no matching experiment.

**Assumed from the original reduction.** All three pressure residuals exceeded
the limit. Block k also reached 4.289e−4. The recorded pressure periods put
each 2,000-step history below four cycles. The reported fit covariance warning
precludes relying on an extrapolated mean.

The two L cases also missed the repository's total ±3% and pressure −15% to
+6% limits. The fixed, bare [row A](../../../../tests/fixtures/test_vectors/marine/kcs_resistance_efd.yaml)
uses Ct 0.00356 from the [Gothenburg 2000 table](https://www.nmri.go.jp/study/research_organization/fluid_performance/cfd/cfdws05/Detail/KCS/kcs_integral_variables_table.htm)
linked in the unnumbered **Integral variables** row of [Tokyo 2005 Case 1.1](https://www.nmri.go.jp/study/research_organization/fluid_performance/cfd/cfdws05/Detail/a1-1/index.html).
[NMRI §4.2.1](https://www.nmri.go.jp/service/repository_data/PNM21070202-00.pdf#page=7) confirms the measured value.
Reuse terms remain unconfirmed. Full resistance is −2 times half-domain x force.
Divide by ½ρU²S with [bare-hull area](https://t2015.nmri.go.jp/kcs_gc.html)
S = 9.4379 m² at L and four times that at 2L.
The [ITTC-1957 line](https://www.ittc.info/media/11780/75-02-02-01.pdf#page=10)
uses Cf = 0.075 / (log₁₀ Re − 2)². Ct − Cf is the residuary coefficient,
distinct from the integrated pressure coefficient.

The failed coarse gate in [#3153](https://github.com/vamseeachanta/digitalmodel/issues/3153)
stops medium and fine solves. **GCI is not evaluated.** Changing length or mesher
cannot supply a systematic grid triplet. Rudder and subsequent bilge-keel increments
were not run. No matched published increment was found for either feature.
[Tokyo 2015 Case 2.1](https://t2015.nmri.go.jp/Instructions_KCS/Case_2.1/Case_2-1.html) also changes motion constraints and Re.
[SIMMAN Table 2](https://simman2020.kr/contents/Ship_data_summary.php) lists no KCS bilge keels.

## Reproduction

[CSV](trend.csv) · [JSON](trend.json) · [Run manifest](manifest.json) ·
[Runner](../../../../scripts/reusable/kcs_scaling.py)

From the checkout with the project dependencies, OpenFOAM v2606, zstd and
a writable TMPDIR, run the commands below. The first runs serially at nice 10
and writes fresh results to scratch. A failed screen returns a nonzero exit after
writing the diagnostics. The second rebuilds the published figure offline.

```sh
PYTHONPATH=src python scripts/reusable/kcs_scaling.py run --out "$TMPDIR/kcs-results"
PYTHONPATH=src python scripts/reusable/kcs_scaling.py plot
```

To reuse the archives, set `ROOT` to the directory printed by `run`.

```sh
PYTHONPATH=src python scripts/reusable/kcs_scaling.py reduce --root "$ROOT" --out "$TMPDIR/kcs-results"
```

The reducer rejects output paths that resolve to an input run directory.
It also refuses to write through symbolic or hard links at the report filenames.
Both checks run before reading the archives to protect each run’s `manifest.json`.
The standalone `plot` command also refuses symbolic and hard links at
`comparison.png`. It requires finite Cv and Cf values and a complete, finite
force trace for each case.

The same public surface, solver and fluid settings apply at L. The block grid
removes solid cells from a graded Cartesian block and relaxes exposed nodes toward
the workshop triangles. Its fitted area and displacement were within 5% of the
source geometry. Final hull patches (assumed) give 9.425 versus 9.513 m² and 1.639 versus
1.642 m³ for block versus snappy. The measurement doubles the half-patch integral
below still water. Symmetry and waterline caps contribute zero vertical flux.
Local shape error remains unmeasured. The CSV and JSON give nominal pre-fit spacing
ratios below still water, input rounding and force components. The manifest retains
digests and reduced traces.

## What the retained evidence establishes

The [tests](../../../../tests/solvers/openfoam/validation/test_kcs_scaling.py)
pin both exports to the original reduction. Residuals, exact scatter, pressure
periods, y+, run times and final patch measurements in both files are **assumed**.
Agreement with the native output is **not established**. Replay requires
`solverInfo.dat`, `force.dat`, the final `hull.vtp`, the y+ summary and the
run timing manifest. The digests alone cannot recover those readings.

The decision holds independently of these assumptions. Average the first ten
and last ten 40-step Ct means in each run's manifest trace to get A and B.
Drift is 100 × |B / A − 1|. Both snappy runs exceed 0.2%. Their final ten
means also have population SD above 1% of B. This bounds the full-window SD
from below because variation within each group can only add variance.
For the block run, 100 × (B / 0.00356 − 1) gives −38.02%, outside ±3%.

Screening result. Verify with a qualified engineer before use.

## Continual improvement

Retain the native archives and summaries with a fetch location for each run.
Match near-wall and waterline spacing across mesh families. Budget future coarse
screens in measured pressure cycles and retain wet-face y+ distributions.
