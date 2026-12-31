# Nightly failures on 21 December 2026

The exact OCIMF lookup avoids interpolation at regular grid knots. The
subsea workflows pin the OpenBLAS kernel on eligible CPUs. All nine riser
files reproduce locally. Agreement across runner implementations is assumed.

Issue #5614 lists twelve failures from the [21 December sweep](https://github.com/vamseeachanta/digitalmodel/actions/runs/50750743067)
at `24d653026`. Later merges covered eight failures. Two checks failed again
after #5672. The remaining two concern query time and reproducibility.

| Failing test | Cause | Fix | PR |
| --- | --- | --- | --- |
| `test_jacket_html_matches_golden` | The report gained revision-table CSS. | Refresh the jacket HTML snapshot. | #5562 |
| `test_committed_example_reproduces_report_and_manifest` | The same CSS was missing from the CALM example. | Refresh the HTML and retain the manifest comparison. | #5562 |
| `test_html_is_deterministic_and_example_is_current` | The drilling-riser preparation report lacked the CSS. | Refresh the example HTML. | #5562 |
| `test_pack_line_anchors_resolve_at_head` | The calculation guide shrank to 52 lines. | Update the catenary pack reference. | #5568 |
| `test_module_report_parent_rules_are_unique` | The pipe cross-section exceptions fell outside the shared block. | Move them inside the block. | #5562 |
| `test_cfd_sources_use_only_single_trapz_fallback` | The JBC reducer called `np.trapz` directly. | Bind the trapezoid function once and check uniform inflow. | #5568 |
| `test_no_new_silent_input[platform-screen]` | The input audit lacked the framework plot flag. | Record the flag's disposition. | #5684 |
| `test_no_new_silent_input[code-sensitivity]` | The same flag was absent for this workflow. | Record the flag's disposition. | #5684 |
| `test_implementation_map_references` | Buoy methods moved to a base class. Later, #5672 consolidated the OpenFOAM helpers. | Reference the shared definitions. This branch adds a test that checks unresolved counts against the recorded candidates. | #5562, #5700 and [this branch][pr] (test) |
| `test_repository_inventory_is_current_and_explicitly_bounded` | The OrcaFlex pool source changed. Later, #5672 changed the OpenFOAM runner. | Review the changed sources and renew their digests. This branch reviews seven later source changes, renews their digests and checks their revision records. | #5562, #5700 and [this branch][pr] |
| `test_ocimf_database_performance` | Six interpolations at an exact table point took 1.227 ms per query against a 1 ms limit. | Read the existing grid values directly at exact points. Retain interpolation between points. | [This branch][pr] |
| `test_check_mode_reproduces_and_detects_drift` | The runner reported a byte mismatch. Changing BLAS kernels locally reproduced last-digit drift in two relative period differences. | Use x64 for both subsea matrices and one OpenBLAS thread. Select Haswell when AVX2 and FMA are available. Keep the byte comparison. | [This branch][pr] |

Table 1. Failures grouped by prior repair, recurring source changes and new fixes.

## Reproduction checks

The nightly log did not include the differing riser bytes. Local runs with the
Nehalem and Sandybridge kernels differed from the reference by 0.00000001 in
one or two relative differences. All stored periods, verdicts and Markdown
matched. Haswell reproduced all nine current files byte for byte. CPUs without
AVX2 and FMA keep their native kernel and can still show the rounding difference.

The [23 December subsea job](https://github.com/vamseeachanta/digitalmodel/actions/runs/50999179503/job/157968965734)
at `a1b2a34c45` passed `test_check_mode_reproduces_and_detects_drift` on
Linux x64, according to the `full-sweep-subsea` JUnit report. That version
checked only the 762 m JSON and Markdown. The 762 m results JSON and YAML
input still have the same Git blobs. The builder, hand checks and stack-up
module have changed, and the 1,524 m and 3,048 m cases came later (#5637).

Agreement across runners for all nine current files remains assumed. The
direct check is the subsea job in a scheduled Full Matrix Sweep or a manual
run of that workflow on `main` containing these changes. A push to `main`
triggers neither the sweep nor Quality Gates by Domain.

The static solver calls `np.exp` on contiguous float64 arrays. NumPy 1.26.4
selects the implementation by build and runtime CPU dispatch. Its
[Linux x86-64 build](https://github.com/numpy/numpy/blob/v1.26.4/numpy/core/meson.build)
enables SVML [by default](https://github.com/numpy/numpy/blob/v1.26.4/meson_options.txt)
when it includes the AVX512_SKX target. With that target selected and SVML
linked, the [double-precision loop](https://github.com/numpy/numpy/blob/v1.26.4/numpy/core/src/umath/loops_exponent_log.dispatch.c.src)
uses `simd_exp_f64` and `__svml_exp8` for contiguous, non-overlapping arrays.
The small-input `x + 1` shortcut belongs to the alternative AVX512F loop.

`test_outputs_ignore_few_ulp_exp_differences` keeps `exp(±0)` exact and
uniformly shifts results for nonzero inputs by +1, −1, +4 or −4 ULP.
All nine files match the local baseline byte for byte in each case.
The control shifts every result by +1 ULP, including at zero, and the
output changes. These four uniform shifts leave other rounding patterns
untested. Pinning OpenBLAS leaves NumPy's dispatch independent.

After merging main's port-heading signs (#5974), the lookup was compared
with its own interpolation path (the exact read switched off). Both returned
identical coefficients and table headings by `repr` for 10,089 queries
(60,534 values). The sample generator produced 13 × 3 knots for three vessel
types and 37 × 15 for five and ten requested types. Each run checked every
knot, each knot ±1 ulp on either axis, the port fold 360 − h, h + 360, NumPy
`int32` knots, and 500 random points from NumPy `default_rng(5614)`, with
headings from −360° to 720° and displacements from 1 to 450,000 t. Main's
public lookup rejects a NaN request (#8474), and its table load rejects
non-finite headings and displacements (#5974).

A single exact knot on a regular grid with finite coefficients and finite
axis spans uses the stored mean. Other queries retain the interpolation path.
The 1 ms limit applies to the largest benchmark case at 45° and 300,000 t,
which is a knot. The benchmark does not establish off-grid timing.

The FPSO mooring atlas includes the lookup source in its fingerprint, so
merging main and this lookup change needs a rebuild. Main's published atlas
`d9479ae3795e` uses the corrected surge current area, length × draft (#5973),
and the port-heading signs (#5974). Rebuilding the merged sources with
`python -m digitalmodel.parametric.refresh --apply` (pandas 2.3.3, as main's
Parquet metadata records) gave atlas `e7c4c58eab16`. At the shipped query
(Hs 3.5 m, Tp 11 s, depth 1,500 m) it returns 11,352,222.69 N, the mean of the
Hs 3 m and 4 m grid values 11,242,281.67 N and 11,462,163.70 N. The 36 grid
tensions differ from main's by at most 5.1 × 10⁻¹³ relative. The largest
validation error, 0.0510832 against the 0.10 limit, and each predicted and
actual holdout value differ by at most 5.4 × 10⁻¹³ relative. The rebuilt
Parquet has the same SHA-256 (`aa51d5ca6431`) as main's earlier build
`4e125f8cd722`, so the drift is not from this lookup. Its cause remains an
assumption. This branch's earlier rebuild `ac1359e36e86` is superseded and
removed.
`test_exact_ocimf_lookup_preserves_the_published_atlas` compares the
axes, counters, pass flag and sample points exactly, and the tensions, the
predicted and actual holdout values and the largest validation error to
within 10⁻⁹ relative. It does not compare each sample's relative error
between the two atlases: at Hs 3.5 m that error is 0.00068, so it magnifies
drift in the predicted or actual value about 1,460 times. Instead it checks
that each recorded error equals |predicted − actual| / |actual| exactly and
that the largest equals the recorded maximum. The older atlas `e23087293d71`, built before #5973,
gives 7,705,192.48 N at the same point, 32.13 % lower. That atlas is no
longer used as a reference.

[pr]: https://github.com/vamseeachanta/digitalmodel/pulls?q=is%3Apr+head%3Adesk%2Fnightly-feed-2

## Continual improvement

Record the NumPy build, active CPU dispatch and OpenBLAS kernel alongside
future riser byte comparisons so that a mismatch can be reproduced.
