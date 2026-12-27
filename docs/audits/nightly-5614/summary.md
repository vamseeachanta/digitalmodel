# Nightly failures on 21 December 2026

[Full Matrix Sweep 50750743067](https://github.com/vamseeachanta/digitalmodel/actions/runs/50750743067)
ran at `24d653026`. The twelve failures in [#5614](https://github.com/vamseeachanta/digitalmodel/issues/5614)
include eight covered by later merges. Two checks failed again after #5672.
The remaining two concern query time and reproducibility. No published engineering
values, acceptance limits or report snapshots changed in this repair.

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

On a self-hosted Linux X64 runner, the 23 Dec sweep
([run 50999179503](https://github.com/vamseeachanta/digitalmodel/actions/runs/50999179503),
commit `a1b2a34c45`) passed this byte check with its native kernel. The
762 m results JSON and its YAML input are unchanged at this branch. The
builder, the hand checks and the stack-up module have changed since then. The
1524 m and 3048 m files (#5637) came later. Neither has yet run on that runner
class. Their match there is assumed until the first push run of the subsea
domain after merge. The static solver uses `np.exp`. An AVX-512 CPU
takes NumPy's own float64 exp, which returns `x + 1` for |x| < 2⁻⁵⁴
([NumPy v1.26.4 source, lines 748 and 843](https://github.com/numpy/numpy/blob/v1.26.4/numpy/core/src/umath/loops_exponent_log.dispatch.c.src#L748-L843)).
`test_outputs_ignore_few_ulp_exp_differences` shifts every other exp value by
±1 and ±4 ULP and all nine files stay byte-identical. Shifting `exp(0)` as
well changes them. With the Haswell kernel pinned, any remaining runner
difference would come from glibc's scalar `math` functions. Their agreement is
assumed.

The merged lookup and main returned identical coefficients by `repr` for
1,776 queries (10,656 values). The sample generator produced 13 × 3 knots
for one vessel type and 37 × 15 for each of two larger runs. Requests for
five and ten vessel types both use the five available types. Each run checked
all knots, 200 random points and nine edge cases, including folded headings,
out-of-range values and adjacent floats. The random draws used NumPy
`default_rng(5614)`, headings from −360° to 720° and displacements from 1 to
450,000 t. Main's public lookup now rejects NaN before interpolation (#8474).

A single exact knot on a regular grid with finite coefficients and finite
axis spans uses the stored mean. Other queries retain the interpolation path.
The 1 ms limit applies to the largest benchmark case at 45° and 300,000 t,
which is a knot. The benchmark does not establish off-grid timing.

The FPSO mooring atlas includes the lookup source in its fingerprint, so
merging main and this lookup change needs a rebuild. Main's published atlas
`b767e4ef0c3b` uses the corrected surge current area, length × draft (#5973).
Rebuilding the merged sources with pandas 2.2.3, the version in the published
Parquet metadata, gave atlas `ac1359e36e86`. At the shipped query (Hs 3.5 m,
Tp 11 s, depth 1,500 m) it returns 11,352,222.69 N, the mean of the Hs 3 m and
4 m grid values 11,242,281.67 N and 11,462,163.70 N. The 36 grid tensions
differ from main's by at most 5.2 × 10⁻¹³ relative. The largest validation
error, 0.0510832 against the 0.10 limit, differs by 4.8 × 10⁻¹² relative.
On the build host, main's own sources gave the same bytes as this branch, so
the difference comes from the floating-point environment and not from the
lookup. `test_exact_ocimf_lookup_preserves_the_published_atlas` compares the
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
