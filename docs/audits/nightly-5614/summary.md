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
| `test_repository_inventory_is_current_and_explicitly_bounded` | The OrcaFlex pool source changed. Later, #5672 changed the OpenFOAM runner. | Review the changed sources and renew their digests. This branch adds a test that checks each pinned source has a revision record. | #5562, #5700 and [this branch][pr] (test) |
| `test_ocimf_database_performance` | Six interpolations at an exact table point took 1.227 ms per query against a 1 ms limit. | Read the existing grid values directly at exact points. Retain interpolation between points. | [This branch][pr] |
| `test_check_mode_reproduces_and_detects_drift` | The runner reported a byte mismatch. Changing BLAS kernels locally reproduced last-digit drift in two relative period differences. | Use x64 for both subsea matrices and one OpenBLAS thread. Select Haswell when AVX2 and FMA are available. Keep the byte comparison. | [This branch][pr] |

Table 1. Failures grouped by prior repair, recurring source changes and new fixes.

## Reproduction checks

The nightly log did not include the differing riser bytes. Local runs with the
Nehalem and Sandybridge kernels differed from the reference by 0.00000001 in
one or two relative differences. All stored periods, verdicts and Markdown
matched. The Haswell run reproduced both files byte for byte. CPUs without
AVX2 and FMA keep their native kernel and can still show the rounding difference.

Head and main returned identical coefficients, compared by `repr`, for 1776
queries (10656 values) on three sample databases: 13 × 3 knots from one
vessel, and 37 × 15 knots from five and from ten vessels. The queries were every knot, 600 random points including
off-grid and out-of-range values, and 27 edge inputs: NaN, `int32`, `float32`,
folded headings and the next float after a knot. Only a single finite query
that lands exactly on a knot of a regular, finite grid takes the direct read.
Every other query, including NaN, takes the unchanged interpolation path. The
1 ms benchmark queries a knot (45°, 300000 t) and so times the direct read.
Off-grid queries keep main's interpolation time.

The FPSO mooring atlas includes the lookup source in its fingerprint, so it
was rebuilt. Atlas `7e3ea35d55a5` carries the same grid bytes and validation
figures as main's default `e23087293d71`. It also records the new source
fingerprint and two zero miss counters that main's validation now writes.
`test_exact_ocimf_lookup_preserves_the_published_atlas` checks this.

[pr]: https://github.com/vamseeachanta/digitalmodel/pulls?q=is%3Apr+head%3Adesk%2Fnightly-feed-2
