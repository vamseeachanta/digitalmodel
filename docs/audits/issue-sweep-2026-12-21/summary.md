# Digitalmodel issue sweep, 21 December 2026

31 issues are complete on main at `fbffdef691`. Of the 70 most recently updated open issues, 34 are partly done and 5 are unfinished. No issue matched the exclusions. The label filter uses exact names, so `dispatch:blocked` remains in scope.

DONE #2080 | PR #5566 rejects unmapped elements and overlapping material regions.
DONE #3851 | PR #5431 preserves the full 40 in pit field with a custom threshold.
DONE #23 | PR #5563 shares buoy model assembly while preserving both shapes’ exports.
DONE #5508 | PR #5511 aligns the mission, road map and working rules on engineering deliverables.
DONE #5482 | PR #5487 keeps the CALM template in the checkout and covers cancelled runs.
DONE #5470 | PR #5480 prevents re-rating for both leaking and through-wall defects.
DONE #4868 | PR #5469 records 29,698 failures in the formerly all-escalated VIV fleet.
DONE #4966 | PR #5448 tests hand-calculated force balance and rejects nonfinite spring tension.
DONE #5434 | PR #5446 applies the design factor to remaining-wall pressure.
DONE #4964 | PR #5454 removes the unused analysis engine and registry exports.
DONE #5439 | PR #5455 records rebuilt outputs and identifies review-pinned exceptions.
DONE #5426 | PR #5429 uses tabulated pipe diameters and grade-dependent chain strength.
DONE #2595 | PR #5562 refreshed audit references. All 32 listed cases passed locally.
DONE #4793 | PR #5346 and PR #5562 address nightly failures. All five original checks and the December 20 set passed locally.
DONE #1524 | PR #5422 tests versioned launchers and rejects zero exits without completion evidence.
DONE #5413 | PR #5421 documents a reason for each of 48 direction findings.
DONE #5404 | PR #5407 compares new provenance entries with the merge checkout.
DONE #2671 | PR #5406 verifies numeric CSV round trips. The data model placeholder has no calculation.
DONE #2675 | tests/subsea/cross_sections/test_calculations.py at 5d3f3c9f93 checks annular area and mass per length.
DONE #2676 | tests/subsea/vertical_riser/test_suspended_tension.py at 5d3f3c9f93 checks top tension against wet weight plus overpull.
DONE #5364 | PR #5400 and PR #5401 leave all 4,392 audit rows marked fixed or harmless on main.
DONE #703 | PR #5397 tests scoped OrcaFlex source and package-data routing.
DONE #5385 | PR #5388 makes atlas refresh write provenance and gates missing entries.
DONE #5381 | PR #5383 tests both structural copies on opposite sides of the wall transition.
DONE #2107 | PR #5365 tests CLI and batch rejection of deck frequency mismatches.
DONE #5376 | PR #5380 checks the solved wall at the thin-wall transition.
DONE #1641 | pyproject.toml at fbffdef691 maps modular-generator to the spec CLI.
DONE #2033 | PR #5362 anchors the domain to hull bounds. Every refinement box contains the displaced hull in tests.
DONE #4835 | PR #5356 tests published grid fits and bounds oscillating results without assigning an order.
DONE #4704 | PR #5371 verifies box and circle righting arms and both YAML sweep cases.
DONE #5284 | pyproject.toml at fbffdef691 pins pytest-asyncio 1.5.0 in both dependency lists.

| Partly done | What remains |
|---|---|
| #3286 | Apply the archived cable citation corrections in open PRs #5570 and #5571. |
| #4253 | Resolve atlas provenance in #5573 and confirm the live citation record. |
| #161 | Complete the 200-vector inventory and domain minimums. |
| #5530 | Benchmark retained installation state before using the proposed screen. |
| #3302 | Extend the absolute-stability example to the simplified and E305 methods. |
| #5509 | Reproduce a complete PR run within 120 s. The recorded run took 120.8 s. |
| #5489 | Land the CAD reviews and verify website parity for trimmed stability. |
| #4949 | Resolve unsourced factors and compare the remaining duplicate fatigue methods. |
| #4954 | Track the 490 kN capacity decision separately as requested in review. |
| #5466 | Connect the travel screen to the merged mooring offset calculation. |
| #5461 | Record the worker-pool review. PR #5562 refreshed the digest without a history entry. |
| #5108 | Demonstrate the full default suite within 120 s on four cores. |
| #5438, #5414 | Compare unrounded lift utilisation. The pamphlet still rounds 100.04% to 100.0% before deciding. |
| #5415 | Establish baselines for the 22 workflows omitted from the offline sweep. |
| #5444 | Compare the complete published tables beyond the first 100 rows of each snapshot. |
| #4255 | Confirm native loading of buoys that reference later lines. |
| #5433 | Resolve the outstanding collapse, plate and short-anode formula differences. |
| #5109 | Confirm the full default suite after the latest isolation fixes. |
| #4276 | Resolve remaining corrosion audit findings against source editions. |
| #4094 | Compare damage and motion against an independent response baseline. |
| #5416 | Check worked examples outside the 56-document selection. |
| #2132 | Supply native readback evidence for mode-dependent controls. |
| #2134 | Establish adapter coverage for tensor identity, layers, equilibrium and raw peaks. |
| #5309 | Compare pull force at matching locations in the licensed D04 run. |
| #3283 | Resolve the V01 in-line response decision. |
| #3279 | Finish triage of remaining lower-severity findings including A04. |
| #4979 | Resolve D2-13 and the PS-04 engineering decision. |
| #4277 | Verify outstanding wall and stability findings that require source clauses. |
| #4982 | Migrate the excluded workflow integration and scraping directories. |
| #4837 | Restore a study on a different machine class and compare the result. |
| #5275 | Identify the intended 15 examples and complete missing verification sections. |
| #5273 | Populate 30 vessel records and independently verify five. |
| #4637 | Establish original load units for the first pipe case. |

Table 1. Work remaining on partly completed issues.

## Unfinished on main

- #5531 is implemented in this branch. FastMCP 2.12.5 pulls in Authlib. The lock moves from 1.6.8 to 1.6.9 for [CVE-2026-27962](https://github.com/advisories/GHSA-wvwj-cvrp-7pv5). Application exposure is not established.
- #5472 requires licensed solver runs.
- #4831 needs YAML support for heat-transfer cases.
- #4836 needs a common report built from heat-transfer run records.
- #5267 needs source-backed conductor calculations and workbook checks.
