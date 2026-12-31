<!-- ABOUTME: Validation record for Efthymiou short-chord F2 (pinned axial) and F3 (OPB chord saddle). -->
<!-- ABOUTME: Records clause citations, independent goldens, frozen F1 results and the approved base-equation limitations. -->

# Efthymiou Short-Chord Factors F2 and F3 (2026-11-13)

## Current result for #4068

The OPB brace saddle governs at 2.119 in the small-brace example below.
The general-fixity chord crown governs at 3.823 in the oblique example.
Both SCFs are dimensionless. Neither is a fatigue acceptance check.

The equations are attributed to DNV-RP-C203 (October 2011), Appendix B,
Table B-1, as recorded in [#5761](https://github.com/vamseeachanta/digitalmodel/pull/5761)
and [#6780](https://github.com/vamseeachanta/digitalmodel/pull/6780).
That edition and its Appendix B exist (DNV archive), but the exact equations
and F1/F2/F3 were not re-checked against its text, so the October 2011
equation attribution is **assumed**. Every T/Y result `method` says so.
Agreement with the 2021 amendment is also **assumed**. A direct comparison
of Eqns 5, 6a, 7a, 10 and 11 and factors F2 and F3 with that amendment
is **not established**. The public record supports the arithmetic checks
below. It provides no independent 2021 benchmark.

### Worked checks

- **OPB, Eqns 10 and 11.** For D = 1000 mm, T = 50.000 mm, d = 300 mm,
  t = 15.000 mm, L = 2500 mm and theta = 90°, F3 is 0.970996923.
  The chord gives 1.504485 × 0.970996923 = 1.460850306. Multiplying by
  1.450753283 gives 2.119333376 at the brace. Both results agree to
  three decimals with the published [revision 9, Table 3a](https://github.com/vamseeachanta/digitalmodel/blob/db144cf752740b6076842e5275c9a779878d710f/docs/domains/efthymiou-short-chord-f2-f3-2026-11-13.md).
  Rounding the chord first would give 2.120 at the brace.
- **General fixity, Eqns 5, 6a, 3 and 7a.** Keep the same chord section
  and take d = 800 mm, t = 40.000 mm, L = 5000 mm, theta = 30° and
  C = 0.8. The chord crown gives 1.584893 × 0.8 × 2.7625 + 0.64 ×
  (4 − 3) × 0.5 ≈ 3.823. The chord saddle gives (2.257666 + 0.276480)
  × 0.999953421 ≈ 2.534. The brace crown gives 2.475899 + 0.256 ≈ 2.732,
  above its saddle at 1.935. This synthetic case exercises Eqn 6a with
  C above 0.5. Revision 9 covers the switch to a governing brace crown.

Run `python -m pytest tests/fatigue/test_short_chord_factors.py` in the
test environment. The comparisons use exact equality after rounding to
three decimals. Direct calls to F1, F2 and F3 now require beta in [0.2, 1],
gamma in [8, 32] and alpha in [4, 40], including on the long-chord path.
Geometry inputs reject booleans and numeric text before conversion.
Only a numeric zero or an omitted length selects the default length.

## Original #1148 summary (superseded by the updates below)

The F2 and F3 corrections are added under the approved revision of
[issue 1148](https://github.com/vamseeachanta/digitalmodel/issues/1148#issuecomment-4931446656).
The default fixed-end axial calculation retains F1. The keyword-only
`chord_ends="pinned"` selects F2 for both axial saddles. F3 corrects the OPB
chord saddle. All factors return exactly 1.0 at `alpha >= 12`.

The approved appendix-unavailable fallback is implemented. The licensed DNV
appendix was unavailable in the inspected sources; fresh verification of Eqns
5/6/7 and 11 is not established. The pinned path is an approximation: **F2
applied to fixed-end saddle form; Eqn-5/6/7 general-fixity base equations
deferred**. Fixed-end crowns (Eqns 2/4) are retained. No general-fixity parameter
C is introduced. The OPB brace expression is retained without F3, and its result
remains unverified. Method descriptions expose these limitations.

Follow-up #4068 satisfies the separate-tracker requirement for the deferred
equations. Issue #1148 remains open; neither this record nor the implemented
factors establish completion of that deferred work.

An upper bound on the general-fixity SCF is **not established** for the pinned
approximation. At oblique angles, retained fixed-end crowns may understate the
brace SCF when the general-fixity brace crown governs. Engineering acceptance
of that result requires source verification of Eqns 5/6/7 and validation of
the governing saddle and crown terms. The returned pinned `method` states
"upper bound not established". The review's proposed crown expression is not
source-verified here and is not introduced as a calculation or a golden.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 0 | 2026-11-13 | F2/F3 factors and the retained base-equation limitations were recorded. |
| 1 | 2026-11-13 | Remaining issue scope and golden-value provenance were clarified to distinguish implemented factors from unverified base equations. |
| 2 | 2026-11-13 | The missing upper-bound qualification was added to pinned results and tested at the oblique reference geometry; the external acceptance decision remains open. |
| 3 | 2026-11-14 | Follow-up issue #4068 was confirmed to cover the deferred equations; the obsolete missing-issue statement was corrected without changing the equation qualifications. |
| 4 | 2026-11-14 | The deferred-equation references were linked to their issue so the remaining scope can be opened from this record. |
| 5 | 2026-11-14 | The summary now distinguishes the satisfied tracking requirement from the unfinished equation work; the focused-test dependency limit is recorded. |
| 6 | 2026-11-14 | The focused-test dependency note now records the import requirements and points to the recorded results without retaining a temporary environment narrative. |
| 7 | 2026-11-15 | The focused-test dependency note now includes numpy, scipy and pydantic to describe the eager package imports. |
| 8 | 2026-11-15 | The revision 7 date was corrected to match its commit date in UTC; calculation and test evidence are unchanged. |
| 9 | 2026-12-24 | OPB brace-saddle values replace the superseded Table 3 brace column; general fixity and input refusals are recorded (#4068). |
| 10 | 2026-12-26 | Added governing Eqn 11 and 6a checks, input limits and the 2021 evidence gap (#4068). |
| 11 | 2026-12-26 | Marked the October 2011 equation attribution as assumed (#4068). |

Table 1a. Validation-record revisions.

## Original references for #1148

- DNV-RP-C203 (2021, assumed), Appendix B, Table B-1: axial load, general fixity,
  short-chord F2 column; out-of-plane bending saddle short-chord F3 column.
- Efthymiou, M. (1988), OTC 4829.
- The repository's [F1 validation record](efthymiou-short-chord-f1-2026-06-29.md)
  records the F2/F3 expressions as previously confirmed against Appendix B.
  That existing record and the approved issue revision are the formula sources
  for this change. They do not establish new access to the licensed appendix.
  No licensed document is copied into the repository.

## Factor formulas

```text
F2 = 1 - (1.43*beta - 0.97*beta^2 - 0.03) * gamma^0.04
         * exp(-0.71 * gamma^(-1.38) * alpha^2.5)     for alpha < 12
F3 = 1 - 0.55*beta^1.8 * gamma^0.16
         * exp(-0.49 * gamma^(-0.89) * alpha^1.8)     for alpha < 12
F2 = F3 = 1.0                                       for alpha >= 12
```

The ratios are dimensionless: `beta=d/D`, `gamma=D/(2T)`, `tau=t/T`, and
`alpha=2L/D`. The default `L=2.5*D` gives `alpha=5`.

## Where the factors are applied

| Load case and term | DNV Appendix B, Table B-1 locator | Implementation |
|---|---|---|
| Fixed axial chord / brace saddle | Eqns 1/3, F1 | F1 unchanged |
| Pinned axial chord / brace saddle | General-fixity saddle, F2 | F2 on retained fixed-end bases; approximation |
| Pinned axial crowns | General-fixity Eqns 6/7 | Deferred; fixed-end Eqns 2/4 retained without correction |
| OPB chord saddle | Eqn 10, F3 | F3 applied once before the SCF floor and rounding |
| OPB brace saddle | Eqn 11, F3 | Eqn 11 unverified; legacy equation unchanged, no F3 applied |
| IPB chord / brace crown | Eqns 8/9, correction “None” | No correction; calculation unchanged |

Table 1. Implemented corrections and the limits of the approved fallback.

## Independent numerical derivation

At `beta=0.5`, `gamma=12`, `alpha=5`, 50-digit Decimal evaluation gives:

```text
F2 = 0.86499301577145575866763846384676498302142269094856
F3 = 0.91111169476715752621718690426984388422116290038120
pinned chord saddle = 5.3692554783977715817767703064982716398710517725848
pinned brace saddle = 4.9953051410576972397070048483922448395016276941110
OPB chord before F3 = 12*0.5*0.5*(1.7 - 1.05*0.5^3) = 4.70625
OPB chord after F3 = 4.2879194134979351077596358682199527801158478999190
```

These values are independently compared with binary floating-point inline
expressions at relative tolerance `1e-12`, and with three-decimal factor
values at absolute tolerance `0.0005`. SCF outputs remain rounded to three
decimals after applying the existing minimum SCF of 1.0. Rounded factors are
never used to calculate a golden SCF.

## Computed factors and SCF comparisons

All five geometries match the F1 record, with `alpha=5`. The “fixed” columns
give both the old and new default-call result: **all five numeric result
payloads and the F1 floating-point bits match unchanged main**. Method text
now names the fixity and the Table B-1 correction. The pinned path is additive,
so fixed-to-pinned values compare two model choices rather than a replacement
of fixed-end behavior.

| D / T / d / t (mm); theta (deg) | F2 | F3 | Fixed chord / brace SCF, old = new | New pinned chord / brace SCF |
|---|---|---|---|---|
| 1000 / 50 / 500 / 25; 90 | 0.907243 | 0.927260 | 4.178 / 4.062 | 4.693 / 4.563 |
| 1000 / 50 / 500 / 25; 45 | 0.907243 | 0.927260 | 2.400 / 2.413 | 2.695 / 2.530 |
| 1000 / 50 / 300 / 15; 90 | 0.934662 | 0.970997 | 2.221 / 3.334 | 2.398 / 3.601 |
| 1000 / 50 / 800 / 40; 90 | 0.896616 | 0.830493 | 5.370 / 3.839 | 6.136 / 4.387 |
| 1200 / 50 / 600 / 25; 90 | 0.864993 | 0.911112 | 4.755 / 4.423 | 5.369 / 4.995 |

Table 2. Dimensionless factor values and axial SCFs at the five reference geometries.

| D / T / d / t (mm); theta (deg) | OPB chord SCF, old → F3 | Legacy OPB brace SCF, old = new |
|---|---|---|
| 1000 / 50 / 500 / 25; 90 | 3.922 → 3.637 | 1.000 |
| 1000 / 50 / 500 / 25; 45 | 2.253 → 2.089 | 1.000 |
| 1000 / 50 / 300 / 15; 90 | 1.504 → 1.461 | 1.000 |
| 1000 / 50 / 800 / 40; 90 | 7.439 → 6.178 | 1.000 |
| 1200 / 50 / 600 / 25; 90 | 4.706 → 4.288 | 1.000 |

Table 3. Dimensionless OPB comparisons. Brace values are legacy, unverified
outputs at the existing floor; they are not Eqn-11 validation goldens.

Calls that omit `L` use `L=2.5*D`, hence `alpha=5`, and now receive F3 on the
OPB chord saddle. For example, the default-length reference result changes
from 4.706 to 4.288; at `beta=0.8` in Table 3 it changes from 7.439 to 6.178.
These are changes to default-call behavior, not only to explicit short lengths.

For `D=1200 mm`, `L=7200 mm` gives `alpha=12`: F2 and F3 are exactly 1.0,
the axial chord SCF is 6.207, and the OPB chord SCF is 4.706. The same
factor recovery is verified at `alpha=20`.

## Original OPB brace discrepancy (superseded by revision 9)

The retained expression is
`tau^0.9 * (0.12*exp(-4*beta) + 0.011*beta^2 - 0.045)`, clamped to zero
before the final SCF floor. The approved plan flags the candidate Eqn-11 form
`tau^-0.54 * gamma^-0.05 * (0.99 - 0.47*beta + 0.08*beta^4) * SCF_chord_OPB`.
The candidate is **not freshly source-verified and is not implemented**.

[Issue #1148](https://github.com/vamseeachanta/digitalmodel/issues/1148)
remains open. Follow-up [issue #4068](../../../../issues/4068) tracks the unresolved base-equation scope:

- Eqn 11 source verification, followed by an independently derived OPB
  brace-saddle golden and F3 application if the equation is confirmed.
- General-fixity Eqns 5/6/7 source verification and implementation with
  parameter C, including the saddle and crown terms.

The separate-follow-up requirement is satisfied by [issue #4068](../../../../issues/4068), which is also
referenced in the PR description. Issue #1148 remains open; this record does
not claim its closure or completion of the deferred work. Neither the retained
OPB brace expression nor the general-fixity base equations are validated here.

## Original test changes

The original SCF library and connection SCF tests remain unchanged. New tests
are placed in `test_short_chord_factors.py` to keep every changed module below
400 lines. The existing non-tubular SCF definitions are moved unchanged into
`_scf_details.py` and re-exported through their existing public import route.

- Before the change, the original focused gate passed 55 tests. The new tests
  then produced 28 failures and one passing IPB regression.
- After the initial implementation, all 84 focused tests passed: 40 original
  SCF tests, 29 new factor/fixity tests and 15 unchanged connection SCF tests;
  zero skips.
- The review qualification test failed first on the missing result message.
  After the message change, all 85 focused tests pass with zero skips. The new
  test retains the oblique fallback brace SCF of 2.530 and checks that its
  upper-bound limitation is exposed without changing the default fixed method.
- Coverage includes exact long-chord recovery, the short side of the alpha=12
  boundary, both pinned saddles, retained crowns, invalid fixity rejection,
  public exports, oblique OPB loading and IPB alpha independence.
- The five default axial numeric payloads and F1 floating-point bits are
  compared against a snapshot captured before implementation. Full serialized
  results differ in their intentionally updated method descriptions.
- No OrcFxAPI import or licensed solver execution is required.

### Focused-test dependency limit

The focused tests import `digitalmodel.fatigue`, whose package import loads
numpy, pandas, scipy, pydantic and pyLife. The last recorded result is in the
list above.

## Update, 2026-12-18: Eqns 8, 9, 11, 20 and 21

The public October 2011 edition of DNV-RP-C203, Appendix B, Tables B-1 and B-3,
supplied the equations this record could not check. `scf_library` now uses them:

- In-plane bending (Eqns 8 and 9): corrected exponents on tau, gamma and
  sin(theta), chord and brace crown.
- Out-of-plane bending brace saddle (Eqn 11): a multiple of the chord saddle,
  with F3. The legacy expression always returned the 1.0 floor, so the brace
  columns of Table 3 are superseded.
- Gap K-joint, balanced axial load (Eqns 20 and 21), for identical braces.

The F1, F2 and F3 factors, the axial results and the OPB chord results in this
record are unchanged.

## Update, 2026-12-24: OPB brace values, general fixity and input refusals (#4068)

The Eqn 11 brace saddle in `efthymiou_ty_opb` is
`tau^-0.54 * gamma^-0.05 * (0.99 - 0.47*beta + 0.08*beta^4)` times the
F3-corrected Eqn 10 chord saddle. Table 3a replaces the superseded brace
column of Table 3; the chord column is unchanged. Each value equals an
independent 40-digit mpmath evaluation of Eqns 10 and 11 rounded to three
decimals.

| D / T / d / t (mm); theta (deg) | OPB chord SCF | OPB brace SCF, Table 3 → Eqn 11 | 40-digit brace value |
|---|---|---|---|
| 1000 / 50 / 500 / 25; 90 | 3.637 | 1.000 → 3.582 | 3.58150183994 |
| 1000 / 50 / 500 / 25; 45 | 2.089 | 1.000 → 2.057 | 2.05703263598 |
| 1000 / 50 / 300 / 15; 90 | 1.461 | 1.000 → 2.119 | 2.11933337647 |
| 1000 / 50 / 800 / 40; 90 | 6.178 | 1.000 → 4.017 | 4.01745897990 |
| 1200 / 50 / 600 / 25; 90 | 4.288 | 1.000 → 4.185 | 4.18463267970 |

Table 3a. Dimensionless OPB SCFs at `alpha=5` (default `L`).

At `beta=0.3` the brace saddle governs (2.119 against chord 1.461). Hand
check at `D=1200`, `L=7200 mm` (`alpha=12`, F3 = 1): chord
`12*0.5*0.5*(1.7 - 1.05*0.125) = 4.70625`, ratio
`2^0.54 * 12^-0.05 * 0.76 = 1.45397 * 0.88316 * 0.76 = 0.97591`, so the
brace saddle is 4.593.

General fixity (`chord_ends="general"`, `fixity=C`, `0.5 <= C <= 1.0`)
implements Eqns 5, 6a and 7a with `C1 = 2(C - 0.5)`, `C2 = C/2` and
`C3 = C/5`, and F2 on both saddles. At `D/T/d/t = 1000/50/500/25 mm`,
`theta = 45 deg` and `alpha = 5`, the 40-digit evaluation gives chord/brace
2.695/2.530 at C = 0.5, 2.617/2.530 at C = 0.7 and 2.499/2.538 at
C = 1.0. At C = 1.0 the brace crown (Eqn 7a, 2.53777) governs the brace.
C = 0.5 reproduces the pinned path.

Source status (assumed): the equation forms match an earlier record of a
check against the October 2011 edition of DNV-RP-C203, App. B, Table B-1.
That record could not be inspected and the source was not re-opened; the publisher host was unreachable from
the build environment. The goldens above are independent evaluations of
those recorded forms, not a fresh source check.

`efthymiou_ty_opb` now enforces the same validity box as
`efthymiou_ty_axial`. Short-chord factors F1, F2 and F3 refuse `None`,
booleans, strings, NaN, `beta` outside (0, 1], and non-positive `gamma` or
`alpha`. Before this change, a NaN `L` silently gave the default
`alpha = 5`. Finite results inside the validity box are unchanged.

## Functions left unchanged by the original #1148 work

- `short_chord_factor_f1`: executable body unchanged; companion-factor
  docstring updated.
- `efthymiou_ty_ipb`: executable body unchanged; the no-correction note is added.
- `efthymiou_k_axial`: unchanged.
- Plate, weld and Peterson SCFs: definitions unchanged; module extraction only.
- `connection_scf`: unchanged, including its F1 helper import and all its tests.
- The fatigue demonstration notebook: import route retained; no saved outputs
  or notebook edits are introduced.
