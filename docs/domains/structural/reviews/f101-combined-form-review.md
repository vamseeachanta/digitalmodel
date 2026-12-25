# F101 combined-loading form review

## Summary

**Status: failed.** Equivalence of the simplified interaction to the published
secondary-source yield criterion is not established. A zero-pressure thin-ring
hand calculation also gives a different interaction shape. This finding concerns
the form of the result of the implementation; it is neither a structural design
verdict nor a statement about a standard's text.

Retain the F101 envelope label: **simplified form; not checked against the standard's text**.
The moment-tension report remains a screening calculation that is not reconciled
with the code strategy. No strategy calculation changes accompany this record.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-26 | Record the secondary-source comparison and independent ring calculation; retain the limitation because equivalence is not established. |
| 2 | 2026-10-26 | Require complete, consistent evidence and the current implementation digest before releasing the label; retain institutional citation details without personal attribution. |
| 3 | 2026-10-26 | Distinguish the original and revised software test counts and record a repeated focused run; engineering equivalence remains unestablished. |
| 4 | 2026-12-19 | Bind the record to the strategy after #5141. The collapse check now uses the minimum wall t1. The pressure term here keeps t2, and its collapse pressure now includes the 0.96 material strength factor. The interaction form and the finding do not change. |
| 5 | 2026-12-19 | Bind the record to the strategy after the pressure containment check took the system pressure test factor in safety class low. The combined check, its factors, the interaction form and the finding do not change. |
| 6 | 2026-12-20 | Bind the record to the strategy after #1588 relabelled its edition keys to DNV-OS-F101 (2013), the edition the factors were checked against. `_check_combined_loading` and every other check method are unchanged; the interaction form and the finding do not change. |
| 7 | 2026-12-23 | Bind the record to the strategy after #6356 added D/t2 range and collapse-pressure flags to `_check_propagation_buckling`. The source of `_check_combined_loading` is byte-identical; the interaction form and the finding do not change. |
| 8 | 2026-12-23 | Bind the record to the strategy after #6112: the moment and tension terms use the safety class factor for the other limit states. Revision `3a5ea5e7` is now labelled a historical baseline, and the digest identifies the calculation source after #6112 and #6356. The interaction form and the finding do not change. |
| 9 | 2026-12-23 | Bind the record to the strategy after #5984, merged with #6112 and #6356: the pressure term is the larger of the unfactored internal overpressure and the factored external pressure with no internal pressure credited. The root-sum-square form and the finding do not change. Revisions 4 to 6 updated the digest but kept the original revision `3a5ea5e7`, which does not hold those bytes; the record now names the commit that holds the current digest and lists every earlier binding. |
| 10 | 2026-12-24 | Bind the record to the strategy after `_check_combined_loading` began to refuse a NaN or infinite pressure with ValueError and its comment was corrected to cite Sec. 5 D607. The computed values, the root-sum-square form and the finding do not change. |

Table 1. Review issues.

## Basis

The companion [JSON record](f101-combined-form-review.json) identifies the form,
source, comparison points, agreement and status with reasons. The inspected
implementation is `DnvStF101Strategy._check_combined_loading` in
`src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py`.
The original review on 2026-10-26 inspected revision
`3a5ea5e79f1197335d032c6d6b17cb8751d9911f` (file digest `1ecb39c1…`). That revision is a
historical baseline: #6112 later changed the safety class factor on the moment and
tension terms, and #5984 the pressure term. The current record (revision 10) binds
revision `33f93a20d763aeefb164a5060439bfbd4355a815`, whose file digest `935f0881…` holds the #5984 combined
term after #6112 and #6356, with non-finite pressures refused. The JSON lists every binding as a commit and the digest
of the file at that commit, so a changed strategy needs a new review.

The secondary source is *Yield and Plastic Flow*, **2001**,
*Modules in Mechanics of Materials*, Massachusetts Institute of Technology,
printed pages **5–6**: the principal-stress expression preceding equation (2)
and the yield locus in Figure 7. The [open module](https://web.mit.edu/course/3/3.11/www/modules/yield.pdf)
was retrieved on 2026-10-26 with HTTP 200. The institution's
[module introduction](https://web.mit.edu/course/3/3.11/www/modules/)
identifies the series as stand-alone portions of its mechanics textbook approach.
The citation is to the dated module, not an assumed page in a print edition.

This is a material-yielding source, not a pipeline local-buckling model. No
standard document was opened, read or quoted. No design-code edition is asserted.

## Implemented form under review

For positive capacities, transcription of the implementation gives:

```text
U = sqrt(m**2 + n**2 + q**2)
m = gamma_sc_other * gamma_m * abs(M) / M_p
n = gamma_sc_other * gamma_m * abs(S) / S_p
q = max(max(p_i - p_e, 0) / p_c, gamma_sc_other * gamma_m * p_e / p_c)
```

These expressions identify the code being reviewed; they are not attributed to
the textbook. `M` is bending moment, `S` is effective tension, `p_i` and `p_e`
are internal and external pressure, and `gamma_sc` and `gamma_m` are the
implementation's factors; since #6112 `gamma_sc_other`, the safety class factor of the
row for limit states other than pressure containment, sets the moment and tension terms. `M_p` and `S_p` are its plastic moment and tension
capacities on `t2`, the nominal wall minus corrosion allowance. `p_c` is its
characteristic collapse pressure, rather than a yield-pressure normalisation.
Since #5984 the external pressure term carries `gamma_sc_other * gamma_m` and
credits no internal pressure (minimum internal pressure zero); the internal
term is unfactored, and the larger of the two is used. Zero or invalid
capacity branches are outside this review's mathematical comparison.

## Comparison

| Point | Observation | Agreement |
| --- | --- | --- |
| Individual load axes | The root-sum-square form reaches unity on each independently normalised axis. This does not validate the chosen capacities. | Endpoint algebra only |
| Mixed tension and bending | Independent ring equilibrium gives a cosine boundary; the implemented root-sum-square form gives a circular boundary at zero pressure. | No |
| Pressure coupling | The source's plane-stress reduction contains an axial-hoop cross term. Adding the square of `q`, the larger of the unfactored internal overpressure and the factored external pressure, each divided by collapse pressure, has no demonstrated equivalence to that criterion. | Not established |
| Report envelope | The report uses a separate elastic stress calculation on nominal wall with report factors; the strategy uses plastic capacities on corroded wall. | Not reconciled |

Table 2. Comparison scope and findings.

### Yield criterion from the secondary source

The principal-stress expression on page 5 is, in equivalent notation:

```text
sigma_eq**2 = ((sigma_1-sigma_2)**2 + (sigma_1-sigma_3)**2
              + (sigma_2-sigma_3)**2) / 2
```

Setting the third principal stress to zero and expanding gives the plane-stress
relation used for this comparison:

```text
sigma_eq**2 = sigma_L**2 - sigma_L*sigma_h + sigma_h**2
```

Here the longitudinal and hoop directions are principal directions in the absence
of in-plane shear. This algebraic reduction follows from the cited expression;
it is not a pipeline buckling equation. An ellipse in principal-stress space does
not establish a circular interaction in separately normalised moment, force and
collapse pressure. In particular, the axial-hoop product can change with the sign
of axial stress, whereas the implemented squares discard that distinction.
Internal/external pressure difference is not the hydrostatic stress invariant.

### Independent zero-pressure ring calculation

The following first-principles derivation assumes a thin circular ring with mean
radius `R`, wall `t`, longitudinal tensile yield stress `f`, no pressure, no strain
hardening and unit factors. It compares ideal plastic section equilibrium, not
local buckling. The full derivation is also in the test docstring.

An angular element has area `t*R*dtheta`. Let longitudinal stress be `+f` over an
arc of angle `pi + 2*alpha`, and `-f` over the remaining arc `pi - 2*alpha`.
Integration of stress over area and of stress times the bending lever arm gives:

```text
N = 4*f*t*R*alpha       N_p = 2*pi*f*t*R
M = 4*f*t*R**2*cos(alpha)       M_p = 4*f*t*R**2
n = N/N_p = 2*alpha/pi         m = M/M_p = cos(pi*n/2)
```

These capacities coincide with the implementation's thin-ring plastic capacities
when `R = (D-t2)/2` and the fabrication strength factor is unity. Setting factors
to unity isolates the shape; it does not recommend design factors.

At `n = 1/2`, the ring boundary gives `m = 1/sqrt(2)`, whereas the simplified unity
boundary gives `m = sqrt(3)/2`. The ratio is `sqrt(3/2)`: **22.5 % more moment**
on the simplified boundary, computed before rounding. Both boundaries have the
same pure tension and pure bending endpoints. The numerical assertion uses this
independent calculation, never an output of the strategy.

This counterexample disproves exact ideal plastic ring equivalence; it does not
quantify a design margin for a real pipeline. A yield model alone cannot validate
imperfections, local buckling, pressure sign limits or the factors in a pipeline
resistance model. No general bound on the simplified form is claimed.

## Software verification

The execution records on pull request #3528 distinguish the original baseline
of **41 tests**, the original result of **65 passed** including **24 added tests**,
and the revised result of **129 passed** after **64 additional regressions**.
The revised result comprises **21 report tests**, **20 strategy tests** and
**88 review tests**. The revised figures are attributed to that execution record;
the original result is retained as historical evidence.

A repeated focused run on 2026-10-26 passed the same **129 tests**, with **zero
skips**, using `tests/test_wall_thickness_mt_report.py`,
`tests/structural/analysis/wall_thickness_codes/test_dnv_st_f101.py` and
`tests/structural/analysis/test_f101_combined_form_review.py`.
These software results cover evidence handling and report labels. They do not
establish engineering equivalence or report-to-strategy reconciliation.

## Label control and way forward

`wall_thickness_mt_report.py` reads the companion JSON record. A missing,
unreadable, malformed, incomplete or unrecognised record retains the simplified
form label. Releasing the label requires an explicit `passed` status, overall
agreement and agreement at every required comparison point, with nonblank reasons.
The record must identify the reviewed implementation and symbol, contain its
current SHA-256 digest, and retain dated source evidence with institutional
attribution, page locators and retrieval metadata. Missing evidence, contradictory
agreement or a stale implementation digest retains the label. These checks establish
record consistency; they do not establish engineering equivalence.
The independent screening/reconciliation warning remains on the contour,
bending-envelope and pressure-sensitivity chart fragments even if this particular
review later passes. Installed packages without the review file retain the label.

The current record is `failed`; passing automated tests verify that evidence and
label behaviour, not approval of the engineering form. The report's F101
combined-loading description identifies its screening calculation separately
from the strategy. Calculated values and strategy code remain unchanged.

The maintainer can obtain an open secondary source that directly treats pipeline
combined loading, its capacity definitions and applicability limits before a
passing re-review. Report-to-strategy reconciliation is separate work. A review
against a standard's text remains a data gap regardless of secondary-source
agreement.
