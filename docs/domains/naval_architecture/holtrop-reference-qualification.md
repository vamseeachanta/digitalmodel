# Holtrop resistance reference qualification

The legacy fixture is now loaded by tests and by the diagnostic command. All
three enabled rows and every declared output receive `NOT_EVALUATED` for
engineering accuracy. The expected numbers have no traced primary worked
example; matching them would not establish accuracy. The approximate targets
remain unchanged. The c12 and entrance-angle terms now follow the 1982-attributed public transcription; primary equations and a
complete formulation qualification remain unavailable.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-20 | Account for unqualified fixture targets and expose every resistance component so missing evidence cannot be interpreted as agreement. |
| 2 | 2026-10-25 | Expose disabled rows, define reporting flags and portable digest semantics, and identify unresolved equation defects beside the predictions. |
| 3 | 2026-10-27 | Honor disabled rows throughout the command and report unavailable comparisons without reading disabled inputs. |
| 4 | 2026-12-02 | Date the superseded predictions and add independently calculated arithmetic expectations without enforcing unsourced fixture bands. |

## Scope and source access

This implements three bounded parts of issue [#2020](https://github.com/vamseeachanta/digitalmodel/issues/2020):

1. Load every enabled fixture row, account for each expected key, and reject
   duplicate identifiers, unknown outputs and ambiguous enable flags.
2. Report the complete component sum, including appendage, bulb and transom
   terms, alongside the total returned by the existing engine.
3. Provide this reproducible example and tests for reference qualification and
   independent component accounting.

The issue acceptance criteria remain open. Reporting `NOT_EVALUATED` does not
qualify `ct_approx` or `ct_tolerance_pct`, establish the primary-source basis of
the coefficient corrections, or provide a qualified published example.

A maintainer decision permitting this partial diagnostic scope has not been
identified in the issue discussion. The [approved plan record](https://github.com/vamseeachanta/digitalmodel/issues/2020#issuecomment-5303408217)
requires admissible primary sources; the [revision 4 record](https://github.com/vamseeachanta/digitalmodel/issues/2020#issuecomment-5303391886)
retains the replan gate. Recording or linking the permitted scope remains open.

The input basis is **assumed, based on previous experience**; the fixture does
not establish measured hull data or a published Series 60 experiment.

The primary source sought was *An approximate power prediction method* (1982).
The [institutional publication page](https://www.marin.nl/en/publications/an-approximate-power-prediction-method)
returned HTTP 200 on 2026-10-20, but the download block required access. No paper
or equations were obtained. Two candidate institutional addresses for
*A statistical re-analysis of resistance and propulsion data* (1984) returned
HTTP 404. Neither primary paper was inspected. The later coefficient
corrections use
the pinned public transcription recorded in the
[value-example source map](../ship-design/naval-architecture-value-examples.md),
which also records the remaining edition-verification gap.

The diagnostic normalization uses the definitions in EN400, *Principles of Ship
Performance*, Summer 2020, Chapter 7, also cited by the repository's resistance
and friction-scaling modules:

- `qS = rho S V² / 2`, in newtons;
- `CT = RT / qS`, dimensionless;
- `PE = RT V`, in watts;
- `Fn = V / sqrt(g L)`, dimensionless.

No empirical acceptance limit is inferred from these definitions. The current
engine sums `RF (1+k1) + RAPP + RW + RB + RTR + RA`; the diagnostic exposes that
accounting without qualifying any regression coefficient.

## Worked example

From the repository root, with uv available:

```sh
PYTHONPATH=src uv run --no-project --with pyyaml python scripts/validation/reproduce_holtrop_discrepancy.py
```

Inputs are read from
`tests/fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml`.
The two resistance rows use the following existing, unqualified input vectors;
all remaining inputs, including viscosity, gravity and density, are printed in
the JSON or retained in the fixture. The command does not read historical output
artifacts as reference data.

| Input | Fine form | Full form |
| --- | --- | --- |
| L, B, T (m) | 121.92, 16.26, 6.50 | 205.0, 32.0, 12.0 |
| CB, CM, CWP | 0.60, 0.977, 0.70 | 0.80, 0.995, 0.88 |
| CP, LCB (% L, existing engine convention) | 0.614, -2.02 | 0.804, -0.5 |
| Speed (m/s) | 7.72 | 7.72 |
| Forward draft (m) | 6.50 | 12.0 |
| Bulb area, transom area, bulb height, stern coefficient | 0, 0, 0, 0 | 0, 0, 0, 0 |
| Appendages | none | none |

The method computes the wetted area and each resistance component, then divides
by the same `qS`. The following are **superseded baseline predictions**,
retained from revision 3
(2026-10-27), before the coefficient corrections. They are rounded for display
and are not independent expected values or qualified performance.

These baseline predictions retain two equation defects reported on
[#2020](https://github.com/vamseeachanta/digitalmodel/issues/2020): the `c12`
branch for `T/L > 0.05` in the form factor, and the `100*CB/L` term in the
half angle of entrance used by wave resistance. Both are corrected in the
present code using the public transcription;
the baseline table's RT, effective power and CT still include the old effects.

| Output | Fine form | Full form |
| --- | --- | --- |
| Wetted area (m²) | 2429.2 | 9598.8 |
| Flat-plate friction RF (kN) | 116.9 | 433.3 |
| Wave resistance RW (kN) | 31.3 | 115.7 |
| Correlation resistance RA (kN) | 35.5 | 103.3 |
| RAPP, RB, RTR (kN), each | 0.0 | 0.0 |
| Total resistance RT (kN) | 195.6 | 772.9 |
| Effective power (kW) | 1510.0 | 5966.9 |
| CT × 1000 | 2.6 | 2.6 |
| Difference from unqualified fixture CT (%) | -31.5 | +50.6 |
| Engineering accuracy | NOT_EVALUATED | NOT_EVALUATED |

Percentage difference uses the fixture target as denominator. It is a measure
of disagreement with that target, not predictive error against an experiment.
At common `Fn = 0.20`, using length-specific speeds, the baseline diagnostic
gave CT ×
1000 of 2.5 and 3.2, a separation of 29.8 % relative to the fine form. That
comparison demonstrates that the code responds to geometry and operating
point; it establishes neither a required ordering nor a predictive accuracy
limit. Published applicability ranges have not been qualified.

## Corrected arithmetic expectations

Independent substitution was performed with 60-digit decimal arithmetic,
using the input table above and the implemented equations, without importing
application functions or reading the fixture output targets. Both cases have
`T/L > 0.05`, `B/L` in the middle `c7` branch, `L/B < 12` and `L³/volume < 512`.
Thus `c12=(T/L)^0.2228446`, `c7=B/L`, `c15=-1.69385`, and
`lambda=1.446*CP-0.03*L/B`. The source map distinguishes the inspected
1982-attributed transcription from the unverified revision-dependent terms.

For these zero-appendage, zero-bulb and zero-transom cases, the reduction is:

- `CF=0.075/(log10(V*L/nu)-2)^2`;
- `K=0.93+c12*(B/LR)^0.92497*(0.95-CP)^(-0.521448)*(1-CP+0.0225*LCB)^0.6906`;
- `CA=0.006*(L+100)^(-0.16)-0.00205`, since `c4=0.04`;
- `m4=-1.69385*0.4*exp(-0.034*Fn^(-3.29))`;
- `CW=c1*g*volume*exp(m1*Fn^(-0.9)+m4*cos(lambda*Fn^(-2)))/(S*V²/2)`;
- `CT=CF*K+CW+CA`.

`LR`, `S`, `iE`, `c1` and `m1` are substituted from their scalar expressions;
all constants are the fixture constants. Decimal powers use `exp(a*ln(x))`;
cosine is evaluated by its Taylor series through 100 terms. The intermediate
form factors are 1.116355212015 and 1.315555234055; entrance angles are
8.491429144923° and 38.272184943805°. These are arithmetic checkpoints,
not measured values.

| Condition | Fine CT | Full CT | Full relative to fine (%) |
| --- | --- | --- | --- |
| V = 7.72 m/s | 0.002661940280 | 0.002657135454 | -0.2 |
| Fn = 0.20 | 0.002499295008 | 0.003179959431 | +27.2 |

Table 2. Corrected implementation arithmetic; empirical accuracy NOT_EVALUATED.

Each CT literal is rounded to 12 decimal places. The absolute test tolerance
is half the last decimal, `5e-13`, with relative tolerance zero. It expresses
rounding only. Separate assertions for each hull and condition detect reversal
of either coefficient correction; no minimum percentage gap or unsigned
ordering test is imposed. Percentage differences remain diagnostic outputs.
The unsourced CT and form-factor bands are reported as `NOT_EVALUATED`, even
when a calculated value falls inside or exactly matches them. Numerical accuracy
acceptance awaits a sourced worked example and its rounding-derived tolerance.

## Independent arithmetic test

The component-accounting test supplies synthetic component values rather than
calling the regression to obtain its expected answer. With `rho=10`, `S=2`,
`V=3`, `RF=5`, `(1+k1)=2`, `RW=7`, `RAPP=11`, `RB=13`, `RTR=17` and `CA=0.1`,
`qS=90`, `RA=9`, and `RT=5×2+11+7+13+17+9=67`. Therefore `CT=67/90` and
`PE=67×3=201`. These are chosen arithmetic inputs, not empirical coefficients.
This checks normalization and inclusion of optional components without claiming
agreement with a published hull example.

## Qualification contract and limits

`assess_fixture` deliberately accepts only the explicit unverified reference
state. `use_as_test: true` selects a row for diagnostic reporting and returns a
check for every declared output key, including the tolerance metadata and both
form-factor band bounds; it does not assert engineering accuracy.
`use_as_test: false` returns a `DISABLED` record with a reason and no calculated
checks. The tolerance has no computed engineering value and is not an enforced
pass/fail criterion. A number that exactly matches its target still returns
`NOT_EVALUATED`. No target is silently accepted or removed. The fixture's
references describe methods; its values have not been traced to those references.

The command also excludes disabled resistance rows from fixed-speed and
common-Froude calculations. When either resistance row is disabled, each
common-Froude entry retains the enabled rows, reports `comparison_status` as
`UNAVAILABLE` with a reason, and returns a null percentage. With both rows
enabled, the status is `AVAILABLE` and the percentage is calculated as before.
A disabled form-factor row returns `DISABLED`, a reason and a null computed
value, without reading its inputs or output bounds. Command regressions cover
each disabled row separately and all three disabled together with empty inputs
and outputs.

The command includes fixture, method, diagnostic and command source digests.
Keys use repository-relative POSIX paths. SHA-256 is calculated on UTF-8 text
with newlines normalized to LF, so equivalent LF and CRLF checkouts share a
digest. The `source_sha256_basis` field records this basis; these hashes identify
normalized text rather than the exact bytes of a checkout.

Primary-source confirmation of the formulation map, published worked-example
expectations and their rounding-derived tolerances remain later work.
They require accessible primary equations and examples. The existing approximate
CT targets, form-factor band and tolerance must then be re-sourced rather than
used to tune the model. This change does not resolve those accuracy defects or
qualify the method for design, powering estimates or CFD benchmarking.
