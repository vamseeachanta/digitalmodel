# Seismic top-level knowledge pack

| Header | Value |
| --- | --- |
| Module | seismic (top-level) |
| Repository | digitalmodel |
| Path | `src/digitalmodel/seismic` |
| Pack revision | 0 |
| Code revision | `680b386ed62eacb40125a05fc0783f5f981082c3` |
| Analysis family | Engineering calculations (EC) |
| Quality role | Engineering calculations quality manager |
| Status | DRAFT |

## 1. Purpose and scope

The directly contained Python files provide pre-event mean subtraction, polynomial detrending, linear base-driven SDOF integration and a scalar elastic-layer amplification; the domain maturity is `development`. [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L53-L91] [src/digitalmodel/seismic/elastic_layer.py:L72-L92] [docs/registry/module-routing.yaml:L472-L484]

Scope is the four directly contained Python files, including the reader re-exports in `__init__.py`; `readers` and `response_spectrum` have separate packs and are dependency entries in section 9. [src/digitalmodel/seismic/__init__.py:L1-L5] [src/digitalmodel/seismic/readers/docs/agent-pack.md:L1-L12] [src/digitalmodel/seismic/response_spectrum/docs/agent-pack.md:L1-L13]

The oscillator is linear and accepts only average acceleration; the layer is undamped, homogeneous and referenced to rock outcrop motion at infinite rock impedance, with no multi-layer propagation or phase transfer. [src/digitalmodel/seismic/sdof.py:L3-L26] [src/digitalmodel/seismic/sdof.py:L93-L94] [src/digitalmodel/seismic/elastic_layer.py:L3-L16] [src/digitalmodel/seismic/elastic_layer.py:L51-L52]

## 2. Inputs and outputs

### Direct public definition inventory

| Public symbol | Inputs | Output | Evidence |
| --- | --- | --- | --- |
| `pre_event_mean` | Acceleration and sample window | Corrected array and offset | [src/digitalmodel/seismic/baseline.py:L8-L21] |
| `polynomial_detrend` | Time, acceleration and order | Corrected array and coefficients | [src/digitalmodel/seismic/baseline.py:L24-L42] |
| `SDOFResult` | Response arrays | Frozen result container | [src/digitalmodel/seismic/sdof.py:L36-L50] |
| `integrate_sdof` | Ground motion and oscillator parameters | SDOFResult | [src/digitalmodel/seismic/sdof.py:L53-L91] |
| `ElasticLayerAmplitude` | Amplitude and status | Frozen scalar result | [src/digitalmodel/seismic/elastic_layer.py:L64-L69] |
| `elastic_layer_amplification` | Frequency, thickness and speed | ElasticLayerAmplitude | [src/digitalmodel/seismic/elastic_layer.py:L72-L92] |

### Inputs

| Definition / input | Unit | Allowed range and default | Source and evidence |
| --- | --- | --- | --- |
| `pre_event_mean`: acceleration, `samples` | m/s²; sample count | Array-like converted to float; required window greater than 0 and no greater than array size | Caller; finite, dimensional and integer-type validation is absent from this function; [src/digitalmodel/seismic/baseline.py:L8-L21] |
| `polynomial_detrend`: time, acceleration, `order` | s; m/s²; dimensionless integer order | Equal sizes, order nonnegative, size greater than order; all required | Caller; increasing time and finite inputs are not explicitly checked; [src/digitalmodel/seismic/baseline.py:L24-L42] |
| `integrate_sdof`: time, ground acceleration | s; m/s² | Finite 1D arrays of equal length, at least 2 samples, increasing uniform time; interval `rtol=1e-8`, `atol=0` s; required | Caller, without conversion of physical units; [src/digitalmodel/seismic/sdof.py:L64-L87] [src/digitalmodel/seismic/sdof.py:L95-L115] |
| Oscillator period, damping ratio, mass | s; dimensionless; kg | Finite positive period and mass; damping nonnegative; period required, damping default 0, mass default 1 | Caller; mass cancels at fixed period and damping; [src/digitalmodel/seismic/sdof.py:L53-L81] [src/digitalmodel/seismic/sdof.py:L117-L127] |
| Initial displacement, velocity; method | m; m/s; token | Finite scalar initial conditions, each default 0; method defaults to and only accepts `average_acceleration` | Caller; [src/digitalmodel/seismic/sdof.py:L58-L94] |
| `elastic_layer_amplification`: frequency, thickness, shear-wave speed | Hz; m; m/s | Finite real scalars excluding bool; frequency nonnegative, thickness and speed positive; all required | Caller; unresolved nonzero phases raise; [src/digitalmodel/seismic/elastic_layer.py:L72-L125] [src/digitalmodel/seismic/elastic_layer.py:L133-L143] |

The oscillator preserves the supplied time origin, uses displacement relative to the moving base and defines absolute acceleration as relative acceleration plus ground acceleration; the sign of forcing is negative in the relative-motion equation. Geographic axes are not supplied by this interface and shall accompany engineering inputs separately. [src/digitalmodel/seismic/sdof.py:L5-L7] [src/digitalmodel/seismic/sdof.py:L38-L43] [src/digitalmodel/seismic/sdof.py:L83-L87]

For the layer derivation, depth is zero at the traction-free surface and equals thickness at rock; this scalar amplitude has no phase output. No direct top-level function reads or writes a file format. [src/digitalmodel/seismic/elastic_layer.py:L5-L16] [src/digitalmodel/seismic/elastic_layer.py:L51-L52] [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L93-L162]

### Outputs

| Definition / output | Unit | Representation / range / default | Evidence |
| --- | --- | --- | --- |
| `pre_event_mean` | m/s² | Corrected array and scalar offset, derived from the requested first window | [src/digitalmodel/seismic/baseline.py:L15-L21] |
| `polynomial_detrend` | m/s²; coefficients in m/s² divided by the corresponding power of s | Corrected array and NumPy polynomial coefficients; coefficients are descending powers as shown by the linear test | [src/digitalmodel/seismic/baseline.py:L40-L42] [tests/seismic/test_baseline.py:L22-L33] |
| `SDOFResult` | s, m, m/s, m/s² | Time, relative displacement, velocity, relative and absolute acceleration arrays; new arrays in a frozen container whose contents remain mutable | [src/digitalmodel/seismic/sdof.py:L36-L50] [src/digitalmodel/seismic/sdof.py:L129-L162] |
| `ElasticLayerAmplitude` | dimensionless | Frozen scalar result; `finite` amplitude, or positive infinity with `unbounded` status inside the classification band; no default output | [src/digitalmodel/seismic/elastic_layer.py:L64-L69] [src/digitalmodel/seismic/elastic_layer.py:L101-L130] |

## 3. Method and governing standards

| Method family / definition | Algorithm and reference basis | Limits / citation sidecar |
| --- | --- | --- |
| Pre-event mean / `pre_event_mean` | Subtract `mean(acceleration[:samples])` from every value | No governing standard or citation sidecar is named in this implementation; [src/digitalmodel/seismic/baseline.py:L8-L21] |
| Polynomial baseline / `polynomial_detrend` | NumPy `polyfit(time, acceleration, order)` followed by `polyval` subtraction | Guards size and order; does not independently establish input quality; [src/digitalmodel/seismic/baseline.py:L24-L42] |
| Linear oscillator / `integrate_sdof` | `u'' + 2*zeta*w*u' + w²*u = -ag`, `w=2*pi/T`; predictor and acceleration equilibrium update with gamma=1/2 and beta=1/4 derived from endpoint averaging | Module docstring cites OpenSees, Newmark Method, theory and average-acceleration equations; no standard-derived material constant or sidecar is emitted; [src/digitalmodel/seismic/sdof.py:L3-L26] [src/digitalmodel/seismic/sdof.py:L129-L162] |
| Layer amplitude / `elastic_layer_amplification` | `H=1/abs(cos(2*pi*f*h/vs))`, from the stated SH-wave boundary conditions; zero frequency returns unity | Scalar undamped outcrop ratio only; binary scaling prevents intermediate overflow; [src/digitalmodel/seismic/elastic_layer.py:L3-L16] [src/digitalmodel/seismic/elastic_layer.py:L94-L130] |
| Layer numerical classification | Denominator band `8*eps*max(1,abs(phase))`; reject when band exceeds `sqrt(eps)`; values inside the band carry `unbounded` status | Classification is not proof of an exact mathematical pole; the absolute libm cosine-error assumption is qualified only for tested arguments; [src/digitalmodel/seismic/elastic_layer.py:L18-L49] [src/digitalmodel/seismic/elastic_layer.py:L119-L130] |
| Validation helpers / `_finite_scalar`, `_real_scalar` | Convert scalar numeric values and reject nonfinite results, with exceptions translated to `ValueError`; the layer additionally rejects non-real and boolean inputs | Helpers validate, rather than compute a second physical result; [src/digitalmodel/seismic/sdof.py:L165-L175] [src/digitalmodel/seismic/elastic_layer.py:L133-L143] |

The published OpenSees documentation, *Newmark Method*, Theory and Notes, confirms the average-acceleration update and its parameter pair; the code supplies its own endpoint-average derivation. [OpenSees documentation, Newmark Method, Theory and Notes](https://opensees.github.io/OpenSeesDocumentation/user/manual/analysis/integrator/Newmark.html). [src/digitalmodel/seismic/sdof.py:L13-L26]

The elastic-layer tests use a separate decimal-series oracle with explicit truncation bounds, citing NIST, *Handbook of Mathematical Functions* (2010), sections 4.19 and 4.24(i), equations 4.19.2 and 4.24.3; this qualifies exercised arguments, not all platforms or inputs. [tests/seismic/test_elastic_layer.py:L216-L248] [tests/seismic/test_elastic_layer.py:L265-L300] [NIST, equation 4.19.2](https://dlmf.nist.gov/4.19.E2), [NIST, equation 4.24.3](https://dlmf.nist.gov/4.24.E3).

## 4. Validated worked examples

Expected values below are synthetic arithmetic identities or closed-form solutions embedded in existing tests, rather than golden output generated by the module; tolerances are the test assertions, not a design-code acceptance limit. [tests/seismic/test_baseline.py:L7-L33] [tests/seismic/test_sdof.py:L3-L7] [tests/seismic/test_sdof.py:L31-L66] [tests/seismic/test_elastic_layer.py:L3-L10] [tests/seismic/test_elastic_layer.py:L22-L40]

| Case / classification | Independent source and input | Expected value, tolerance and basis | Existing test node ID | Offline result at code pin |
| --- | --- | --- | --- | --- |
| V1 validated | Arithmetic mean of first 2 samples of `[1,3,4,6]` m/s²; input inline | Offset 2 m/s² within `2e-6` m/s²; corrected `[-1,1,2,4]` m/s² within relative `1e-7`, absolute 0 m/s²; default library tolerances | `tests/seismic/test_baseline.py::test_pre_event_mean_removes_mean_of_initial_samples` | PASS; [tests/seismic/test_baseline.py:L7-L14] |
| V2 validated | Exact linear polynomial, `a=2+0.5*t`, times `[0,1,2,3]` s; input inline | Residual 0 m/s² within `1e-12` m/s²; descending coefficients `[0.5,2]` in m/s³ and m/s²; relative `1e-6` or absolute `1e-12` in each coefficient unit | `tests/seismic/test_baseline.py::test_polynomial_detrend_removes_linear_trend` | PASS; [tests/seismic/test_baseline.py:L22-L33] |
| V3 validated | Undamped characteristic-root solution; `w=2` rad/s, `u0=0.3` m, `v0=-0.2` m/s; 4001 inline samples | Exact histories from the differentiated closed form; absolute limits `5e-6` m, `1e-5` m/s, `2e-5` m/s², zero relative tolerance | `tests/seismic/test_sdof.py::test_free_vibration_matches_closed_form[0.0]` | PASS; [tests/seismic/test_sdof.py:L31-L66] |
| V4 validated | Damped characteristic-root solution; same initial data, damping 0.05 dimensionless | Same explicit exact histories and absolute limits as V3 | `tests/seismic/test_sdof.py::test_free_vibration_matches_closed_form[0.05]` | PASS; [tests/seismic/test_sdof.py:L31-L66] |
| V5 validated | SH-wave hand identity: `f=1` Hz, thickness 25.000 m, speed 200 m/s gives phase pi/4; input inline | Amplitude sqrt(2), dimensionless; effective absolute tolerance `1e-12`, the larger of the default absolute floor and `8*sys.float_info.epsilon*sqrt(2)` | `tests/seismic/test_elastic_layer.py::test_elastic_layer_off_resonance_matches_hand_cosine` | PASS; [tests/seismic/test_elastic_layer.py:L3-L10] [tests/seismic/test_elastic_layer.py:L22-L40] |
| R1 regression | Unsupported integration-method token; input inline | Exactly 1 matching `ValueError` event; message contains `average_acceleration`; interface contract rather than independent physics | `tests/seismic/test_sdof.py::test_unsupported_method_raises` | PASS; [tests/seismic/test_sdof.py:L282-L287] |

Default-tolerance interpretation follows the published pytest `approx` reference (relative `1e-6`, absolute `1e-12`, either threshold) and NumPy 1.26 `assert_allclose` reference (`rtol=1e-7`, `atol=0`); the V5 assertion overrides only the relative tolerance. [pytest, API reference, approx](https://docs.pytest.org/en/stable/reference/reference.html#pytest-approx), [NumPy 1.26, numpy.testing.assert_allclose](https://numpy.org/doc/1.26/reference/generated/numpy.testing.assert_allclose.html). [tests/seismic/test_elastic_layer.py:L24-L39]

Execution record: `PYTHONPATH=src uv run --no-sources python -m pytest tests/seismic/ -q -rA -p no:cacheprovider --basetemp=<scratch>`; the ordinary project form was used without an addopts override, on code pin `680b386ed62eacb40125a05fc0783f5f981082c3`. BASE: 176 run, 176 passed, 0 failed, 0 skipped, 0 NOT_RUN. AFTER: 176 run, 176 passed, 0 failed, 0 skipped, 0 NOT_RUN; the executed node sets and outcomes are identical.

## 5. QA gates

Gate selection follows AQG r0 section 10, Python calculations, with G5 applying to every family; these are proposed executable review criteria, not a clearance signature. (AQG r0, sections 9 to 11, Python calculations row.)

| Gate | Applicability / check IDs | Route and evidence criterion |
| --- | --- | --- |
| G0 | Applicable: B01, S01, E01 | Validate baseline window and oscillator/layer input constraints through the cited test functions; units and limitations are recorded in sections 2 and 3 |
| G1 | Applicable: T01 | Python imports through offline pytest collection and execution; no model file or external solver load route is produced by the direct functions; [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L93-L162] [src/digitalmodel/seismic/elastic_layer.py:L94-L143] |
| G2 | Applicable: B02, S02, E02 | Independent arithmetic, oscillator closed form and SH-wave hand identity, with numeric limits below |
| G3 | NOT_APPLICABLE | This family has no licensed short-dynamics gate; the Python oscillator calculation is checked by G1 and G2 (AQG r0, section 10, Python calculations row) |
| G4 | NOT_APPLICABLE | No diffraction mesh or hydrodynamic body calculation is performed by these direct functions; [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L3-L26] [src/digitalmodel/seismic/elastic_layer.py:L3-L16] |
| G5 | Applicable: P01 | Trace each of the 6 section-4 cases to its node, code pin, source and offline outcome; no report-clearance signature is asserted (AQG r0, section 9) |

| Check ID / gate | Executable check | Numeric pass criterion and unit | Evidence |
| --- | --- | --- | --- |
| B01 / G0 | `tests/seismic/test_baseline.py::test_pre_event_mean_rejects_empty_window` | 1 matching `ValueError` event for `samples=0`, count | Existing rejection assertion; [tests/seismic/test_baseline.py:L17-L19] |
| S01 / G0 | `tests/seismic/test_sdof.py::test_invalid_time_and_ground_samples_raise` | 1 matching `ValueError` event per parameter set, count; nonuniform increments outside `rtol=1e-8`, `atol=0` s rejected | Existing parametrized assertions and implementation policy; [tests/seismic/test_sdof.py:L243-L261] [src/digitalmodel/seismic/sdof.py:L113-L115] |
| E01 / G0 | `tests/seismic/test_elastic_layer.py::test_rejects_nonfinite_or_negative_inputs` | 1 `ValueError` event per parameter set, count | Existing parametrized assertions; [tests/seismic/test_elastic_layer.py:L92-L99] |
| T01 / G1 | Run the section-4 seismic command | 176 passed test cases; 0 failures, skips or NOT_RUN cases, count at this pin | Six seismic test files; [tests/seismic/test_baseline.py:L1-L33] [tests/seismic/test_sdof.py:L13-L28] [tests/seismic/test_elastic_layer.py:L13-L19] [tests/seismic/test_readers.py:L1-L6] [tests/seismic/test_record_integrity.py:L11-L19] [tests/seismic/test_response_spectrum_workflow.py:L1-L12] |
| B02 / G2 | V2 node: `polynomial_detrend` on a linear trend | Maximum residual <= `1e-12` m/s²; zero relative tolerance | Existing allclose assertion; [tests/seismic/test_baseline.py:L22-L33] |
| S02 / G2 | V3 and V4 nodes: `integrate_sdof` against differentiated analytic histories | Absolute error <= `5e-6` m, `1e-5` m/s and `2e-5` m/s²; zero relative tolerance | Existing closed-form assertions; [tests/seismic/test_sdof.py:L31-L66] |
| E02 / G2 | V5 node: `elastic_layer_amplification` against sqrt(2) | Absolute error <= `1e-12`, dimensionless; status `finite`; pytest default absolute floor governs this case | Existing hand-identity assertion; [tests/seismic/test_elastic_layer.py:L22-L40] |
| P01 / G5 | Resolve every section-4 node in the offline result list and its source at the pin | 6 of 6 records complete; 0 missing source, pin, node or outcome fields, count | Case definitions and result assertions; [tests/seismic/test_baseline.py:L7-L33] [tests/seismic/test_sdof.py:L31-L66] [tests/seismic/test_sdof.py:L282-L287] [tests/seismic/test_elastic_layer.py:L35-L40] |

## 6. Known failure modes and pitfalls

sweep: 14 found

The count is a classified inventory of input-conversion/unit boundaries, zero defaults and exception handlers in the direct Python scope; it is not a count of swallowed exceptions. All 4 exception handlers re-raise `ValueError`; there is no swallowed exception, record-skipping `continue`, `return None`, empty error-result return, epoch fallback or cache write in these four files. [src/digitalmodel/seismic/__init__.py:L1-L5] [src/digitalmodel/seismic/baseline.py:L1-L42] [src/digitalmodel/seismic/sdof.py:L1-L175] [src/digitalmodel/seismic/elastic_layer.py:L1-L143]

Reproduction commands, using the scope of this pack:

```sh
rg -n 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|0\.05|float\(|int\(|units|cache' src/digitalmodel/seismic/*.py
rg -n 'dtype=|np\.float64|return|default|percent|0\.05|5\s*%' src/digitalmodel/seismic/*.py
```

| Row / classification | Symptom / cause at the pin | Existing detection check or missing coverage | Tracking / date |
| --- | --- | --- | --- |
| F01 silent nonfinite / conversion | `pre_event_mean` converts arrays and averages without finite or shape checks; nonfinite values can propagate and a matrix can be accepted; [src/digitalmodel/seismic/baseline.py:L15-L21] | no detection check exists for these inputs; B01 only checks the empty window | issue pending (2); observed 2026-12-08 |
| F02 input units | Mean subtraction assumes m/s² from the caller; there is no unit metadata or conversion; [src/digitalmodel/seismic/baseline.py:L8-L21] | no detection check exists for mislabeled units | issue pending (2); observed 2026-12-08 |
| F03 polynomial conversion / units | Float coercion, equal-size and order guards do not establish finite 1D data or distinct time coordinates in s; invalid data can reach NumPy fitting; [src/digitalmodel/seismic/baseline.py:L24-L42] | no detection check exists for nonfinite, matrix or degenerate-coordinate inputs; B02 checks only a valid linear case | issue pending (2); observed 2026-12-08 |
| F04 zero damping default | Omitted damping selects an undamped response, rather than missing damping; [src/digitalmodel/seismic/sdof.py:L57-L59] | S02 includes zero and nonzero damping; input completeness has no detection check | #1182; observed 2026-12-08 |
| F05 zero displacement default | Omitted initial displacement supplies 0 m; [src/digitalmodel/seismic/sdof.py:L60-L60] | no detection check exists for unintended omission | #1182; observed 2026-12-08 |
| F06 zero velocity default | Omitted initial velocity supplies 0 m/s; [src/digitalmodel/seismic/sdof.py:L61-L61] | no detection check exists for unintended omission | #1182; observed 2026-12-08 |
| F07 oscillator units | Arrays are treated as s and m/s² without physical-unit conversion; mass cancels for the normalized equation; [src/digitalmodel/seismic/sdof.py:L5-L7] [src/digitalmodel/seismic/sdof.py:L67-L87] | S01 checks numeric validity, not physical unit labels; no detection check exists for mislabeled units | #1182; observed 2026-12-08 |
| F08 scalar coercion | `_finite_scalar` uses `np.float64` after dimensional checking; this is numeric coercion, not a locale-aware external-text parser; [src/digitalmodel/seismic/sdof.py:L165-L175] | no detection check exists for locale-dependent scalar text | #1182; observed 2026-12-08 |
| F09 arithmetic exception | SDOF range errors become a named `ValueError`, rather than a silent partial response; [src/digitalmodel/seismic/sdof.py:L136-L162] | no section-5 detection check exists for this handler; the existing range test is `tests/seismic/test_sdof.py::test_finite_inputs_exceeding_arithmetic_range_raise` | #1182; observed 2026-12-08 |
| F10 scalar exception | Scalar conversion failures become a named `ValueError`; [src/digitalmodel/seismic/sdof.py:L169-L175] | no section-5 detection check exists for this handler; `tests/seismic/test_sdof.py::test_invalid_physical_inputs_raise` covers invalid scalar data | #1182; observed 2026-12-08 |
| F11 layer units | Harmonic frequency, thickness and speed assume Hz, m and m/s without conversion; [src/digitalmodel/seismic/elastic_layer.py:L77-L88] | E02 checks one explicit SI identity; no detection check exists for mislabeled units | #1185; observed 2026-12-08 |
| F12 layer scalar conversion | Real-scalar validation precedes `float`, refusing text and booleans; [src/digitalmodel/seismic/elastic_layer.py:L133-L143] | no section-5 detection check exists for text; `tests/seismic/test_elastic_layer.py::test_rejects_non_real_scalar_inputs` covers rejection | #1185; observed 2026-12-08 |
| F13 layer phase exception | Phase overflow is translated to `ValueError`; underflow and excessive uncertainty also raise; [src/digitalmodel/seismic/elastic_layer.py:L109-L125] | no section-5 detection check exists for this handler; `tests/seismic/test_elastic_layer.py::test_rejects_unresolvable_nonzero_phase` covers rejection | #1185; observed 2026-12-08 |
| F14 layer conversion exception | Out-of-range real conversion becomes `ValueError`, with nonfinite result rejection; [src/digitalmodel/seismic/elastic_layer.py:L137-L143] | E01 covers nonfinite values; no section-5 detection check exists for conversion overflow; `tests/seismic/test_elastic_layer.py::test_rejects_integer_outside_float_range` covers it | #1185; observed 2026-12-08 |

Additional calculation pitfalls: unconditional stability does not imply accuracy for a coarse time increment, the layer's classification band does not establish an exact pole, and freezing `SDOFResult` does not freeze its arrays. [src/digitalmodel/seismic/sdof.py:L13-L19] [src/digitalmodel/seismic/sdof.py:L36-L43] [src/digitalmodel/seismic/elastic_layer.py:L30-L45]

The issue search identified capability work and the pack request (#1182, #1185 and #3338); no incident issue is named in the module brief, and these references are follow-up context rather than evidence that the individual sweep rows caused an incident.

## 7. Lessons log

| Date | Record | Lesson / pack change | Evidence | Shared-log entry |
| --- | --- | --- | --- | --- |
| 2026-12-08 | Initial pack revision 0 | Separate linear oscillator integration from double kinematic integration; the response-spectrum preprocessing function delegates baseline correction and explicitly excludes the equation-of-motion solve | [src/digitalmodel/seismic/response_spectrum/calculations.py:L1-L5] [src/digitalmodel/seismic/response_spectrum/calculations.py:L43-L48] [src/digitalmodel/seismic/sdof.py:L3-L26] | Not assigned; #3338 |
| 2026-12-08 | Initial pack revision 0 | Treat a near-pole classification as an unresolved denominator band, not proof of an exact pole; section 3 records the qualification limit | [src/digitalmodel/seismic/elastic_layer.py:L30-L49] | Not assigned; #3338 |

## 8. Ownership

Required review role: engineering calculations quality manager, using a provider distinct from the producer; proposed deputy role: engineering calculations deputy quality manager. The producing role is calculation-pack contributor. These are review-role requirements, not assertions that a review has occurred. (AQG r0, section 11.)

UNVERIFIED: a deputy assignment and shared-log entry have not been established; the maintainers shall record them under #3338 before clearance. The family quality manager shall decide disputed implementation classifications; missing data, source revisions or pass criteria shall be referred to that role before changing acceptance.

## 9. Dependencies and alternative implementations

| Dependency / consumer | Relationship | Evidence |
| --- | --- | --- |
| NumPy | Baseline array coercion, mean and polynomial fit; oscillator vector arrays and scalar validation | [src/digitalmodel/seismic/baseline.py:L15-L42] [src/digitalmodel/seismic/sdof.py:L95-L115] [src/digitalmodel/seismic/sdof.py:L129-L175] |
| Python math, numbers and dataclasses | Scalar elastic-layer result, finite real validation and scaled phase evaluation | [src/digitalmodel/seismic/elastic_layer.py:L57-L69] [src/digitalmodel/seismic/elastic_layer.py:L94-L143] |
| `seismic/readers` | Excluded subpackage with separate pack; the top-level initializer re-exports its record and reader | [src/digitalmodel/seismic/__init__.py:L1-L5] [src/digitalmodel/seismic/readers/docs/agent-pack.md:L1-L12] |
| `seismic/response_spectrum` | Excluded subpackage with separate pack; `compute_kinematics` calls baseline helpers through `_apply_baseline`; these calls are delegation, not second implementations | [src/digitalmodel/seismic/response_spectrum/docs/agent-pack.md:L1-L13] [src/digitalmodel/seismic/response_spectrum/calculations.py:L43-L48] [src/digitalmodel/seismic/response_spectrum/calculations.py:L67-L96] |
| `signal_processing` alternative | `TimeSeriesProcessor.detrend` computes mean subtraction and polynomial fitting on sample-index coordinates itself; this is an external implementation/map gap, not a further in-package miss | [src/digitalmodel/signal_processing/signal_analysis/core/timeseries.py:L32-L67] |

The provisional map at the code pin declares historical data revision `270c8759c374b67a7f032953e7fcdb14e0224461`; enumerating every family's `implementations` list finds 0 rows in the direct seismic scope, hence an empty family inventory and no counted families for that available map. [docs/registry/implementation-map.yaml:L1-L3] [docs/registry/implementation-map.yaml:L361-L27210]

| Available-map inventory | In-scope implementations | Counted-family grep | Further in-package misses |
| --- | --- | --- | --- |
| Empty | 0 | NOT_APPLICABLE for the available map: no family has a direct in-package row | NOT_APPLICABLE; no counted family |

The map's rejected-candidate entry for the reader's uniform-time validation is outside this pack's scope and is explicitly excluded from implementation counts pending inspection. [docs/registry/implementation-map.yaml:L43475-L43481]

UNVERIFIED: A8 at the prescribed `codex/implmap-work` revision is not established because its ref cannot be resolved locally or remotely; equality of the available main map to that historical branch was not established. The empty inventory above is provisional, not an A8 pass; issue pending (1).

Map follow-up: add pre-event mean, polynomial baseline correction, linear SDOF integration and homogeneous elastic-layer amplitude as explicit method families or justified members, then reconcile `TimeSeriesProcessor.detrend`; these absent families do not count until a map revision gives them in-package rows, issue pending (3). [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L53-L162] [src/digitalmodel/seismic/elastic_layer.py:L72-L130] [src/digitalmodel/signal_processing/signal_analysis/core/timeseries.py:L32-L67]

Repository-wide discovery included `scripts/` using the commands below; symbol hits in the response-spectrum calculation are delegates already listed above. An absence of these symbol hits does not establish absence of differently named algorithms. [src/digitalmodel/seismic/response_spectrum/calculations.py:L67-L96]

```sh
rg -n 'polynomial_detrend|pre_event_mean|integrate_sdof|elastic_layer_amplification' . --glob '*.py'
rg -n 'def .*detrend|polyfit|signal.detrend' src scripts --glob '*.py'
```

## 10. Coverage and open items

### Read inventory

| Surface read | Scope / result | Evidence |
| --- | --- | --- |
| Direct Python source | `__init__.py`, `baseline.py`, `sdof.py`, `elastic_layer.py`; complete direct calculation scope | [src/digitalmodel/seismic/__init__.py:L1-L5] [src/digitalmodel/seismic/baseline.py:L1-L42] [src/digitalmodel/seismic/sdof.py:L1-L175] [src/digitalmodel/seismic/elastic_layer.py:L1-L143] |
| Existing tests | `tests/seismic/test_baseline.py` (3 cases), `test_sdof.py` (46), `test_elastic_layer.py` (69), `test_readers.py` (4), `test_record_integrity.py` (50), `test_response_spectrum_workflow.py` (4); 176 executed cases, of which 118 exercise direct calculation files | Source definitions and offline result list at the code pin; [tests/seismic/test_baseline.py:L1-L33] [tests/seismic/test_sdof.py:L1-L315] [tests/seismic/test_elastic_layer.py:L1-L300] [tests/seismic/test_readers.py:L1-L51] [tests/seismic/test_record_integrity.py:L1-L19] [tests/seismic/test_response_spectrum_workflow.py:L1-L127] |
| Module documentation discovery | The two excluded subpackage packs describe their own scopes | [src/digitalmodel/seismic/readers/docs/agent-pack.md:L1-L12] [src/digitalmodel/seismic/response_spectrum/docs/agent-pack.md:L1-L13] |
| Routing and operator map | Domain entry and test route read; maturity is development | [docs/registry/module-routing.yaml:L472-L484] [docs/maps/digitalmodel-operator-map.md:L67-L67] |
| `docs/STRUCTURE.md` | Source, tests and fixtures discovery rows read; prose is routing context, not evidence for additional calculations | [docs/STRUCTURE.md:L907-L907] [docs/STRUCTURE.md:L1080-L1081] |
| `docs/ci/orphan-tests-20261118.md` | Historical seismic execution row read; case count independently re-counted by the current offline run | [docs/ci/orphan-tests-20261118.md:L79-L79] |
| `docs/domains/provenance-array-audit.md` | Reader/result ownership discussion read; excluded-subpackage context | [docs/domains/provenance-array-audit.md:L51-L52] [docs/domains/provenance-array-audit.md:L73-L80] |
| `docs/domains/storage-tanks/api650-annex-e.md` | Adjacent tank-screen boundary read; it explicitly does not invoke the seismic SDOF solver; no tabulated code value is used here | [docs/domains/storage-tanks/api650-annex-e.md:L26-L29] |

### Tracked open items

Each action below is assigned to the maintainers for issue placement and to the family quality manager for technical disposition; existing issue numbers denote scope references rather than confirmed incident reports.

| Item | Required next evidence / limitation | Tracking |
| --- | --- | --- |
| Baseline input validation | Add finite, shape, integer window/order and degenerate-time checks with rejection tests; present section-5 checks do not qualify invalid data | issue pending (2); [src/digitalmodel/seismic/baseline.py:L15-L42] |
| Historical map qualification | Resolve the prescribed map revision and repeat the inventory before an A8 pass; the provisional main map is not proof of equality | issue pending (1); UNVERIFIED statement in section 9 |
| Missing method families | Add all four section-3 computational methods to the map and reconcile the external detrending path | issue pending (3); [src/digitalmodel/seismic/baseline.py:L8-L42] [src/digitalmodel/seismic/sdof.py:L53-L162] [src/digitalmodel/seismic/elastic_layer.py:L72-L130] [src/digitalmodel/signal_processing/signal_analysis/core/timeseries.py:L32-L67] |
| Deputy / shared log | Establish the deputy assignment and shared-log entry; neither is asserted as completed | #3338; UNVERIFIED statement in section 8 |
| Physical input basis | Units, axes, damping and initial conditions need explicit engineering input evidence; numeric tests cannot establish the physical correctness of omitted defaults | #1182; [src/digitalmodel/seismic/sdof.py:L67-L87] |
| Calculation scope and reference breadth | Closed-form synthetic examples establish only exercised cases; no measured-record validation, nonlinear oscillator, finite-impedance or damped multi-layer qualification is supplied | #1182 and #1185; [tests/seismic/test_sdof.py:L3-L7] [src/digitalmodel/seismic/elastic_layer.py:L51-L52] |
| Definition-list drift checker | The existing checker recursively includes subpackages; a direct-scope comparison requires scope-aware handling and is not established by that recursive check; this change adds no checker; [scripts/docs/check_agent_pack_functions.py:L76-L114] | #3338 |

No licensed standard is named as a governing standard by these direct implementations; no licensed clause text or tabulated value is reproduced. Algorithm references and their scope are recorded in section 3. [src/digitalmodel/seismic/baseline.py:L1-L42] [src/digitalmodel/seismic/sdof.py:L3-L26] [src/digitalmodel/seismic/elastic_layer.py:L3-L52]
