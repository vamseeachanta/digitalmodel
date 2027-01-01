# Envelope calculation basis

Revision 2, audit [2747](https://github.com/vamseeachanta/digitalmodel/issues/2747).
This calculation is linear spectral screening. Standards compliance is not
established for the catalogue motion limits or operational alpha factors.
No licensed-standard clause is asserted for these screening inputs.

## Governing equations

**B1 — response and significant amplitude.**
`S_response(omega) = |RAO(omega)|^2 S_wave(omega)`;
`m0 = integral(S_response d omega)`; `s = 2 sqrt(m0)`.
The existing package functions `compute_response_spectrum`, `spectral_moments`
and `significant_amplitude` implement this linear, narrow-band model.
The wave normalization is `m0_wave = Hs^2/16`. These definitions give
`s = gain * Hs/2` for constant gain; this identity is the test oracle.

**B2 — forecast criterion.**
`Hs_forecast_limit = alpha * Hs_ref * C / s(Hs_ref)` follows from B1's linear
response scaling. It is the alpha-reduced forecast criterion, not the design
limit. For unit gain, `Hs_forecast_limit = 2 alpha C`: transit 5.4 m,
station keeping 3.6 m, heavy lift 2.55 m, offloading 4.5 m. Doubling the
governing heave gain gives 2.7 m for transit. A 20 m display cap is a numerical
screening bound, not a standards-derived allowable; capped results carry
`status="capped"`, `governing_dof="cap"` and a null governing heading.

**B3 — spectral truncation and independent integral.**
With `x = omega / omega_peak`, `omega_peak = 2 pi/Tp`, the unit-integral
Pierson–Moskowitz shape is `q(x) = 5 x^-5 exp(-1.25/x^4)`.
Its antiderivative is `F(x) = exp(-1.25/x^4)`, because differentiating F
gives q. Thus the fraction below `8 omega_peak` is
`F(8) = 0.9996948708`; the upper tail is `1-F(8) = 0.0003051292`.
For the existing JONSWAP shape multiply q by
`gamma^exp(-(x-1)^2/(2 sigma^2))`, with sigma 0.07 below the peak and 0.09 above.
The enhancement at x=8 underflows to unity in double precision. The lower
tail below x=0.01 underflows to zero. The recorded pre-normalization captured
fraction is `integral(q_enhanced, .01, 8) / (integral + 1-F(8))`.
The existing JONSWAP generator still normalizes the retained spectrum to
`Hs^2/16`; the returned captured fraction exposes the discarded variance.

The 4097-point grid over `.01 <= x <= 8` is a numerical integration choice,
checked by the independent low-pass test, not a standard requirement.
Response integration adds the in-band RAO knots. Segments shorter than 128
wave-grid steps are divided into 128 intervals to resolve narrow peaks.
Linear interpolation of spectral density preserves the original wave variance.
For gamma=1, gain one below x=1 and zero above, the significant response is
`0.5 sqrt(F(1)/F(8))` at Hs=1 m. B2 gives `10.0870 m` analytically for transit,
with relative acceptance tolerance 1%. This test distinguishes a frequency-
dependent response from the constant-gain normalization identity.

The upstream `WaveSpectra.jonswap` implementation names DNV-RP-C205 section
3.5.2; its edition and clause text remain unverified here. Public corroboration
of the JONSWAP shape parameters, gamma=1 equivalence and Hs normalization is
provided by the publisher's [spectral-parameter documentation](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Environment%2CDataforJONSWAPandISSCspectra.htm)
and [random-sea documentation](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Environment%2CSettinguparandomsea.htm).
No solver execution is required or represented by these analytical tests.

**B4 — RAO coverage.**
`extrapolated_energy_fraction = integral_outside(|RAO_held|^2 S_wave) / integral_all(|RAO_held|^2 S_wave)`.
The compatibility field now measures response moment rather than wave variance.
For each required DOF and selected heading, RAO magnitudes are interpolated in
band and held at the respective edge outside the band. Integrals clip to the
calculation grid and include the boundary cells. Every required combination
shall retain at least 99% of this bounded response moment. A zero response has
zero excluded fraction; no overlap with nonzero response has fraction one.
This is a numerical screening tolerance, not a DNV limit. The maximum fraction
over all required DOFs and selected headings is reported, including combinations
that do not govern the Hs limit. Decaying band edges can therefore pass despite
substantial wave energy outside the band.

A point exceeding 1% carries `status="insufficient_coverage"`, `evaluated=False`,
null Hs fields and null heading. Other periods continue. Serialization retains
the status and nulls; lookup returns `None`; plots leave gaps. Strict
`require_evaluated()` still rejects any unavailable point. Unknown unevaluated
states remain errors for every consumer. The pamphlet carries `status_by_tp`
alongside the numeric/null `hs_by_tp` grid and labels capped display bounds.
Combined lowering limits and damping bands remain unavailable wherever a
required motion limit is unavailable.

Held edges bound response only under the assumption of no unseen out-of-band
resonance. This screening assumption does not qualify missing response data;
qualified RAOs remain necessary for design acceptance.

**B5 — headings and dimensional contracts.**
`distance = abs((available - requested + 180) mod 360 - 180)`.
Substitution is limited to half the smallest observed heading step, including
the wrap step. Equally near columns are ambiguous and the request is rejected.
A single heading supports exact requests only. Symmetry is not
inferred. Frequencies shall be finite, distinct, positive rad/s; headings shall
be finite degrees and unique modulo 360. RAOs shall be finite non-negative
arrays of shape `(n_frequency, n_heading)`, with translation m/m and rotation
deg/m. Units are rejected rather than converted. Square arrays are rejected
because an unlabelled transpose cannot be distinguished from the expected axes.
The caller shall supply a non-square grid. Motion limits require m or deg by
DOF, alpha in `(0,1]`, positive finite Tp/Hs/reference cap, gamma at least 1,
and non-empty criteria and calculation grids.

## Screening inputs

| Operation | Alpha (1) | Heave (m) | Roll (deg) | Pitch (deg) |
|---|---:|---:|---:|---:|
| Transit | 0.90 | 3.0 | 6.0 | 2.5 |
| Station keeping | 0.90 | 2.0 | 4.0 | 2.0 |
| Heavy lift | 0.85 | 1.5 | 2.0 | 1.5 |
| Offloading | 0.90 | 2.5 | 4.0 | 2.0 |

Table B6. Retained unverified screening values; no verified standard edition,
clause or alpha-table provenance. The result's `alpha_source` and
`citation_sidecar` carry this limitation for catalogue and custom operations.
The maintainer shall qualify inputs before design use; screening metadata
does not authenticate a project-specific alpha or standards citation.

## Qualification evidence gaps

Issue #2769 acceptance and audit #2747, section 12 require alpha selection
to account for planned operation period, design significant wave height and
forecast level. `alpha_factor.wave_alpha_factor` now selects the wave alpha
from DNV-OS-H101, October 2011, Sec.4 B702, B705, B707 and B708, Tables 4-1
to 4-3, checked against the public PDF on rules.dnv.com (values and clause
numbers only). T_POP in (0, 72] h selects a row; there is no interpolation
between rows. A selection period above 72 h is outside the tables, but a longer
operation that can be halted as B506 requires may stay weather restricted,
with T_POP from B703: forecast interval plus the time to reach the halted
condition defined there. Design Hs of at least 1 m interpolates linearly between the 1,
2, 4 and 6 m columns. Forecast level C (one forecast, or the mean of two or
more) uses Table 4-1. Level B uses Table 4-2 for the highest forecast from
at least two recognised, predefined sources (B707). For Table 4-3, selecting
Level A asserts that the on-site meteorologist issued or verified the
forecast (B708). Without that assurance, select C, or B if B707 applies.

For T_POP through 24 h, `monitoring=True` asserts calibration under D300 and
selects Table 4-4 (B709) by default, including for Level A. To use Table 4-5
at Level A, the caller must also set `b710_confirmed=True` to confirm that
the on-site meteorologist issued or verified the forecast. Presence alone
leaves Table 4-4 in effect. Both tables have rows at 4, 12 and 24 h.
Above 24 h the ordinary forecast rules apply, including B708 for Level A.
The selector records `b710_confirmed` for monitored forecasts. The envelope
leaves monitoring off. A binary float within rel 1e-9 of a row bound or limit
counts as on it. Whether DNV-ST-N001, which replaced DNV-OS-H101, keeps these
values was not checked, so that match is assumed.

`operation_envelope` and `envelope_for_operations` call this selector when
`planned_operation_period_h` and `design_hs_m` are both given (#6760);
`forecast_level` defaults to C, Table 4-1, the lowest values. The selected
alpha replaces the catalogue alpha of table B6 in every point.
`alpha_source.status` is then `tabulated`, with the table, the selection
inputs including `monitoring=False`, the catalogue value it replaced and the
DNV-ST-N001 status.
`citation_sidecar.qualification` carries the designation, edition, alpha
clause, alpha table and evidence reference of the selector. One selection
input without the other, or `forecast_level` alone, raises `ValueError`;
the selector's own refusals (T_POP above 72 h, Hs below 1 m, booleans and
non-finite values) propagate unchanged.

The motion limits of table B6 still have no standard clause. Every computed
result therefore carries `citation_sidecar.qualification.status =
"NOT_EVALUATED"`, with or without a selected alpha, and `limits_status`
stays `unverified_screening`. This status concerns standards qualification,
independently of the numerical point's `evaluated` flag;
`motion_limit_clause` stays null.

Without selection inputs the result keeps the unverified catalogue alpha:
`alpha_source.status` is `unverified_screening`, its dependencies
`planned_operation_period_h`, `design_hs_m` and `forecast_level` are null, and
the qualification record leaves designation, edition, alpha clause/table and
evidence reference null. Wave peak period `Tp` is not the planned operation
period; spectral normalization height `hs_ref` is not the design wave height.
Neither a computed forecast limit nor descriptive `Operation.basis` supplies
these missing dependencies or authenticates a citation.

`alpha_source.value` records the alpha used; `citation_sidecar.motion_limits`
records each DOF, significant single-amplitude limit and unit used. These are
input snapshots for traceability, not qualified acceptance criteria. Table B6
is referenced only when the operation matches its catalogue entry; custom
operations, including changed operations reusing a catalogue key, carry a null
`catalogue_table`. Separate results receive independent metadata records.

Later work must find a clause or project basis for the motion limits and
validate citations against the actual inputs before permitting qualified
status. No licensed standard content or new engineering limit is
introduced by these gap records.
