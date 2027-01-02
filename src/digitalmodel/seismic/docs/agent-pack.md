# Seismic analysis knowledge pack

Engineering calculations (EC) · source revision `a4f93b328` · screening

## 1. Purpose and scope

Choose the quantity needed before processing a record. The response-spectrum
workflow produces ground kinematics. Use `integrate_sdof` separately for linear
relative oscillator motion, `integrate_elastoplastic_sdof` for an
elastic-perfectly-plastic oscillator and its ductility demand,
`constant_ductility_spectrum` for the strength that reaches a target
ductility at each period, and
`elastic_response_spectrum` for its peak over a
set of periods (it refuses a time step above T/10). `intensity_measures` gives
PGA, Arias intensity, CAV and D5-95, `peak_ground_motion` gives PGA, PGV
and PGD, and `housner_spectrum_intensity` gives Housner SI. The elastic layer model returns a scalar amplification.

## 2. Inputs and outputs

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `pre_event_mean` | Acceleration and window size to residuals and mean (m/s²) | [src/digitalmodel/seismic/baseline.py:L22-L38] |
| `polynomial_detrend` | Time (s), acceleration and order to residuals and descending coefficients | [src/digitalmodel/seismic/baseline.py:L41-L64] |
| `DesignSpectrum` | Periods (s), design spectral acceleration Sa (g) and corner periods T0, TS, TL (s) | [src/digitalmodel/seismic/design_spectra.py:L43-L50] |
| `asce7_design_spectrum` | Periods (s), SDS and SD1 (g) and TL (s) to the ASCE 7 two-period design spectrum | [src/digitalmodel/seismic/design_spectra.py:L53-L87] |
| `Ec8Spectrum` | Periods (s) and Eurocode 8 elastic spectral acceleration Se (g) with its soil factor, corner periods and damping correction | [src/digitalmodel/seismic/design_spectra.py:L105-L114] |
| `ec8_elastic_spectrum` | Periods in [0, 4] s, ag (g), ground type A to E, spectrum type and damping to the Eurocode 8 horizontal elastic spectrum | [src/digitalmodel/seismic/design_spectra.py:L117-L185] |
| `ElastoplasticResult` | Time, relative motion, restoring force per mass, permanent set (SI) and ductility demand | [src/digitalmodel/seismic/inelastic.py:L55-L71] |
| `integrate_elastoplastic_sdof` | Uniform time, ground acceleration, period, yield displacement, damping and optional post-yield stiffness ratio (default 0, elastic-perfectly-plastic) to motion history | [src/digitalmodel/seismic/inelastic.py:L74-L177] |
| `ConstantDuctilitySpectrum` | Per-period strength ratio fybar, reduction factor Ry, yield displacement and pseudo-acceleration, elastic SD and achieved ductility (SI) | [src/digitalmodel/seismic/inelastic.py:L181-L197] |
| `constant_ductility_spectrum` | Uniform time, ground acceleration, periods, target ductility and damping to the largest strength reaching that ductility at each period | [src/digitalmodel/seismic/inelastic.py:L200-L315] |
| `ElasticLayerAmplitude` | Surface/outcrop amplitude ratio and status | [src/digitalmodel/seismic/elastic_layer.py:L65-L69] |
| `elastic_layer_amplification` | Frequency (Hz), thickness (m) and shear speed (m/s) to ratio and status | [src/digitalmodel/seismic/elastic_layer.py:L72-L130] |
| `layer_on_rock_transfer` | Frequencies (Hz), damped soil layer and damped rock to complex surface/outcrop transfer function | [src/digitalmodel/seismic/site_response.py:L58-L109] |
| `layered_column_transfer` | Frequencies (Hz), n damped layers and damped rock (property arrays, rock last) to complex surface/outcrop transfer function | [src/digitalmodel/seismic/site_response.py:L139-L191] |
| `propagate_outcrop_record` | Rock-outcrop record, time step (s) and layered column to the surface record, in the unit of the input | [src/digitalmodel/seismic/site_response.py:L229-L278] |
| `layer_strain_stress` | Rock-outcrop acceleration (m/s²), time step (s) and layered column to mid-depth shear strain and stress (Pa) of each layer | [src/digitalmodel/seismic/site_response.py:L281-L356] |
| `equivalent_linear_column` | Outcrop acceleration, small-strain column and G/Gmax and damping curves to strain-compatible properties and their strains | [src/digitalmodel/seismic/site_response.py:L386-L473] |
| `AccelerogramRecord` | Immutable SI snapshots and source identity | [src/digitalmodel/seismic/readers/ascii.py:L17-L101] |
| `AccelerogramRecord.npts` | Number of samples | [src/digitalmodel/seismic/readers/ascii.py:L82-L83] |
| `AccelerogramRecord.dt_s` | Sampling interval (s) | [src/digitalmodel/seismic/readers/ascii.py:L86-L89] |
| `AccelerogramRecord.pga_m_s2` | Peak absolute acceleration (m/s²) | [src/digitalmodel/seismic/readers/ascii.py:L92-L93] |
| `AccelerogramRecord.pga_g` | Peak absolute acceleration in g | [src/digitalmodel/seismic/readers/ascii.py:L96-L97] |
| `AccelerogramRecord.acceleration_g` | Acceleration samples in g | [src/digitalmodel/seismic/readers/ascii.py:L100-L101] |
| `read_ascii_accelerogram` | ASCII file and sampling metadata to one record | [src/digitalmodel/seismic/readers/ascii.py:L104-L128] |
| `KinematicResult` | Record, time series, summary and processing chain | [src/digitalmodel/seismic/response_spectrum/calculations.py:L38-L131] |
| `compute_kinematics` | Record and processing choices to corrected motion history | [src/digitalmodel/seismic/response_spectrum/calculations.py:L134-L163] |
| `render_report` | Kinematics and provenance to HTML or output path | [src/digitalmodel/seismic/response_spectrum/render.py:L30-L59] |
| `router` | Preprocessing configuration to CSV, HTML and screening metadata | [src/digitalmodel/seismic/response_spectrum/workflow.py:L16-L47] |
| `MDOFResult` | Time, relative motion and absolute acceleration in SI, one column per DOF | [src/digitalmodel/seismic/mdof.py:L26-L37] |
| `integrate_mdof` | Uniform time, ground acceleration, mass, damping and stiffness matrices and influence vector to motion history | [src/digitalmodel/seismic/mdof.py:L40-L117] |
| `PeakGroundMotion` | PGA (m/s²), PGV (m/s) and PGD (m) | [src/digitalmodel/seismic/peak_motion.py:L28-L33] |
| `peak_ground_motion` | Increasing time and acceleration, integrated from rest by the trapezoidal rule without baseline correction, to PGA, PGV and PGD | [src/digitalmodel/seismic/peak_motion.py:L36-L68] |
| `SDOFResult` | Time, relative motion and absolute acceleration in SI | [src/digitalmodel/seismic/sdof.py:L37-L50] |
| `integrate_sdof` | Uniform time, ground acceleration, period and oscillator settings to motion history | [src/digitalmodel/seismic/sdof.py:L53-L162] |
| `ResponseSpectrum` | Periods (s), damping ratio, SD (m), PSV (m/s), PSA and SA (m/s²) | [src/digitalmodel/seismic/spectrum.py:L46-L54] |
| `elastic_response_spectrum` | Uniform record, periods and damping ratio to elastic spectrum | [src/digitalmodel/seismic/spectrum.py:L57-L107] |
| `SpectrumScaling` | Scale factor, log-space misfit and scaled record ordinates | [src/digitalmodel/seismic/scaling.py:L49-L54] |
| `scale_to_target_spectrum` | Record and target ordinates in one unit, optional weights, to one amplitude factor | [src/digitalmodel/seismic/scaling.py:L66-L105] |
| `SuiteSelection` | Kept record indices, scale factors, misfits, scaled spectra and geometric-mean spectrum | [src/digitalmodel/seismic/scaling.py:L109-L122] |
| `select_suite` | Record spectra, target, count and optional factor limits to the best-fitting scaled suite | [src/digitalmodel/seismic/scaling.py:L130-L197] |
| `SpectralMatch` | Matched record, its PSA (m/s²) at the target periods and the match state | [src/digitalmodel/seismic/matching.py:L55-L63] |
| `match_to_target_spectrum` | Record, periods (s), target PSA (m/s²) and tolerance to a wavelet-adjusted record; check `converged` | [src/digitalmodel/seismic/matching.py:L105-L182] |
| `IntensityMeasures` | PGA (m/s²), Arias intensity and CAV (m/s), D5-95 (s) | [src/digitalmodel/seismic/spectrum.py:L128-L134] |
| `intensity_measures` | Record and gravity to peak, cumulative and duration measures | [src/digitalmodel/seismic/spectrum.py:L137-L171] |
| `HVSRResult` | Output frequencies (Hz), H/V per window, lognormal median and sigma_ln curves, per-window f0 and its lognormal median and sigma_ln, median-curve peak | [src/digitalmodel/seismic/hvsr.py:L54-L70] |
| `konno_ohmachi_weights` | Frequencies, centre frequency (Hz) and bandwidth b to Konno-Ohmachi weights | [src/digitalmodel/seismic/hvsr.py:L73-L86] |
| `konno_ohmachi_smooth` | Spectrum on its frequencies, centre frequencies and b to the smoothed spectrum | [src/digitalmodel/seismic/hvsr.py:L89-L110] |
| `hvsr` | Uniform north, east and vertical noise, window length, taper, b, output frequencies, horizontal combination and f0 band to H/V curves and statistics | [src/digitalmodel/seismic/hvsr.py:L137-L223] |
| `paz_response` | Frequencies (Hz), zeros and poles as (real, imaginary) rad/s rows, a0 and sensitivity to the complex response | [src/digitalmodel/seismic/instrument_response.py:L59-L86] |
| `remove_response` | Sample interval (s), uniform record in counts, zeros and poles, a0, sensitivity and water level (dB) to ground motion | [src/digitalmodel/seismic/instrument_response.py:L89-L141] |
| `housner_spectrum_intensity` | Record and damping ratio to Housner SI (m), PSV integrated over 0.1–2.5 s | [src/digitalmodel/seismic/spectrum.py:L174-L207] |

Table 1. Public definitions and their implementation.

## 3. Method and governing sources

`baseline.py` subtracts the leading-window mean or a least-squares polynomial.
`elastic_layer.py` derives the undamped displacement ratio 1/|cos(2πfh/Vs)|
for a free surface and rigid base referenced to rock outcrop motion.
`site_response.py` derives the damped linear transfer function
1/(cos(k*h)+iα*sin(k*h)) for one layer on elastic rock, and its n-layer wave-amplitude recursion
(SHAKE linear step). The same recursion propagates a record, gives layer strain and stress,
and is iterated on G/Gmax and damping curves for equivalent-linear properties.
`hvsr.py` computes the ambient-noise H/V spectral ratio (Nakamura, 1989): windowed,
tapered FFT amplitudes smoothed with the Konno and Ohmachi (1998) window, the
horizontals combined by geometric or quadratic mean, and lognormal window
statistics of the curve and of f0 (Cox et al., 2020, GJI 221(3), 2170-2183).
The Nakamura and Konno-Ohmachi bases are assumed (section 10).
`instrument_response.py` evaluates the SEED type A poles-and-zeros response
(rad/s, SEED v2.4 Appendix C, eq. 6). Each root needs both coordinates.
Use `[]` or an array of shape `(0, 2)` for no roots. Before applying the
ObsPy `invert_spectrum` water level, `remove_response` drops bins whose
angular frequency matches an imaginary-axis zero within `8 * eps` relative
error. Small nonzero gains elsewhere retain their phase. At DC and at
Nyquist for even records, NumPy's `irfft` retains only the real gain.
Response removal uses that signed gain and treats magnitudes at or below
`8 * eps * (1 + sum_k (abs(s) + abs(r_k)) / abs(s - r_k)) * abs(H)` as zero,
summed over all roots `r_k`. The sum grows near a lightly damped pole, where
computing `s - r_k` cancels; at DC it equals the number of roots. Both tolerances use
double-precision machine epsilon. The last bin of an odd record keeps its
complex response.
`sdof.py` derives the Newmark average-acceleration update from equilibrium
and cites the OpenSees Newmark Method. At fixed period and damping ratio,
mass cancels from the base-driven equation.

## 4. Worked examples and regression examples

- `tests/seismic/test_baseline.py::test_pre_event_mean_removes_mean_of_initial_samples`
  subtracts (1 + 3)/2 = 2 m/s² from [1, 3, 4, 6] to give [−1, 1, 2, 4] m/s².
- `tests/seismic/test_elastic_layer.py::test_elastic_layer_off_resonance_matches_hand_cosine`
  uses h = 25 m and Vs = 200 m/s. At 1 Hz the phase is π/4 and the ratio is √2.
  The first pole occurs at Vs/(4h) = 2 Hz.
- `tests/seismic/test_sdof.py::test_initial_acceleration_follows_equilibrium`
  uses period π s, damping ratio 0.1, initial displacement 0.3 m and velocity
  −0.2 m/s. Relative acceleration is −0.7 + 0.08 − 1.2 = −1.82 m/s².
  Adding ground acceleration of 0.7 m/s² yields −1.12 m/s² absolute.

## 5. QA gates and executable checks

Run `python -m pytest tests/seismic tests/docs/test_routed_pack_functions.py`.
Check uniform sampling (G0), preserved time origin (G1), hand calculations
(G2), response convergence (G3) and reported processing history (G5).

## 6. Known failure modes and pitfalls

Check finiteness before detrending. A baseline window that includes the event
removes part of the signal. Near a pole, the layer solver may report
`unbounded` within its numerical tolerance. This cannot establish physical gain.

## 7. Lessons log

The initial acceleration example distinguishes absolute from relative motion.
Retain the original time origin so the ground and oscillator records align.

## 8. Ownership

The seismic maintainer owns the algorithms. The analyst selects the baseline
window, layer idealisation, oscillator parameters and accuracy criterion.

## 9. Dependencies and implementation inventory

See the [reader pack](../readers/docs/agent-pack.md) for SI conversion and
the [preprocessing pack](../response_spectrum/docs/agent-pack.md) for filtering
and trapezoidal integration. Neither step calls the oscillator solver.

## 10. Coverage and open items

NOT_EVALUATED — SESAME (2004) H/V reliability and clear-peak criteria, H/V window
rejection, and StationXML and miniSEED response-metadata reading (#1186); site calibration and design-spectrum compliance. The clause and
paper bases named in `design_spectra.py`, `scaling.py`, `matching.py` and `hvsr.py` are assumed,
not checked against the publications. In `hvsr.py` these are the Nakamura (1989) H/V
ratio and the Konno and Ohmachi (1998) weight formula; its ddof = 1 window statistic is
the module's choice, not taken from Cox et al. (2020). The elastic
spectrum is not yet wired into the response-spectrum workflow report. The preprocessing router supplies no limit.
