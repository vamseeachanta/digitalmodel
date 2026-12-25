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
| `DesignSpectrum` | Periods (s), design spectral acceleration Sa (g) and corner periods T0, TS, TL (s) | [src/digitalmodel/seismic/design_spectra.py:L42-L50] |
| `asce7_design_spectrum` | Periods (s), SDS and SD1 (g) and TL (s) to the ASCE 7 two-period design spectrum | [src/digitalmodel/seismic/design_spectra.py:L44-L78] |
| `Ec8Spectrum` | Periods (s), elastic spectral acceleration Se (g), soil factor S, corner periods TB, TC, TD (s) and damping correction eta | [src/digitalmodel/seismic/design_spectra.py:L104-L114] |
| `ec8_elastic_spectrum` | Periods (s), ag (g), ground type, spectrum type and damping (%) to the Eurocode 8 horizontal elastic spectrum | [src/digitalmodel/seismic/design_spectra.py:L117-L185] |
| `ElastoplasticResult` | Time, relative motion, restoring force per mass, permanent set (SI) and ductility demand | [src/digitalmodel/seismic/inelastic.py:L41-L57] |
| `integrate_elastoplastic_sdof` | Uniform time, ground acceleration, period, yield displacement and damping to elastic-perfectly-plastic motion history | [src/digitalmodel/seismic/inelastic.py:L60-L155] |
| `ConstantDuctilitySpectrum` | Per-period strength ratio fybar, reduction factor Ry, yield displacement and pseudo-acceleration, elastic SD and achieved ductility (SI) | [src/digitalmodel/seismic/inelastic.py:L180-L197] |
| `constant_ductility_spectrum` | Uniform time, ground acceleration, periods, target ductility and damping to the largest strength reaching that ductility at each period | [src/digitalmodel/seismic/inelastic.py:L178-L288] |
| `ElasticLayerAmplitude` | Surface/outcrop amplitude ratio and status | [src/digitalmodel/seismic/elastic_layer.py:L65-L69] |
| `elastic_layer_amplification` | Frequency (Hz), thickness (m) and shear speed (m/s) to ratio and status | [src/digitalmodel/seismic/elastic_layer.py:L72-L130] |
| `layer_on_rock_transfer` | Frequencies (Hz), damped soil layer and damped rock to complex surface/outcrop transfer function | [src/digitalmodel/seismic/site_response.py:L52-L103] |
| `layered_column_transfer` | Frequencies (Hz), n damped layers and damped rock (property arrays, rock last) to complex surface/outcrop transfer function | [src/digitalmodel/seismic/site_response.py:L116-L178] |
| `propagate_outcrop_record` | Rock-outcrop record, time step (s) and layer thickness (m), shear speed (m/s), damping and density (kg/m³) to surface motion | [src/digitalmodel/seismic/site_response.py:L213-L254] |
| `layer_strain_stress` | Outcrop acceleration (m/s²), time step (s) and layer properties to mid-depth shear strain and stress (Pa) of each layer | [src/digitalmodel/seismic/site_response.py:L257-L326] |
| `equivalent_linear_column` | Outcrop acceleration (m/s²), time step (s), small-strain column and G/Gmax and damping curves to strain-compatible speeds, damping, strains and stresses (Pa) | [src/digitalmodel/seismic/site_response.py:L357-L444] |
| `SpectrumScaling` | Scale factor, log-space misfit and scaled record ordinates | [src/digitalmodel/seismic/scaling.py:L48-L54] |
| `scale_to_target_spectrum` | Record and target spectral ordinates (one shared unit) and optional weights to one amplitude scale factor | [src/digitalmodel/seismic/scaling.py:L66-L105] |
| `SuiteSelection` | Kept record indices, scale factors, misfits, scaled rows, geometric-mean spectrum and suite misfit | [src/digitalmodel/seismic/scaling.py:L108-L122] |
| `select_suite` | Record spectra (one row each), target, count, optional weights and factor limits to the best-fitting scaled suite | [src/digitalmodel/seismic/scaling.py:L130-L197] |
| `SpectralMatch` | Matched acceleration and PSA at the target periods (m/s²), largest abs ln misfit, iterations and converged flag | [src/digitalmodel/seismic/matching.py:L36-L44] |
| `match_to_target_spectrum` | Uniform time, ground acceleration, periods (s), target PSA (m/s²), damping and ln tolerance to a wavelet-adjusted matched record | [src/digitalmodel/seismic/matching.py:L64-L133] |
| `AccelerogramRecord` | Immutable SI snapshots and source identity | [src/digitalmodel/seismic/readers/ascii.py:L17-L101] |
| `AccelerogramRecord.npts` | Number of samples | [src/digitalmodel/seismic/readers/ascii.py:L82-L83] |
| `AccelerogramRecord.dt_s` | Sampling interval (s) | [src/digitalmodel/seismic/readers/ascii.py:L86-L89] |
| `AccelerogramRecord.pga_m_s2` | Peak absolute acceleration (m/s²) | [src/digitalmodel/seismic/readers/ascii.py:L92-L93] |
| `AccelerogramRecord.pga_g` | Peak absolute acceleration in g | [src/digitalmodel/seismic/readers/ascii.py:L96-L97] |
| `AccelerogramRecord.acceleration_g` | Acceleration samples in g | [src/digitalmodel/seismic/readers/ascii.py:L100-L101] |
| `read_ascii_accelerogram` | ASCII file and sampling metadata to one record | [src/digitalmodel/seismic/readers/ascii.py:L104-L127] |
| `KinematicResult` | Record, time series, summary and processing chain | [src/digitalmodel/seismic/response_spectrum/calculations.py:L38-L131] |
| `compute_kinematics` | Record and processing choices to corrected motion history | [src/digitalmodel/seismic/response_spectrum/calculations.py:L134-L163] |
| `render_report` | Kinematics and provenance to HTML or output path | [src/digitalmodel/seismic/response_spectrum/render.py:L30-L59] |
| `router` | Preprocessing configuration to CSV, HTML and screening metadata | [src/digitalmodel/seismic/response_spectrum/workflow.py:L16-L47] |
| `MDOFResult` | Time, relative motion and absolute acceleration in SI, one column per DOF | [src/digitalmodel/seismic/mdof.py:L26-L37] |
| `integrate_mdof` | Uniform time, ground acceleration, mass, damping and stiffness matrices and influence vector to motion history | [src/digitalmodel/seismic/mdof.py:L40-L113] |
| `PeakGroundMotion` | PGA (m/s²), PGV (m/s) and PGD (m) | [src/digitalmodel/seismic/peak_motion.py:L27-L33] |
| `peak_ground_motion` | Increasing time and acceleration, integrated from rest by the trapezoidal rule without baseline correction, to PGA, PGV and PGD | [src/digitalmodel/seismic/peak_motion.py:L36-L68] |
| `SDOFResult` | Time, relative motion and absolute acceleration in SI | [src/digitalmodel/seismic/sdof.py:L37-L50] |
| `integrate_sdof` | Uniform time, ground acceleration, period and oscillator settings to motion history | [src/digitalmodel/seismic/sdof.py:L53-L162] |
| `ResponseSpectrum` | Periods (s), damping ratio, SD (m), PSV (m/s), PSA and SA (m/s²) | [src/digitalmodel/seismic/spectrum.py:L45-L54] |
| `elastic_response_spectrum` | Uniform record, periods and damping ratio to elastic spectrum | [src/digitalmodel/seismic/spectrum.py:L57-L107] |
| `IntensityMeasures` | PGA (m/s²), Arias intensity and CAV (m/s), D5-95 (s) | [src/digitalmodel/seismic/spectrum.py:L127-L134] |
| `intensity_measures` | Record and gravity to peak, cumulative and duration measures | [src/digitalmodel/seismic/spectrum.py:L137-L171] |
| `housner_spectrum_intensity` | Record and damping ratio to Housner SI (m), PSV integrated over 0.1–2.5 s | [src/digitalmodel/seismic/spectrum.py:L174-L207] |

Table 1. Public definitions and their implementation.

## 3. Method and governing sources

`baseline.py` subtracts the leading-window mean or a least-squares polynomial.
`elastic_layer.py` derives the undamped displacement ratio 1/|cos(2πfh/Vs)|
for a free surface and rigid base referenced to rock outcrop motion.
`site_response.py` derives the damped linear transfer function
1/(cos(k*h)+iα*sin(k*h)) for one layer on elastic rock, and its n-layer wave-amplitude recursion
(the SHAKE linear step); `propagate_outcrop_record` applies it to a record and
`equivalent_linear_column` iterates it to strain-compatible properties.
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

NOT_EVALUATED — bilinear (post-yield stiffness) hysteresis, multilayer
transfer, site calibration and design-spectrum compliance. The elastic
spectrum is not yet wired into the response-spectrum workflow report. The preprocessing router supplies no limit.
