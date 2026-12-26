# VIV analysis: method selection

Issue 204 (WRK-5063). Companion to `viv-analysis-literature.md`.

## Comparison

| Criterion | DNV-RP-F105 screening and response | SHEAR7-type modal (power-in) | Wake oscillator | CFD |
|-----------|------------------------------------|------------------------------|-----------------|-----|
| Structure | Free span, tubular member, single dominant mode | Long riser, many modes, sheared current | Cylinder, one or few modes | Any geometry |
| Input | Geometry, mass, damping, current, f_n | Mode shapes, current profile, damping, lift coefficients | Mass ratio, damping, empirical coefficients | Mesh, turbulence model |
| Output | A/D per direction, stress range, damage | Modal amplitudes, spatial damage | Time-history of amplitude | Forces, wake, amplitude |
| Cost | Seconds, closed form | Minutes, licensed program | Seconds | Hours to days per case |
| Hand-checkable | Yes | No | Partly | No |
| Repository status | Implemented (`subsea/pipeline/free_span`, `subsea/viv_analysis`) | Mode finder only (`subsea/viv_tools`) | Not implemented | Separate CFD domain, no VIV case |
| Main limit | Single mode; calibrated for spans | Licensed; lift data dependent | Coefficients fitted per case | Cost, Reynolds scaling |

Table 1. Method comparison.

## Selection

| Role | Method | Rationale |
|------|--------|-----------|
| Primary (spans, tubulars, screening) | DNV-RP-F105 reduced-velocity screening and response model, with Miner damage | Closed form, hand-checkable, already implemented; the amplitude formulae are pinned by the worked-example tests |
| Primary (long risers) | SHEAR7-type modal analysis | Only approach in the register that represents multi-mode, sheared-current lock-in; runs externally |
| Fallback | Screening by lock-in reduced velocity V_r = U/(f_n D) with the lock-in band, then FE modal frequencies | Needs only frequencies and current, no response coefficients |
| Research cross-check | Wake oscillator (Facchinetti coupling) | Reproduces trends cheaply; coefficients not design values |
| Not selected | CFD for riser-length fatigue | Cost; use only to obtain section coefficients |

Table 2. Primary method and fallback. The primary method for riser-length
prediction is not established in this repository because no multi-mode solver or
SHEAR7 result is held.

## Worked example

Input: 273.100 mm OD, 12.700 mm wall, pinned-pinned span L = 45.000 m, seabed gap
0.300 m, current 0.500 m/s, submerged weight 850.000 N/m, other inputs per
`PipeSpanInput` defaults (E = 207 GPa, gamma_on_CF = 1.2, gamma_on_IL = 1.1).

| Quantity | Hand calculation | Computed |
|----------|------------------|----------|
| f_n (CF, IL) | repository beam-with-added-mass model | 0.244 Hz |
| V_r,CF = U/(f_n D) | 0.5 / (0.2438 x 0.2731) | 7.509 |
| CF onset V_r | 3.0 x 1.0 / 1.2 | 2.500 |
| K_s | repository stability parameter | 0.397 |
| R_k = 1 - 0.15 K_s | 0.9405 | 0.9405 |
| CF peak V_R,1 = 7 - (7 - V_r,onset)/1.15 x (1.3 - A_Z,1/D) | 7 - 4.5/1.15 x (1.3 - 0.9) | 5.435 |
| A_CF/D | 0.8465 + (0.2822 - 0.8465)(7.509 - 5.435)/(16 - 5.435) | 0.736 |
| S = 2 C4 D (D - t) E (A/D) / L^2, C4 = 4.93 | 2 x 4.93 x 0.2731 x 0.2604 x 207e9 x 0.7357 / 45^2 | 52.731 MPa |
| A_IL/D | V_r,IL = 7.509 exceeds V_r,end = 4.183 | 0.000 |

Table 3. Worked example, verified by `tests/subsea/viv_study/test_viv_worked_examples.py`.

The computed fatigue life is 0.393 years at constant 0.5 m/s, and the span length 45.000 m is 3.00 times the allowable length of 14.977 m
from the in-line VIV screen (DNV-RP-F105, February 2006, Sec. 2.3.3). Fatigue acceptance is not established, because a design
life requires a current-occurrence distribution rather than one constant speed.

`examples/viv/viv_worked_example.py` sweeps current from 0.05 to 1.50 m/s and writes
`viv_response_fatigue.png` and `viv_worked_example.csv`. On the 0.05 m/s grid,
cross-flow A/D is largest, 0.816, at 0.40 m/s (V_r = 6.01); the model peak 0.8465 lies
at V_R,1 = 5.435 (about 0.36 m/s). A/D decays towards 0.282 beyond V_r = 16; in-line
response occurs only for 0.1-0.25 m/s.

![Amplitude and damage versus current](viv_response_fatigue.png)

## Validation status

- Amplitude and stress formulae: pinned by hand calculation (12 tests). Two further
  tests hold Table 3, the life sentence and the sweep CSV to the current solver.
- S-N and damage: regression-pinned only; independent check against DNV-RP-C203
  tables is not established here.
- Beyond V_r = 16 the implementation holds the A_CF plateau at 0.3 R_k; whether
  F105 prescribes this plateau or zero response is not verified against the document.
- No SHEAR7, VIVA or CFD comparison is held.
