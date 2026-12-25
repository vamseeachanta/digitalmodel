# VIV digital twin: measured against predicted damage (worked example)

**Answer.** On a synthetic record of mode 1 at A/D = 0.3, the measured damage per hour is 2.289e-04 against a predicted 5.426e-04 at A/D = 0.4. The ratio is 0.422 = (0.3/0.4)^3. With seeded gauge noise, the held-out sensor error is 14.1 % and the ratio becomes 0.480. Reproduction of a public measured dataset is not established: no open dataset of a riser in a current was found. The one open dataset (Glasgow 1412, CC BY 4.0) is vibration from gas and liquid flowing inside a jumper, not VIV from a current.

Script: `examples/subsea/viv_digital_twin_worked_example.py`. Test: `tests/subsea/viv_analysis/test_viv_twin_worked_example_5831.py`. Issue #5831, step 4.

## Method

1. **Screen** the member for the current: `VIVScreening.screen_member`. The natural frequency includes added mass. The current is set so that V_r = 6 (cross-flow lock-in band [3, 16], DNV-RP-C205 Sec. 9.1.7, October 2010 edition).
2. **Measure** (synthetic): strain at seven gauges at x = 5, 12, 19, 26, 33, 40 and 47 m. The response is mode 1, `eps = r w''` with `w = A sin(pi x/L) cos(2 pi f_n t)`, A = 0.3 D. The record is 100 cycles at 40 samples per cycle. In the noisy case each sample gets Gaussian noise with standard deviation 1e-5 (seed 5831).
3. **Reconstruct**: `modal_reconstruction.reconstruct_strain` fits modes 1 to 3 to the gauges and returns strain at 201 points along the length. `held_out_strain_error` leaves out the gauge at 26 m, fits the rest and compares at 26 m.
4. **Damage**: `measured_damage.strain_damage_rate` applies rainflow counting to `E * strain` at every point, uses DNV-RP-C203 curve D in air (log a1 = 12.164, m = 3, 2011 edition) and returns damage per hour. The governing point is the one with the highest rate.
5. **Compare**: `measured_damage.compare_with_prediction` computes the crown stress range at the screened mode for the stated A/D and the rate f_n x 3600 / N.

## Inputs

| Item | Value |
|---|---|
| Tube | steel, pinned-pinned, L = 50 m, D = 0.5 m, t = 0.02 m, E = 207 000 MPa, 7850 kg/m3 |
| Natural frequency, mode 1 (calculator) | 0.4029 Hz |
| Current (V_r = 6) | 1.2087 m/s, lock-in |
| Measured response (synthetic) | mode 1, A/D = 0.3 |
| Predicted response (stated) | A/D = 0.4 |

Table 1. Inputs of the worked example.

## Results

| Case | Held-out error | Governing x | Measured damage / h | Predicted damage / h | Measured / predicted |
|---|---|---|---|---|---|
| No noise | 0.0 % (roundoff) | 25 m | 2.289e-04 | 5.426e-04 | 0.422 |
| Gauge noise 1e-5 | 14.1 % | 25 m | 2.603e-04 | 5.426e-04 | 0.480 |

Table 2. Measured against predicted damage per hour. The predicted crown stress range is 81.72 MPa (A/D = 0.4); the measured range in the noise-free case is 61.29 MPa (A/D = 0.3).

**Hand check (no noise).** S = 2 E r A (pi/L)^2 gives 61.29 MPa at A/D = 0.3 and 81.72 MPa at A/D = 0.4. Both have N < 1e7, so both lie on the m = 3 branch: N = 10^(12.164 - 3 log10 S). The damage per hour is f_n x 3600 / N. The ratio is (61.29/81.72)^3 = 27/64 = 0.421875, and the script returns that value to within roundoff.

**Reading the noisy case.** The 14.1 % held-out error has two parts. The first is the held-out gauge's own noise: RMS 9.85e-6, or 9.4 % of the RMS strain it records (1.051e-4). The second is the error of the six-gauge fit at 26 m: RMS 1.12e-5, or 10.7 %. Its noise gain, phi^T (A^T A)^-1 phi, is 1.23, so it is larger than the noise of one gauge. Together they give 1.486e-5, which is 14.1 %. Theory gives sqrt(1 + 1.23) x 1e-5 / 1.045e-4 = 14.3 %. More than half of the error variance (57 %) comes from the reconstruction itself at a point that has no gauge. So the held-out error measures the fit as well as the gauge noise floor.

At the governing point (x = 25 m), all seven gauges are used and the noise gain is lower (0.56). The noise adds 364.5 small rainflow cycles there. All are below 10 MPa, and together they carry less than 1e-6 of the damage. The whole rise comes from the 100 main cycles. Their range of 61.29 MPa becomes a spread from 60.11 to 69.33 MPa, with a cube-mean of 63.98 MPa. (63.98/61.29)^3 = 1.137, which is the 14 % rise in the measured rate. A real record carries the same bias, so the gauge noise floor should be stated with every measured damage rate.

## Limits

- The record is synthetic. It checks the chain and the arithmetic, not the physics of VIV. The A/D of the prediction is an input, not an output of a response model.
- Sinusoidal modes only (uniform section and tension). One plane per call. Acceleration channels go through `measured_acceleration` (not used here).
- Curve D in air with no thickness correction or SCF. These are example choices, not a design basis.
- Running the script needs the DNV-RP-C203 citation page in the wiki named by `LLM_WIKI_PATH`. The test supplies that page from `tests/subsea/viv_analysis/conftest.py`.

## Still open on #5831

- Reproduce one public dataset of a riser in a current. Glasgow 1412 (CC BY 4.0) does not qualify: its riser is a curved jumper in air excited by internal gas-liquid flow (its README lists gas and liquid superficial velocities), so there is no current to predict from. The MIT DHL03 and Miami II records are in a current, but their download needs a signed electronic acknowledgment. See `measured-viv-datasets.yaml`.
- The Deckhand MCP tool (step 5) waits for the second reader's review.
