# Fatigue benchmarks from published worked examples

**Rainflow counting, zero-crossing and peak rates, and the narrow-band,
Wirsching-Light, Benasciutti-Tovo and Dirlik damage methods reproduce the worked
examples published on vibrationdata.com. One digitalmodel defect shows up, in
`digitalmodel.fatigue.spectral_fatigue`; it was already known
([#2583](https://github.com/vamseeachanta/digitalmodel/issues/2583)) and is fixed in
open [PR #4273](https://github.com/vamseeachanta/digitalmodel/pull/4273), which took
over #4326. Every other mismatch is at the source and is explained below, except two small ones.**

Tests: `tests/fatigue/test_published_benchmarks_vibrationdata.py`
([#4809](https://github.com/vamseeachanta/digitalmodel/issues/4809)).

## Sources and licence

All by Tom Irvine, read 18 Dec 2026.

| Key | Title | Used for |
| --- | --- | --- |
| RF | [Rainflow Cycle Counting in Fatigue Analysis, Rev B (2018)](http://www.vibrationdata.com/tutorials2/rainflow_counting_revB.pdf) | Tables 1 and 4; Figure A-1 |
| SM | [Spectral Moments Notes (2015)](http://www.vibrationdata.com/tutorials2/spectral_moments_notes.pdf) | Examples 1 and 2 |
| EP | [Estimating Fatigue Damage from Stress Power Spectral Density Functions, Rev A (2014)](http://www.vibrationdata.com/tutorials2/estimate_fatigue_psd.pdf) | Tables 1 to 4; Appendix C |
| DX | [Experimental Verification of the Dirlik Fatigue Cycle Method, Rev A (2014)](http://www.vibrationdata.com/tutorials2/Dirlik_examples.pdf) | Tables 1 and 2 |
| PD | [Random Vibration Response Peak Distribution (2026)](https://blog.vibrationdata.com/2026/08/02/random-vibration-response-peak-distribution/) | Irregularity factors, Dirlik coefficients, damage ratios |
| NR | [Notes on Random Vibration Fatigue (2008)](http://www.vibrationdata.com/tutorials_alt/fatigue_random_R.pdf) | Appendix C |
| KU | [Dirlik Fatigue Damage with Non-Gaussian Stress (2026)](https://blog.vibrationdata.com/2026/07/02/dirlik-fatigue-damage-with-non-gaussian-stress-kurtosis-correction-for-stationary-processes-vibrationdata-blog/) | Section 6 |

**Licence: none found.** The pages, the seven documents and the four scripts
checked state no licence or permission. The blog footer reads "© 2026
Vibrationdata Engineering Blog". No code, text or figure was copied. The tests hold
only published inputs and answers; the calculations were written for this repository.

## What matches

| Check | Published | digitalmodel | Tolerance and reason |
| --- | --- | --- | --- |
| RF Table 1, 7 rows of range, mean and cycles | 9 / 8 / 8 / 6 / 4 / 4 / 3 | same, 4 counters | exact: integers and halves |
| RF Figure A-1, 15-point wavelet | every segment a half cycle | same, 4 counters | exact |
| RF Table 4, binned cycles | 0.5, 1.5, 0.5, 1, 0.5 | same | exact |
| SM Example 1, zero and peak rates | 200 and 231 Hz | 199.7 and 231.3 Hz | 0.25 %: printed to 1 Hz |
| SM Example 2, zero and peak rates | 260 and 368 Hz | 261.1 and 369.7 Hz | 1 %: see item 7 |
| PD irregularity factor, four systems | 0.894, 0.785, 0.574, 0.648 | same | 0.0005: last printed digit |
| PD six Dirlik coefficients | four decimals | same | 0.0001 |
| PD Dirlik / narrow-band damage, m = 3 to 9 | 0.975 to 0.978 | 0.972 to 0.977 | 0.5 %: two rounded entries and a counted rate |
| EP stress RMS, three spectra | 4.91, 6.64, 6.58 ksi | 4.91, 6.63, 6.58 ksi | 0.2 % |
| EP narrow-band damage, 8 of 9 entries | 0.00139 to 0.0488 | 0.2 to 0.8 % lower | 2 %: RMS rounding raised to the power m |
| EP Benasciutti-Tovo damage, 8 of 9 entries | 0.00118 to 0.0320 | 0.2 to 1.2 % lower | 2 % |
| EP Wirsching-Light damage, 8 of 9 entries | 0.000867 to 0.0303 | 0.5 to 3.3 % lower | 4 %: see item 6 |
| EP Dirlik damage, m = 3.5 | 0.00377, 0.0199, 0.0196 | 0.4 to 0.6 % higher | 2 % |

The rod stress PSDs in EP are not digitised. They follow in closed form from the
rod length, sound speed, area, damping and force in EP Appendix C, and the published
RMS values confirm them. The tutorials put S-N strength on stress amplitude; this
repository uses range, so strengths are multiplied by `2**m`.

Three counters (`calm_buoy`, `fapps_counting`, `struct_fatigue`) are not tested here.
`counting_contract.py` already records that they under-count cycle ranges, and they
refuse damage calculations.

## Mismatches, and which side is right

| # | Item | Right side | Why |
| --- | --- | --- | --- |
| 1 | `fatigue.spectral_fatigue` rates from a PSD in Hz: 31.8 and 36.8 Hz against 200 and 231 Hz | **Source** | `compute_spectral_moments` integrates in Hz and `nu_0`, `nu_p` divide by 2*pi again. Damage comes out 6.28 times too low (#2583). |
| 2 | `fatigue.spectral_fatigue.dirlik_damage` coefficients | **Source** | The bandwidth epsilon is used where Dirlik uses alpha2. Given correct moments, damage against the published values is 3 % to 33 % high in EP Examples 2 and 3. In Example 1 it is 8 times high at m = 3.5 and thousands of times high at m = 9.25 (#4275). |
| 3 | EP Dirlik damage at m = 6.54 and 9.25: digitalmodel is 5 % and 17 to 18 % higher | **digitalmodel** | digitalmodel evaluates the full integral of the source's Eq. (A-11). Stopping at 4 sigma amplitude recovers the five entries tested within 0.6 %, so the source appears to use a finite histogram. The 4 sigma limit is inferred, not stated there. |
| 4 | DX Dirlik damage index: digitalmodel is 7 % higher in both examples | **digitalmodel** | Same equations, but the source interpolates cycles from a histogram. digitalmodel is nearer the source's own rainflow result in both cases (10 % and 2 % below it, against 16 % and 9 %). |
| 5 | NR damage R: source is 1.253 times higher | **digitalmodel** | NR Eq. (7) holds for even n but is used with n = 5. The factor is exactly sqrt(pi/2). The correct Rayleigh value for b = 4 is `8*rms**4`. |
| 6 | EP Wirsching-Light, m = 3.5: digitalmodel is 1.9 to 3.3 % lower | Not settled | digitalmodel follows the source's Eqs. (9) to (11), and the other slopes agree within 1.8 %. EP Eq. (10) also prints 0.0926 for 0.926. |
| 7 | SM Example 2: digitalmodel is 0.5 % higher | Not settled | The source's RMS (14.5 G) is also 0.4 % below the 14.56 G its inputs give. A coarser frequency grid does not explain it. |
| 8 | EP Table 4, stainless column: digitalmodel is 3.6 to 3.8 % higher in every row | Scale only | A common factor means a different stress level or strength at the source. Ratios between methods agree within 0.5 %. |
| 9 | KU damage rate 9.09e-16 per s: digitalmodel is 2.76e-15 | **digitalmodel** | The source leaves out `2**(b/2)` on the two Rayleigh terms and misprints Q (0.700; its own formula gives 0.120). Counting a simulated record with the same PSD gives 2.77e-15 to 2.80e-15. |
| 10 | KU life "34.8 years" | Neither used | 1 / 9.09e-16 s is 34.9 million years. |

Items 1 and 2 are marked as expected failures, not strict, so PR #4273 and these tests
can merge in either order. With that PR's module in place all five pass. The marks
should then be removed.

Until PR #4273 merges, use `digitalmodel.structural.fatigue.frequency_domain` for PSD
fatigue with Dirlik or narrow-band. Both pass every check here that applies to them.

### A name to watch

`SingleMomentMethod` is the narrow-band method: it uses m0 and m2, and it matches the
narrow-band rows. In the literature, and in EP Eq. (13), "single moment" means the
Lutes-Larsen method, which uses the moment of order 2/m and gives up to 28 % less damage
in these examples. The damage estimate is therefore the higher of the two; the
name misleads.

## Gap: shock response spectrum

**Not in digitalmodel, and not worth adding now.** A search of `src/` finds no shock
response spectrum code. It serves base-shock problems: equipment qualification,
pyroshock, transport drops and underwater shock. The current modules cover wave, vortex and
operational loading, where fatigue and extreme response govern. No open issue other than #4809 asks
for it.

Add it when a project brings a measured or specified shock pulse. It is a small job: a
single-degree-of-freedom recursive filter over a list of natural frequencies, checked
against the closed-form half-sine response.

Other published methods not in digitalmodel are Lutes-Larsen single moment, Ortiz-Chen,
alpha 0.75 and Zhao-Baker. EP Tables 2 to 4 already hold answers for all four if one is
added. Lutes-Larsen would be first: it is one line and would settle the name above.
