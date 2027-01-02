# Motion forecast module report

The [module report](index.html) reviews the core of `src/digitalmodel/motion_forecast`
(conventions, models, RAO adapter, reconstruction, governing quantities,
criteria and the rolling decision). It works one synthetic wave component by
hand through a two-period RAO test file to the crane-tip vertical velocity and
the go/no-go lead times, and sweeps the wave amplitude. It covers grid bounds,
finite criteria and harmonic derivatives. Section 8 lists the unresolved limitations.

Revision D reviews `wave_source`, the synthetic phased-sea fallback: one bin
carries the variance Hs^2 / 16, worked by hand, and two input faults are fixed
(F12: zero or non-integer component counts; F13: a non-finite heading).

Revision E checks the group-arrival time spread from `wave_forecast` for two
equal components (1000 / g = 101.971621 s for a 1000 m aperture). The prediction
horizon is NOT_EVALUATED. Three input faults are fixed (F14: zero frequency bins; F15: a non-finite
mean heading; F16: a NaN aperture or an energetic fraction outside (0, 1]).

Revision F fixes F7: `GridRAO(..., mirror_xz=True, phase_origin_y_m=0)` extends a 0-180 deg RAO
to the port side for an xz-symmetric hull with both the RAO origin and phase
origin on the centreline. Sway, roll and yaw change sign and must vanish at
0 and 180 deg. Mirroring requires distinct headings and one OrcaFlex YAML
direction block per heading, even when the file lists `Headings` separately.
A repeated period within a block prevents mirroring in either row order.
A grid supplied in memory with repeated frequencies (within 1e-9 relative)
is also refused for mirroring.
Ordinary reads keep the last row for each direction and frequency.
For explicit `Frequencies` or `Periods`, the reader matches each distinct row
frequency to one unique node within 1e-9 relative tolerance. Zero matches
only zero. Missing period rows can still leave zero-filled cells.
At 90 deg, yaw of 0.2 with a phase of 100 deg gives 0.2 with a phase of
-80 deg at 270 deg.

Revision G reviews `measured` and `measured_source`: a 20 s window on a
record from 100 to 160 s at 1 s keeps 21 samples, worked by hand, and three
input faults are fixed (F17: an infinite time stamp; F18: a NaN or boolean
window length; F19: a negative, NaN or infinite `noise_std`).

Revision H reviews `reference_compare`: a 1 m, 10 s cosine against s times
itself gives nrmse = |1 - s| in each 20 s bin. Before F20, a NaN phase or
heading or an infinite amplitude returned NaN in populated bins.
`amplitude=True` was read as 1 m and could give zero error against the
matching cosine. The comparator now rejects all these inputs.

Revision `I` reviews `recalibrate`: a measured heave of 2 x + 0.5 against the
forecast x gives gain 2 and bias 0.5, worked by hand, and F21 is fixed (a DOF
with no finite measured and forecast pair is refused instead of giving NaN
gain, bias and RMSE).

Revision J reviews `reconcile`: heave 2t + 0.5 against a forecast of t gives
the seam offset 8.5 m, bias 5.5 m and RMSE sqrt(239.75 / 7), and linear
resampling of t squared gives roll bias -3/7, worked by hand. F22 is fixed
(`min_overlap_samples` shall be an integer >= 1); F23 (NaN residuals without
a warning) stays open.

Revision K fixes F23: `overlap_error` drops an aligned pair with a non-finite
measured or resampled forecast value and counts it in `dropped_samples`. With the heave sample
at 5 s lost, the heave bias is 33 / 6 = 5.5 m and the RMSE sqrt(209.5 / 6),
worked by hand.

Revision L works `measured_status` by hand: helideck inclination 5 deg against
caution 3 and limit 4 deg is NO_GO, a latest 3 deg stays GO, and heave
0, 0, 0, 0.6, 1.4 m gives 0.9 m/s at 4 s (MARGINAL). F24 is open: an earlier
dropout leaves the measured state GO.

Revision M works `top_tension` by hand: m 10 000 kg on k 40 000 N/m with zeta
0.05 gives wn 2 rad/s, transmissibility sqrt(101) at resonance and a steady
tension amplitude of 13 320 N per metre of heave at 1 rad/s. A 2 m heave at
resonance goes slack and the DAF is flagged not valid. No defect is found.

Revision N works `irf` by hand: a flat 0.5 m/m heave RAO to 6 rad/s has
h(0) = 3 / pi per second, and a 0.5 m, 10 s wave gives 0.25 m at 60 s. A
lightly damped resonance is refused at tau_max 60 s. F25 is fixed: a DOF
listed twice was summed twice and is now refused.

Revision O works `cummins` by hand: a constant kernel of 2000 N/m acts as an
added stiffness, so a step of 8000 N on 2000 kg and 6000 N/m gives
x = 1 - cos(2 t) m, peak 2 m. A flat damping of 500 to 3 rad/s gives
K(0) = 3000 / pi, and Ogilvie's relation returns A_inf = 2000 within 0.012 %.
No defect is found.

Revision P works `workflow` by hand: the generic RAO at resonance has
amplitude 1 / (2 zeta), lagging by 90 deg, times its roll-off and wave-number
factors (heave 1.979656 m/m,
pitch 3.126409 deg/m, roll 11.910291 deg/m). The report rounds resonance
amplitudes and significant motions to 12 decimal places so that differences
in the last binary digits do not affect a rebuild. Two findings are open: F26, an
empty config runs a built-in sea, and F27, the generic RAO ignores the heading.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_motion_forecast_module_report.py --output-dir docs/reports/modules/motion_forecast
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_motion_forecast_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare sampled crossing times with higher-rate measurements to quantify missed peaks.

Compare directional responses with measured motions over a range of wave headings.
