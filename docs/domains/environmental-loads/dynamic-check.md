# Dynamic check on a unit member

Use a dynamic response calculation when the natural period lies in energetic
wind or wave bands. For the synthetic 200 s oscillator at 1% damping, wind
produces a peak response 2.244 times the static response to steady 30 s wind,
although peak wind load alone is only 1.436 times that steady load. At 20%
damping the response ratio falls to 1.051: the system filters the gust.
The respective dynamic/static-peak ratios are 1.568 and 0.735. These are
finite-record comparisons, not design factors or a mooring design.

Synthetic engineering reference study, revision 1, 21 December 2026.
Issue #5003, method step 4. Capacity, allowable displacement, safety margin
and governing jurisdiction are **not established**; project resistance,
geometry, measured conditions and acceptance criteria are missing.

## Basis and method

One translational coordinate receives the full force on the normalized member.
Mass m = 1000 kg remains fixed. Stiffness k = m (2 pi/Tn)^2 varies from
39478.418 N/m at Tn = 1 s to 0.986960 N/m at Tn = 200 s. Damping
c = 2 zeta m (2 pi/Tn), in N s/m, uses zeta = 1, 2, 5, 10 and 20%.
Periods are 1, 2, 5, 10, 16, 20, 50, 100, 150 and 200 s. No member section
or modal mass is inferred from these synthetic normalization choices.

The equation is m x'' + c x' + k x = F(t). The existing
`digitalmodel.seismic.sdof.integrate_sdof` average-acceleration Newmark
solver is reused by supplying ground acceleration -F/m. Only its displacement
output is used; its base-motion absolute acceleration is not applicable to
this force mapping. Linear superposition supplies the combined response.
No second time-integration engine is added.

Wind acts on 1 m2 at 10 m, with Cf = 1 and air density 1.225 kg/m3.
The [wind basis](../wind/mooring-wind-basis.md) supplies the 30 s reference:
60 kn = 30.866640 m/s and F30 = 583.559 N. The existing Froya conversion
gives the one-hour mean 24.822786 m/s. NPD random-phase records use PCG64
seeds 0 through 9 and the existing `wind.mooring.spectrum_series` engine.
The registered NPD basis is API RP 2SK, third edition (2005), Appendix B,
B.2.1 p59; the 30 s comparator is OCIMF MEG4 (2018), 3.2.2 p49-50 and
9.3.4.1 p208. These locators establish the load basis, not a dynamic acceptance rule.
No standard text is reproduced.

Source speed samples are spaced 0.5 s apart, with zero DC fluctuation and
Nyquist bin. Force is 0.5 rho U^2 Cf A, then interpolated linearly between
source samples. The mean force is 384.319 N, including velocity variance;
it is not simply the force at mean speed. The peak is 837.750 +/- 39.145 N
(sample standard deviation across ten seeds), range 782.634 to 891.450 N.
No spatial coherence, aerodynamic admittance, clipping or gust-target
renormalization is applied. High-frequency force content is source-grid limited.

The [combined-load basis](combined-loads.md) supplies the water case:
1 m diameter, 100 m depth, uniform current 1 m/s, H = 2 m, absolute T = 16 s,
water density 1025 kg/m3, Cd = Cm = 1. Existing Airy kinematics include
Doppler shift, fixed-frame acceleration and Morison drag on combined velocity.
Integration stops at still water level, without stretching. A 64-point depth
quadrature supplies a 4096-interval periodic force table. All forces act along
one axis. The combined case adds gusting wind to this wave-current force;
it does not add separate wave and current maxima. The regular water case is
deterministic, so its repeated seed rows have zero physical scatter.

## Results

For each record, xpeak = max |x| and Fpeak = max |F|. Reported amplification
is Apeak = k xpeak/Fpeak and A30 = k xpeak/F30. Ratios are calculated per
seed before averaging. A30 for water and combined cases uses wind alone in
the denominator for a common normalization; it is not their resonance factor.
The CSVs retain signed means, absolute peaks, sample SD, minimum and maximum.

<!-- generated:dynamic-summary -->
| Case | T (s) | Damping | Mean x (m) | Peak x (m) | Peak/static peak, mean +/- SD | Peak/static 30 s, mean +/- SD |
|---|---:|---:|---:|---:|---:|---:|
| wind | 16 | 1% | 2.4921 | 10.311 | 1.9033 +/- 0.1863 | 2.7249 +/- 0.2000 |
| wave_current | 16 | 1% | 342.67 | 8653.7 | 16.7147 +/- 0.0000 | 2286.8547 +/- 0.0000 |
| combined | 16 | 1% | 345.17 | 8662.4 | 16.5828 +/- 0.0076 | 2289.1371 +/- 0.3901 |
| wind | 16 | 20% | 2.4921 | 5.2919 | 0.9746 +/- 0.0520 | 1.3984 +/- 0.0895 |
| wave_current | 16 | 20% | 342.68 | 761.17 | 1.4702 +/- 0.0000 | 201.1488 +/- 0.0000 |
| combined | 16 | 20% | 345.17 | 765.99 | 1.4664 +/- 0.0007 | 202.4223 +/- 0.0919 |
| wind | 200 | 1% | 389.4 | 1326.9 | 1.5677 +/- 0.1243 | 2.2441 +/- 0.1086 |
| wave_current | 200 | 1% | 53543 | 53708 | 0.6639 +/- 0.0000 | 90.8357 +/- 0.0000 |
| combined | 200 | 1% | 53933 | 55023 | 0.6741 +/- 0.0008 | 93.0589 +/- 0.0986 |
| wind | 200 | 20% | 389.4 | 621.67 | 0.7349 +/- 0.0886 | 1.0514 +/- 0.0975 |
| wave_current | 200 | 20% | 53543 | 53708 | 0.6639 +/- 0.0000 | 90.8357 +/- 0.0000 |
| combined | 200 | 20% | 53933 | 54327 | 0.6656 +/- 0.0006 | 91.8818 +/- 0.0966 |
<!-- /generated:dynamic-summary -->

Table 1. Selected seed means; +/- denotes sample SD, not a confidence interval.
Displacements are metres. Huge displacements under weak synthetic stiffness
show where this linear normalization ceases to represent a physical member.
They cannot be used as predictions of actual geometry or clearance.

At 16 s and 1% damping, the wave-current dynamic/static-peak ratio is 16.715.
The nonzero current mean explains why the total-force ratio differs from
the pure harmonic resonance factor 1/(2 zeta) = 50. At 200 s, the same
water-force ratio is 0.664: rapid wave fluctuations are filtered while the
mean current response remains. The grid samples resonance; interpolation
between listed periods can miss sharp resonant maxima.

![Dynamic response relative to static peak force](amplification_peak.svg)

Figure 1. Seed-mean Apeak against natural period. Each damping curve has a
distinct black dash pattern; panels have separate vertical scales.

![Dynamic response relative to steady wind](amplification_30s.svg)

Figure 2. Seed-mean A30 on the same period grid and damping patterns.
[Table views](dynamic-tables.md) contain every plotted point and its SD.
[Lookup CSV](dynamic-lookup.csv) contains all 150 case-period-damping rows;
[seed CSV](dynamic-seeds.csv) contains all 1500 individual results and stiffness.

## Verification and numerical limits

The starting time step divides 0.5 s exactly and is no greater than
min(0.25 s,Tn/40). For every period and damping ratio the study halves the
step until the wave-current peak and the wind and combined peaks of every
seed each differ by at most 0.5% from the previous step, relative to the
finer peak, and reports the finer solution; seven halvings without agreement
raise an error. At 7.7 s, 0.5% damping, seed 8 the wind peak is 2.843963 m
at 1/48 s against 2.847412 m from the frequency-domain steady state (0.12%
low). A criterion on the wave-current peak alone stops at
1/12 s with 2.790774 m (1.99% low).
The source record repeats periodically during settling. Initial displacement
is mean force/k, initial velocity zero. At least eight decay e-folds are
discarded: 8 Tn/(2 pi zeta), up to 25465 s at 200 s and 1% damping.
One subsequent hour is retained, with its endpoint excluded. This removes
initial-condition effects without claiming independent prehistory.

Independent tests check:

- Static equilibrium F/k and the undamped step x = F/k [1-cos(wn t)],
  including the peak load factor of 2 to absolute tolerance 1e-7.
- Steady harmonic amplification 1/sqrt((1-r^2)^2+(2 zeta r)^2), for
  r = 0.5, 1 and 2, to 0.1% relative tolerance.
- Narrow-band displacement variance by Parseval: sum of squared line
  amplitudes divided by 2 [(wn^2-w^2)^2+(2 zeta wn w)^2], for unit mass,
  to 0.1%. This is a valid linear stationary discrete-spectrum check, not
  a claim that quadratic wind force is Gaussian white noise.
- Independent dispersion and analytic depth integrals for the water force,
  plus saved ratio arithmetic and NPD spectral variance at all three durations.
- Saved wind ratios at 16 s (1%), 50 s (5%) and 200 s (20%) against the exact
  frequency-domain steady state of the same records, to 1%. This check does
  not use the time integrator.
- For seed 0 and 1% damping at 1, 16 and 200 s: halving the integration step
  changes wind peaks by less than 1.5%; increasing settling from eight to twelve
  e-folds and comparing consecutive retained periodic hours changes peaks by
  less than 0.1%. These bounds apply to integration, not source bandwidth.
  Halving the step for resonant 16 s wave-current response also satisfies the
  1.5% peak-change bound. The study itself applies the tighter 0.5% bound to
  every reported peak.

| Record duration (s) | Apeak, mean +/- SD | A30, mean +/- SD |
| ---: | ---: | ---: |
| 3600 | 1.568 +/- 0.124 | 2.244 +/- 0.109 |
| 7200 | 1.423 +/- 0.117 | 2.116 +/- 0.143 |
| 14400 | 1.457 +/- 0.194 | 2.239 +/- 0.247 |

Table 2. Duration sensitivity for 200 s and 1% damping, ten seeds each.
[Full precision duration CSV](dynamic-duration.csv). Longer records use the
same NPD engine with smaller frequency spacing and lower cutoff. Equal seed
numbers do not mean matched histories at different durations. The one-hour
spacing 1/3600 Hz is wider than the approximate resonant bandwidth
2 zeta/Tn = 0.0001 Hz here. Neither peak convergence nor return-period extremes
are established; duration, low-frequency extrapolation and phase realization
all affect the result. The duration variation is retained as evidence.

The model is single degree of freedom, linear, with no hydrodynamic coupling,
added-mass feedback, nonlinear stiffness, line tension, geometric nonlinearity,
directional spreading or irregular seas. This is not a mooring design.
No measured-event validation, code-compliant joint storm, capacity assessment
or regulator approval is established. Floating-point peak times and phases,
when compared across platforms, warrant about 1e-6 absolute tolerance.

## How a project uses it

Keep one input file based on
[dynamic-unit.json](../../../../examples/environmental-loads/dynamic-unit.json).
Set the oscillator mass, periods, damping, seeds, integration step, settling
and observation duration there. This wrapper retains the fixed synthetic
environmental basis; site-specific environmental inputs require a separate
reviewed load case. From the repository root, run one command:

```sh
python -m digitalmodel.wave_loads.dynamic_report --input examples/environmental-loads/dynamic-unit.json
```

The command writes CSVs, figures and table views and prints the module version.
Use `--output` to retain project results separately. Cite this page, revision 1,
with the printed digitalmodel version as one calculation citation, retaining
the input file with the results. The published artifacts use digitalmodel 2.1.0.
To reproduce Table 2, append `--duration-check` to the command.

## Continual improvement

1. Establish duration and low-frequency cutoff convergence with independent
   long records and measured site spectra before choosing design factors.
2. Refine period spacing around resonance and study source sampling bandwidth,
   spatial coherence and aerodynamic admittance independently of solver step.
3. Add reviewed project modal properties and irregular directional loading,
   then compare with measured response and an independent coupled model.
4. Establish joint environmental probability, governing editions, resistance
   and displacement limits before any project design decision.
