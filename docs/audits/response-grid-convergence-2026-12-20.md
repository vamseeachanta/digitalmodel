# Response-caller spectrum grids · 20 December 2026

**Both plateau cases fail the 20-year requirement. Their fatigue lives are 19.801604 and 19.878986 years.** A fixed number of subdivisions of each RAO interval can miss the wave peak even when doubling that number barely changes the result. For varying gains, the workflow splits the integral at the peak and every RAO knot and wave grid point.

When the cutoff and point count double from 8 rad/s and 400 points, the largest changes for Tp = 3 to 20 s round to 0.34 % for example RAO fatigue damage and 0.18 % for catalog significant heave. Both are below the study's assumed 1 % tolerance (#4094). The study `scripts/studies/response_grid_convergence.py` uses Hs = 4 m. Hs cancels from the ratios.

## Grid basis per caller

| Caller | Grid | Basis |
|---|---|---|
| `rao_spectral_fatigue.workflow` | The 400 points from 0.02 to 8 rad/s set wave variance to Hs²/16 by trapezoidal integration. For varying gain, split at every wave point, RAO knot and spectral peak. Integrate the generator’s continuous density times squared gain using 16-point Gauss–Legendre quadrature on each panel. Constant gain retains the wave-grid trapezoids. | For varying gain, compare damage with an 8-point rule at the same normalisation. Require less than 0.1% change. For every RAO, independently halve wave spacing (799 points) and double cutoff (800 points), requiring less than 1% change in each. All comparisons use the reported estimator and the base damage as denominator. |
| `hydrodynamics.hull_library.catalog` | 8 rad/s, 400 points | The RAO is zero outside its range, so the result converges; wave energy above the RAO range now reaches the coverage check |
| `parametric.generate` spectral fatigue (atlas) | 2.0 rad/s, 100 points, kept | No grid converges for a constant gain; 2.0 rad/s is a stated truncation of the quasi-static screening model |

Table 1. Grid basis of the three response callers.

The 8 rad/s grid keeps the legacy spacing of 0.02 rad/s. Each location reports `quadrature_damage_changes` and the largest change across all checks in `grid_doubling_damage_changes` for each sea state. A constant gain has no quadrature change. Every state must meet its limits for `grid_qualified` to be true.

## Why the two plateaus fail

Both synthetic cases use a 20 s JONSWAP spectrum with gamma 7 and a 20 MPa/m plateau. The peak at 1/20 = 0.05 Hz lies inside both plateaus. Two coarse subdivisions can miss the same part of that peak. Their agreement gave false passes in both cases. The workflow now splits the integration panel at the peak even where gain is flat.

Independent adaptive integration split only at the RAO knots and peak gives the following angular moments. It uses the same 400-point wave normalisation. The narrow-band life is the reciprocal of annual damage.

| S–N slope | m₀ (MPa²) | m₂ (MPa² (rad/s)²) | Damage (1/yr) | Life (yr) | Largest damage change |
|---:|---:|---:|---:|---:|---:|
| 5 | 128.161270358 | 16.8702489945 | 0.0505009593 | 19.801604 | 0.5681% |
| 3 | 92.431105909 | 12.9773098092 | 0.0503043758 | 19.878986 | 0.3413% |

Halving the wave spacing gives the largest change in each case. Both results meet the numerical limits and fail the design criterion. The regression `test_rao_wide_plateau_does_not_hide_the_wave_peak` checks both moments, damage, life and the CSV verdict.

## Old and new results

| Tp (s) | RAO fatigue, legacy (1/yr) | RAO fatigue, 8 rad/s (1/yr) | Catalog heave, legacy (m) | Catalog heave, 8 rad/s (m) |
|---:|---:|---:|---:|---:|
| 3 | refused (peak above band) | 1.5056e-05 | refused | 0.943 |
| 4 | 0.00013054 | 9.2379e-05 | 2.000 | 1.739 |
| 5 | 0.00071168 | 0.0005996 | 2.000 | 1.883 |
| 6 | 0.0022545 | 0.0020672 | 2.000 | 1.942 |
| 8 | 0.013426 | 0.01305 | 2.000 | 1.981 |
| 10 | 0.026146 | 0.025843 | 2.000 | 1.992 |
| 12 | 0.02193 | 0.021809 | 2.000 | 1.996 |
| 15 | 0.010259 | 0.010237 | 2.000 | 1.998 |
| 20 | 0.0028743 | 0.0028728 | 2.000 | 2.000 |

Table 2. Hs = 4 m. RAO fatigue uses the example riser-splash-zone stress RAO. The catalog case uses unit heave gain from 0.1 to 2.0 rad/s and zero elsewhere. The study sets `max_uncovered_m0_fraction=1.0` to measure the response even where the default coverage check would reject the case.

The legacy grid sets m0 = Hs²/16 over 0.02 to 2.0 rad/s. Wave energy above 2.0 rad/s is therefore moved into the band. The legacy RAO damage is 41 % above the 8 rad/s value at Tp = 4 s and 19 % above at Tp = 5 s. Legacy catalog heave rounds to Hs/2 at every accepted period. In the example `rao-spectral-fatigue` workflow (Tp 9 to 12 s), annual damage at riser-splash-zone goes from 0.015112 to 0.0149626 /yr (−0.99 %), and at riser-keel-joint from 0.0017636 to 0.0017431 /yr (−1.16 %). The splash zone still fails and the keel joint still passes.

The catalog now refuses, at its default 5 % coverage limit, a sea state with more than 5 % of the wave m0 outside the RAO range. The legacy grid could not see that energy. For the synthetic Tp = 6 s case it is 5.7 %.

## The 5 s case

The #4045 table reported −95 % for the fixed-gain caller at Tp = 5 s. That change is not reproduced on main at fa091a01. At Hs = 4 m the legacy grid gives 1.108 /yr and the Tp-based default grid (15 ωp, 200 points) gives 1.299 /yr, which is +17 %.

The difference comes from the spectrum above 2.0 rad/s, which is 1.59 ωp at Tp = 5 s. With m0 fixed at Hs²/16, extending the band to 18.8 rad/s raises m2 by 39 % and m4 by a factor of 5.4. Dirlik damage depends on the peak rate √(m4/m2)/(2π) and the bandwidth. With a constant gain, the stress PSD keeps the ω⁻⁵ wave tail, so m4 grows with ln(cutoff). A small damage change on one doubling cannot establish convergence of m4.

Neither value is established as the physical response. A constant gain of 20 MPa/m at wave periods below 3 s is not physical: a structure's stress transfer rolls off there. A physical answer needs a stress RAO. With the example RAO, which falls to 0.2 MPa/m at 0.4 Hz, the damage on the 8 rad/s grid at Tp = 5 s is 5.996e-04 /yr. The legacy grid gives 7.12e-04 /yr, which is 19 % above it. The fixed-gain atlas therefore keeps its 2.0 rad/s truncation, now stated as such; its grid is unchanged (largest difference 0.0 after `refresh --apply`).

## Not established

- The tolerance of 1 % is the job's criterion; the study does not compare against an independent response solver.
- The RAO continuation above the tabulated band stays `constant_endpoint`. A failed grid check withholds a prospective pass before CSV export. A failed life criterion remains reportable with the qualification flag.
- The tolerances are numerical screening assumptions. The 400-point wave normalisation and finite bandwidth remain approximations.

## Continual improvement

- Track frequency support above the doubled cutoff of 16 rad/s (2.546 Hz) under #4094. The checks cannot detect a resonance wholly above this limit.
