# Response-caller spectrum grids · 20 December 2026

**The RAO spectral-fatigue and hull-catalog callers converge on an 8 rad/s, 400-point grid; the fixed-gain atlas caller converges on no grid.**
Doubling the cutoff and the points from 8 rad/s and 400 points changes RAO fatigue damage by at most 0.34 % and catalog significant heave by at most 0.18 % for Tp = 3 to 20 s. The tolerance is 1 % (issue #4094, job PRO-93). The study is `scripts/studies/response_grid_convergence.py` (Hs = 4 m; the results are ratios, so Hs does not change them).

## Grid basis per caller

| Caller | Grid | Basis |
|---|---|---|
| `rao_spectral_fatigue.workflow` | 8 rad/s, 400 points (`RESPONSE_FREQ_MAX`, `RESPONSE_N_POINTS`), plus, for an RAO that is not constant, its knots and evenly spaced interior points in every RAO interval, flat plateaus included; the subdivisions start at 16 (`KNOT_SUBDIVISIONS`) and are doubled on the fixed wave grid until two successive levels change damage by less than 0.1 % (`RESOLUTION_TOLERANCE`), at most 1,024 (`MAX_KNOT_SUBDIVISIONS`); a constant RAO keeps the plain wave grid; at an added point the wave density is the spectrum itself, scaled by the 400-point Hs normalisation (the generator's closed-form shape) | Converged when the stress RAO rolls off within its band and has no nonzero gain above the doubled cutoff (2.546 Hz); a resonance above it is not checked (follow-up under #4094, RAO frequency support); the spacing check halves both the wave spacing and the resolved RAO interval sampling; a single spacing halving is not enough on its own: for a 25 MPa/m resonance on a Tp 20 s, gamma 7 JONSWAP, 16 subdivisions gave a life 1.70 % above quadrature while halving changed damage by only 0.79 %; each sea state reports `grid_doubling_damage_changes`, the largest of the last subdivision change and the spacing and cutoff changes, and the location reports `grid_qualified` (all below 1 %) |
| `hydrodynamics.hull_library.catalog` | 8 rad/s, 400 points | The RAO is zero outside its range, so the result converges; wave energy above the RAO range now reaches the coverage check |
| `parametric.generate` spectral fatigue (atlas) | 2.0 rad/s, 100 points, kept | No grid converges for a constant gain; 2.0 rad/s is a stated truncation of the quasi-static screening model |

Table 1. Grid basis of the three response callers.

The 8 rad/s grid keeps the legacy spacing of 0.02 rad/s.

## Old and new results

| Tp (s) | RAO fatigue, legacy (1/yr) | RAO fatigue, 8 rad/s (1/yr) | Catalog heave, legacy (m) | Catalog heave, 8 rad/s (m) |
|---:|---:|---:|---:|---:|
| 3 | refused (peak above band) | 1.6e-05 | refused | 0.970 |
| 4 | 1.31e-04 | 9.4e-05 | 2.000 | 1.755 |
| 5 | 7.12e-04 | 6.05e-04 | 2.000 | 1.890 |
| 6 | 2.255e-03 | 2.077e-03 | 2.000 | 1.945 |
| 8 | 1.3425e-02 | 1.3069e-02 | 2.000 | 1.982 |
| 10 | 2.6119e-02 | 2.5832e-02 | 2.000 | 1.993 |
| 12 | 2.1933e-02 | 2.1818e-02 | 2.000 | 1.996 |
| 15 | 1.0256e-02 | 1.0235e-02 | 2.000 | 1.999 |
| 20 | 2.873e-03 | 2.871e-03 | 2.000 | 2.000 |

Table 2. Hs = 4 m. RAO fatigue uses the example riser-splash-zone stress RAO; the catalog case is a unit heave RAO on 0.1 to 2.0 rad/s.

The legacy grid sets m0 = Hs²/16 over 0.02 to 2.0 rad/s. Wave energy above 2.0 rad/s is therefore moved into the band. The legacy RAO damage is 39 % above the converged value at Tp = 4 s and 18 % above at Tp = 5 s. Catalog heave is held at exactly Hs/2 for every Tp. In the example `rao-spectral-fatigue` workflow (Tp 9 to 12 s), annual damage at riser-splash-zone goes from 0.015109 to 0.014959 /yr (−0.99 %), and at riser-keel-joint from 0.0017616 to 0.0017412 /yr (−1.16 %). Both verdicts are unchanged.

The catalog now refuses, at its default 5 % coverage limit, a sea state with more than 5 % of the wave m0 outside the RAO range. The legacy grid could not see that energy. For the synthetic Tp = 6 s case it is 5.7 %.

## The 5 s case

The #4045 table reported −95 % for the fixed-gain caller at Tp = 5 s. That change is not reproduced on main at fa091a01. At Hs = 4 m the legacy grid gives 1.108 /yr and the Tp-based default grid (15 ωp, 200 points) gives 1.299 /yr, which is +17 %.

The difference comes from the spectrum above 2.0 rad/s, which is 1.59 ωp at Tp = 5 s. With m0 fixed at Hs²/16, extending the band to 18.8 rad/s raises m2 by 39 % and m4 by a factor of 5.4. Dirlik damage follows the peak rate √(m4/m2) and the bandwidth. With a constant gain, the stress PSD keeps the ω⁻⁵ wave tail, so m4 grows with ln(cutoff). The damage rises by 1 to 2.5 % for every doubling of the cutoff, for Tp = 4 to 20 s, and never converges.

Neither value is established as the physical response. A constant gain of 20 MPa/m at wave periods below 3 s is not physical: a structure's stress transfer rolls off there. A physical answer needs a stress RAO. With the example RAO, which falls to 0.2 MPa/m at 0.4 Hz, the converged damage at Tp = 5 s is 6.05e-04 /yr. The legacy grid gives 7.12e-04 /yr, which is 18 % above it. The fixed-gain atlas therefore keeps its 2.0 rad/s truncation, now stated as such; its grid is unchanged (largest difference 0.0 after `refresh --apply`).

## Not established

- The tolerance of 1 % is the job's criterion; the study does not compare against an independent response solver.
- The RAO continuation above the tabulated band stays `constant_endpoint`. A location with a large end value reports `grid_qualified: false` instead of being refused.
- Narrow-band resonant responses narrower than 0.02 rad/s are not covered by this grid.
