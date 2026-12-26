# J-lay: natural catenary against the stiffened catenary

`run_jlay` models the suspended pipe as a natural catenary, with no bending
stiffness (screening-basis.md E2-E5). The test file
`tests/pipelay/test_jlay_stiffened_catenary_check.py` solves the stiffened
catenary as an independent numerical reference and compares `run_jlay` with it.

This is a model-form check of the flexible-line approximation. It is not
physical test data, and it does not qualify straightener efficiency, cyclic
plasticity, ovalisation or reel-lay (issue #2765 stays open for those).

## Reference model

Euler-Bernoulli beam under tension and submerged weight w, on a rigid flat
seabed, statics only, linear elastic, no current. Arc length s is measured
from touchdown and theta from horizontal:

- EI theta'' = H sin(theta) - (w s + R0) cos(theta)
- touchdown: x = y = theta = theta' = 0, with a point reaction R0
- top: y = water depth, theta = 90 deg - tower angle (clamped)
- H is held at the natural catenary value w a

Solved with `scipy.integrate.solve_bvp` (tolerance 1e-8). The solver is checked
against the linearised touchdown layer: with lambda = sqrt(EI / H),
R0 = -w lambda and the touchdown moves back by lambda as lambda / a -> 0.

## Tolerance set v1 (24 Dec 2026)

| Quantity | Accepted difference |
|---|---|
| Top tension | relative 1e-5 |
| Sagbend strain | `run_jlay` not below the stiffened maximum |
| Suspended length, touchdown offset | stiffened minus `run_jlay` = lambda, within 0.1 lambda + 0.05 m |
| Sagbend strain, eps = lambda / a <= 0.02 | stiffened / `run_jlay` >= 0.98 |

## Results (example pipe: 12.75 in, 20.6 mm wall, 60 mm coating)

| Depth (m) | Tower angle (deg) | lambda (m) | eps | Strain, run_jlay | Strain, stiffened | Ratio | Length shift (m) |
|---|---|---|---|---|---|---|---|
| 1500 | 3 | 18.5 | 0.223 | 0.001954 | 0.001539 | 0.787 | 18.0 |
| 800 | 6 | 17.4 | 0.186 | 0.001734 | 0.001418 | 0.818 | 17.1 |
| 2000 | 10 | 8.2 | 0.0195 | 0.000385 | 0.000380 | 0.988 | 8.2 |
| 3000 | 15 | 5.2 | 0.0050 | 0.000155 | 0.000154 | 0.998 | 5.2 |

Top tension differs by less than 3e-7 (relative) in every case.

## Applicability limits

- Top tension: the natural catenary result holds within tolerance in all cases.
- Sagbend strain: within 2% of the beam result only where eps <= 0.02. Above
  that it overstates the strain (by 27% in the 1500 m, 3 deg example), which
  is conservative for these cases but not an accurate value.
- Touchdown position and suspended length: the natural catenary places
  touchdown about lambda closer to the tower.
- Outside the model: seabed stiffness, residual curvature, dynamics, current,
  plasticity and ovalisation.
