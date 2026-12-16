# Roll damping at one amplitude and period

Run either example from the repository root with the digitalmodel dependencies
available. Each case uses one YAML file. Omit `--out` to write a CSV beside it.

```sh
PYTHONPATH=src python -m digitalmodel.hydrodynamics.roll_damping_run \
  examples/hydrodynamics/roll_damping/barge_components.yaml --out barge.csv
PYTHONPATH=src python -m digitalmodel.hydrodynamics.roll_damping_run \
  examples/hydrodynamics/roll_damping/ship_components.yaml --out ship.csv
```

| Synthetic case | Amplitude | Period | Speed | Total (% critical) |
| --- | ---: | ---: | ---: | ---: |
| [Sharp barge](barge_components.yaml) | 5° | 8 s | 0 m/s | 8.9042 |
| [Ship with bilge keels](ship_components.yaml) | 5° | 14 s | 4 m/s | 2.9066 |

Replace the illustrative inputs before using the estimates. Enter all
lengths in m, water density in kg/m³ and kinematic viscosity in m²/s.
Use the single-sided amplitude in degrees. The calculation evaluates
the components at `omega = 2π / roll_period_s` even away from resonance.

* Supply `wave_damping` (radiation B44 in N m s/rad) and `added_inertia`
  (A44 in kg m²) from the solver at that period and speed. The run uses B44
  unchanged. Explicit zero omits radiation. Adding the total as external
  damping to a solver that already includes radiation would count B44 twice.
* Use the same roll axis for structural `inertia` (I44 in kg m²), restoring
  `stiffness` (C44 in N m/rad) and solver data. The axis is `kg` metres
  above the keel. Critical damping is `2 sqrt(C44 (I44 + A44))`.
* For a ship, give at least two stations in increasing longitudinal order
  spanning the hull length. Each `sigma` is immersed section area divided
  by full local beam times local draft. An optional station `bilge_radius`
  overrides the radius estimated from that area. The run rejects unsupported
  sections. The barge route uses the sharp-corner formula without stations.
  A `station_volume_mismatch` flag means the trapezoidal integral of
  `beam * draft * sigma` differs from `C_B L B d` by more than 10% of
  `C_B L B d`. Check the stations and hydrostatics before using that result.
* For a keel pair, enter breadth and length **per side**. Both keel terms
  use a representative midship section over this length. The top-level
  `bilge_radius` sets the radius at the keel root. It defaults to zero for
  barges and follows the midship coefficient for ships.

The CSV lists friction, eddy, lift, radiation, keel normal force and
signed hull pressure, then their total. The empirical formulas have most
support near 5°. Check the flags for amplitudes over 10° and rounded
barges using the sharp-corner approximation. The package includes the
[public bibliography](../../../src/digitalmodel/hydrodynamics/basis/wikis/naval-architecture/wiki/sources/chakrabarti-2001-empirical-roll-damping-ships-barges.md).
Use `--citation-root` to validate against a separate source collection.

## Fit a free decay

Use seconds, radians and effective roll inertia including added inertia.
For a sampled record, call `fit_roll_decay(time_s, roll_rad, effective_inertia,
equilibrium_rad=0.0)` from `digitalmodel.hydrodynamics.roll_damping_decay`.
Remove the mean heel first, or pass that offset as `equilibrium_rad` in
radians. An uncorrected offset can bias both fitted coefficients.
Trim forced motion and the noisy tail first. The fit needs at least three
decreasing positive crests bracketed by samples. Each pair spans one full
cycle. Hysteresis suppresses false crests at noisy zero crossings: an excursion
starts above the positive band and ends below the negative band. The default
band is 1% of the largest absolute roll after removing equilibrium. Set
`hysteresis_rad` to a positive value above the measurement noise if needed.
An initial excursion already above the band and a final excursion that has
not ended below the negative band are discarded. Periods differing by more
than 20% from their median raise an error for either fitting function; inspect
missing crests, forced motion and noise before fitting again. With only three
peaks, this check is weak because the median lies between the two periods.
The code refines sampled crests with a local parabola over the central half
of the excursion duration when both adjacent samples are positive and lower.
If peak times and magnitudes
are already known, use them directly.

```python
from math import radians, tau

from digitalmodel.hydrodynamics.roll_damping_decay import fit_decay_peaks

fit = fit_decay_peaks([0, 8, 16, 24], [0.14, 0.11, 0.09, 0.076], 2.0e9)
print(fit.b1, fit.b2, fit.cycles)
print(fit.equivalent_linear_damping(omega=tau / 8, amplitude=radians(5)))
```

The fit uses `B_eq = 2 (I44 + A44) ln(a_i / a_next) / T` and regresses
it on `(8 / (3π)) omega mean(a)`. The intercept is B1 and the slope is B2.
A decay measures total damping, including radiation. Inspect the individual
cycles and any negative fitted coefficients before extrapolating.

## Reference checks

* [Chakrabarti (2001)](https://doi.org/10.1016/S0029-8018(00)00036-6),
  pp. 928–930, gives the radiation input and graphical checks for keel
  damping and sectional eddies. The ship comparison assumes a midship
  coefficient of 0.98 and twice box inertia because the offsets are missing.
* [Kim, Kim and Ha (2015)](https://oak.go.kr/repository/journal/20601/DHJSCN_2015_v52n6_460.pdf#page=6),
  Fig. 7(b) and Tables 4, 5, 8 and 9, supply the decay comparison.
  [Miller (2010)](https://ocw.mit.edu/courses/18-03-differential-equations-spring-2010/5bd84a2e02dece25f25b5e0606b30392_MIT18_03S10_sup.pdf#page=65),
  p. 61, eqs. 4–5, gives the exponential decay relation.
* Journée (2001), *User Manual of SEAWAY 4.19*, report 1212a,
  pp. 80 and 86, gives a 20-knot ship comparison. Friction agrees to
  printed precision. Lift is 3.71% of critical against 4.32% in the manual.
  The 14% shortfall falls in the [amber band](../../../data/roll_damping/acceptance_criteria.yaml)
  for a printed value. The test also checks the lift equation directly.
