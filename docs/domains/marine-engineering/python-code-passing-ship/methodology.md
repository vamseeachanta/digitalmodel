# Calculation Methodology

What `digitalmodel.hydrodynamics.passing_ship` computes, as implemented in `formulations.py` and
`calculator.py`. Axes, signs and units: [CONVENTIONS.md](../../../../src/digitalmodel/hydrodynamics/passing_ship/CONVENTIONS.md).
API: [api_reference.md](api_reference.md).

## Basis

S. Wang, "Dynamic Effects of Ship Passage on Moored Vessels", J. Waterways, Harbors and Coastal
Engineering Division, ASCE, 101(WW3), 1975; the same equations appear in Varyani, Krishnankutty and
Vantorre, MARSIM'03, Eqs. (2.4)–(2.9). Assumptions: potential flow, slender hulls, steady passing speed
on a straight parallel track, rigid vessels.

## Geometry

Both hulls have a parabolic sectional-area curve along the length (x from midship, L the length):

```
S1(x) = 1 − (2x/L)²      for |x| ≤ L/2, else 0
dS1/dx = −8x/L²
S2(x) = S1(x) · 2x/L
```

`S1` is dimensionless; the midship area `A = beam × draft × block_coefficient` (m²) is applied in the force
formulas. `S2` and its derivative are provided but the force functions use `dS1/dx`.

## Kernels

With `ξ` on the passing ship, `η` on the moored ship, stagger `x`, separation `y`,
`dx = (x + ξ) − η` and `r = √(dx² + y²)`:

```
F(ξ, η) = dS1(ξ; L2) · dS1(η; L1) · y  / r³     (sway, yaw)
G(ξ, η) = dS1(ξ; L2) · dS1(η; L1) · dx / r³     (surge)
```

Both return 0 where `r² < 1e-12`.

## Forces (infinite depth)

With density `ρ`, passing speed `U` (current subtracted), lengths `L1` (moored), `L2` (passing) and midship
areas `A1`, `A2`:

```
Surge = (2/3) ρ U² A1 A2 ∫∫ G dη dξ
Sway  = (2/3) ρ U² A1 A2 ∫∫ F dη dξ
Yaw   = (2/3) ρ U² A1 A2 ∫∫ η F dη dξ
```

ξ runs over `[−L2/2, L2/2]`, η over `[−L1/2, L1/2]`. The integrals use `scipy.integrate.dblquad` with
`epsabs = epsrel = 1e-4`; if the integration raises, the function returns 0.0.

Properties seen in the results (parabolic hulls): surge and yaw are 0 at stagger 0 and odd in stagger;
sway is even in stagger. Force scales with U².

## Finite-depth correction

A finite `water_depth` raises `NotImplementedError` unless the caller sets
`accept_placeholder_depth_factor`. The factor has no source and understates the shallow-water increase:
for two 200 m hulls of 288 m² midship area at 60 m separation and h/T = 1.2 it raises sway by 10 %, where Wang's image sum raises it
by more than a factor of four (`tests/hydrodynamics/passing_ship/test_finite_depth_refusal.py`). For a finite depth use
`digitalmodel.hydrodynamics.wang_passing_ship.wang_passing_forces(depth=...)`.

When the placeholder is accepted, `calculator.py` multiplies each infinite-depth result by
`finite_depth_correction(h, T, L, y, mode)` with `T` the mean of the two drafts, `L` the moored length and
`y` the separation:

```
if h/T > 5:  factor = 1
else:
    k_n = nπ/h,  n = 1..10
    K = 1 + Σ c_n · cosh(k_n (h − T)) / cosh(k_n h) · exp(−k_n y)
        c_n = 1/n (surge), 1/n² (sway), 1/n³ (yaw)
    if h/T < 1.5:  K *= 1 + 0.5 (1 − (h/T)/1.5)
```

The source marks this as a simplified implementation. It is a harmonic series with fixed 10 terms, not the
image-method sum of the legacy calculator (that is in `digitalmodel.hydrodynamics.wang_passing_ship`,
see [wang-passing-ship-forces.md](../../hydrodynamics/wang-passing-ship-forces.md)).

## Validation status

- One legacy MathCAD case (infinite hull-pair, imperial inputs) is reproduced for sway within 1 %, with
  surge and yaw near zero: `tests/hydrodynamics/passing_ship/test_mathcad_validation.py`.
- An independent double-integration of Wang's equations does not agree with `PassingShipCalculator`: all six
  comparisons fail, peak differences 15 % to 319 %. See the
  [cross-check report](../../passing_ship/wang_benchmark/REPORT.md).
- No published experimental data are compared in the repository tests.

## Limitations

- Calculates passing-ship interaction only: no wave-making, viscous, bank or overtaking effects.
- The speed is constant; a current only shifts `U` to `U − current`, and must be below `U`.
- The depth factor is an uncited placeholder and is refused by default (above).
- `num_points` and `max_iterations` in `CalculationConfig` do not affect the result; setting one gives a warning.

## Symbols

| Symbol | Meaning | Unit |
|--------|---------|------|
| L1, L2 | moored, passing length | m |
| A1, A2 | midship area (beam × draft × Cb) | m² |
| U | passing speed relative to water | m/s |
| ρ | water density | kg/m³ |
| x | stagger (positive: passing midship ahead) | m |
| y | lateral separation | m |
| h, T | water depth, mean draft | m |
