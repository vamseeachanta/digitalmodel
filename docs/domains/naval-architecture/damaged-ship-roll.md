# Damaged ship roll in regular waves

The screen predicts a damaged natural period of **1.653 s** for the DTMB 5415
model against **1.518 s** measured, an overprediction of **8.88%** under the
assumptions below. The calculation reproduces the analytical resonance and
decay checks. Accuracy in forced waves is **not established**. The model test
checks period only. The dynamic floodwater moment still needs calibration.

Screening result. Verify with a qualified engineer before use. Use for planning
only. Do not use aboard for emergency decisions or in place of damage stability
rules. No regulatory acceptance or tow clearance follows from an angle margin.

Digitalmodel, issue #9478, slice 1, revision 1, 29 December 2026.
The [calculation](../../../src/digitalmodel/naval_architecture/damaged_ship_roll.py)
and [worked tests](../../../tests/naval_architecture/test_damaged_ship_roll.py)
run with `python -m pytest tests/naval_architecture/test_damaged_ship_roll.py`.

## Calculation basis

For a symmetric ship upright after flooding, take mass m in kg from the stated
displacement in tonnes. Use the effective roll inertia J in kg m² including
added inertia, or its equivalent radius R in m with J = m R². Assume constant
inertia and g = 9.81 m/s² throughout, as in `seakeeping`. All angles in the
equations are in radians. Inputs and results for heel and heading use degrees.

* Supply a `compartment_flooding.damaged_stability` result or a damaged GZ table
  in metres. The first segment gives GM in metres unless independently supplied.
  Use the mass and GM on the same basis. Lost buoyancy keeps the original
  displacement. Added weight includes the admitted water in displacement.
  Both require the **static effect of flooding already in the restoring arm**.
  With GM alone, supply a verified linear limit. Without an independent end
  angle the margin is unknown.
* For C = mg GM, the roots of J s² + B s + C = 0 give the undamped damaged
  period Tn = 2π√(J/C) and critical damping 2√(JC). Tn excludes the frequency
  dependent slosh correction. Supply hull damping B as a fraction of critical,
  `RollDampingComponents` in N m s/rad, or `BargeDamping` from the existing
  zero-speed screening inputs with g = 9.81. The latter checks GM, Tn and
  critical damping against the roll case. Its viscous terms alone omit wave
  radiation. Assume the supplied damping applies over the excursion and excludes
  floodwater dynamics. A decay fit already containing those dynamics would
  count them twice.
* For wave height H, period T and speed U, take ω = 2π/T and k = ω²/g.
  `seakeeping.encounter_frequency` gives Ω = ω − k U cos β and Te = 2π/Ω.
  Heading β runs from following (0°) through beam (90°) to head seas (180°).
  See [JMSE 14 (2026) 2240, Eq. 7](https://www.mdpi.com/2077-1312/14/23/2240).
  From [JMSE 14 (2026) 1829, Eqs. 8–10 and 19](https://www.mdpi.com/2077-1312/14/19/1829),
  assume unit effective slope in beam seas and project the incident slope
  across the ship. The resulting moment amplitude is M = C (kH/2) sin β.
  This extension to oblique waves and speed is assumed. Diffraction and
  speed-dependent changes in the hull coefficients are absent.

### Floodwater separation

Assume a single unbaffled rectangular slack surface of length L, breadth b,
depth h, permeability μ and density ρ. The extra length and density are needed
to establish a moment scale. The second moment of area follows by integrating
L y² from −b/2 to b/2. The hydrostatic loss in stiffness is S = μρg L b³/12
from the existing tank free-surface helper and the assumed uniform permeability.
See [EN400, Summer 2020, pp. 4-29 to 4-30](https://usna.edu/NAOE/_files/documents/Courses/EN400/EN400_Course_Notes_Summer_2020June.pdf#page=168).

`tank_sloshing` gives ωs² = g (π/b) tanh(πh/b) and Ts = 2π/ωs from
[Water 9 (2017) 646, Eq. 1](https://www.mdpi.com/2073-4441/9/9/646).
The period alone cannot determine moment. Assume a damped first mode with
unit static gain and supplied damping fraction ζs. Substituting a harmonic
heel φ into q″ + 2ζs ωs q′ + ωs² q = ωs² φ gives
D = q/φ = 1/(1 − r² + 2iζs r), r = Ω/ωs. This transfer is a modelling
assumption. It introduces no second integrated degree of freedom.

Solid stiffness would be C + S. Moving the water moment S D φ to the left
therefore gives C − S(D − 1). Only **F = S(D − 1)** acts on top of damaged
GM or GZ. At zero frequency D = 1 and F = 0. No extra weight or GM deduction
is made. The existing `coupled_roll_response` solves the harmonic balance
with K = −Re F and Bt = −Im F / Ω. The response is
Φ = M / [C + K − J Ω² + iΩ (B + Bt)].

### Limits and interpretation

* `damage_stability_screening.damage_gz_analysis` finds the first end of
  positive GZ, bounded by table coverage. Report vanishing only when a zero
  or crossing exists. The available range ends at the earliest of that bound,
  downflooding and any supplied limit. Margin equals that end minus peak roll.
* The 10% criterion comes from #9478. Find the first exit of GZ from
  [0.9 GM φ, 1.1 GM φ] by intersecting each linear segment with the band.
  Above it, retain the linear answer as an invalid diagnostic and integrate
  J φ″ + (B + Bt) φ′ + mg GZ(φ) + K φ = M cos(Ωt) from rest.
  `damage_stability.interpolate_gz` supplies the positive branch, reflected
  with odd symmetry. Without a curve, refuse the out-of-band result.
* Assume the coefficients at encounter frequency also apply during integration.
  The peak includes harmonics. The two shares divide M and |F Φ₁| by their
  sum, with Φ₁ the first harmonic of the settled cycle. These magnitudes
  describe moment contributions. Phase and power require separate analysis. Both shares
  are undefined at zero excitation.
* Assume regular deep-water waves, fixed flooding, positive GM, damping,
  encounter frequency and effective stiffness, 0 < μ ≤ 1, no roof contact,
  breach exchange, asymmetric list, breaking, coupling to other motions or
  parametric excitation. The caller must verify geometry, symmetry and roof
  clearance. The screen refuses kH/2 > 0.1, r ≥ 0.8, a linear diagnostic above
  90°, excursions reaching the available range or 15°, and estimated wall
  rise |D| b |φ|/2 reaching 20% of h. These numerical cutoffs are **assumed**
  screening limits. They have no regulatory basis.
* Numerical assumptions for integration are 0.1 ≤ Te/Tn ≤ 10, DOP853 steps
  at most min(Te,Tn)/32 and three consecutive cycle-end state changes within
  10⁻⁸ + 10⁻⁵ times peak angle (rate divided by Ω). Refuse after 300 cycles
  without convergence. Turning points check peak roll including transients
  against limits. Use 256 equally spaced samples for the final harmonic.

## Independent checks

All inputs below are synthetic except the damaged-ship comparison.

| Check | Independent derivation | Test criterion |
|---|---|---|
| Resonance | m = 10⁶ kg, GM = 1 m, R² = 4.9 m², Ω² = g/5, H = 0.1 m in beam seas. With b = π m, tanh(πh/b) = 0.8, ζs = 0.25 and S/C = 0.1, D = 1.2 − 0.4i. For BΩ/C = 0.16, impedance divided by C is 1 − 0.98 − 0.02 + 0.20i. | (0.01/0.20) rad = 2.864789°, relative tolerance 10⁻⁶ |
| Free decay | φ″ + 0.2 φ′ + φ = 0 has roots −0.1 ± i√0.99. From 0.1 rad at rest, the first positive return is 0.1 exp(−0.2π/√0.99) rad with zero rate. | Absolute tolerance 10⁻¹⁰ in rad and rad/s |
| Straight GZ | At the same resonance the integrated first harmonic tends to −0.05i rad. | Relative tolerance 2 × 10⁻⁵ |
| Piecewise GZ | A slope change from 1 to 1.5 at 1° meets the upper band at 1.25°. The independent peak below is 2.043500°. The opening at 7° governs before the GZ zero at 20°. | Absolute tolerance 0.0001°, margin 4.9565° |

For the piecewise check, use phase u = Ωt and a = π/180. Divide the equation
by C to get 0.98 φ″ + 0.20 φ′ + (0.98 + s) φ = 0.01 cos u + s a.
Start at φ = a moving upward. Propagate the constant-coefficient system for
(φ, φ′, cos u, sin u, 1) by matrix exponential with s = 0.5 until the
downward crossing of a, then s = 0 for the remainder of half a cycle.
Enforcing a return to −a with opposite velocity gives starting phase
−0.25722873, derivative 0.03072174 and first segment duration 2.08726819.
The derivative vanishes 1.04172477 after the start, giving the peak above.
This check uses no time stepping or fitted response.

## Damaged-ship model comparison

[Begovic et al., STAB 2015, PDF pp. 3–4, Tables 1–3](https://shipstab.org/files/Proceedings/STAB/STAB2015/Papers/8.2-1-Begovic.pdf#page=4)
give a 1:51 DTMB 5415 model with two symmetrically flooded compartments.
The measured damaged decay period is reserved for comparison. Assume the
intact in-water radius 0.136 m still applies, the tabulated 0.054 m GM is
solid, the damaged waterline beam 0.382 m spans the entire flooded length
0.478 m, μ = 1 and fresh water at 1000 kg/m³. The effective surface and
damaged inertia are unconfirmed. The 0.083 t displacement already includes
the floodwater. Correct GM once before passing it to the screen.

GM = 0.054 − 1000 × 0.478 × 0.382³ / (12 × 83) = 0.027248 m.
Tn = 2π × 0.136 / √(9.81 GM) = 1.652792 s.
The relative error is (1.652792 / 1.518 − 1) × 100 = +8.88%.
The test pins this discrepancy to 10⁻⁶ in fractional error. That tolerance
addresses arithmetic only. The dummy wave period, damping, linear limit and
assumed depth equal to mean draft in this zero-wave test do not enter Tn.
No acceptance tolerance for model accuracy has been established.

### Second reader (29 Dec 2026)

The inputs were re-read from the paper (Table 1, p. 503; Tables 2 and 3,
p. 504) and agree with the test: flooded length 0.478 m, damaged waterline
beam 0.382 m, mean draft 0.145 m, displacement 0.083 t (63.5 kg intact plus
0.019 t floodwater), GM 0.054 m, intact kxx in water 0.136 m, damaged
T4 1.518 s. Table 2 gives KM 0.185 m and KG 0.130 m, so KM − KG = 0.055 m,
which supports reading the 0.054 m GM as solid (no free-surface correction).
The arithmetic above reproduces to 10⁻⁶.

The +8.88 % depends on the inertia assumption, which the paper does not
report for the damaged model:

| Roll inertia assumed | I [kg m²] | Tn [s] | vs 1.518 s |
|---|---|---|---|
| Floodwater adds none: 63.5 × 0.136² | 1.174 | 1.445659 | −4.77 % |
| Floodwater rolls with the hull at kxx 0.136 m: 83 × 0.136² | 1.535 | 1.652792 | +8.88 % |

Table: Damaged DTMB 5415 model natural roll period for the two inertia bounds, with the free-surface-corrected GM 0.027248 m.

The measured period lies between the bounds. With the corrected GM it
implies I = 1.295 kg m², about one third of the way from the first bound to
the second; at the 0.136 m radius it implies GM 0.0323 m. Neither the
floodwater's share of roll inertia nor its effective free surface is
established, so the slice 1 screen is not shown to over- or under-predict
the damaged period. `test_damaged_dtmb_5415_inertia_bounds_bracket_measured_period`
pins both bounds.

## Continual improvement

Obtain measured damaged inertia, effective flooded surface and a regular-wave
moment series for the same loading condition. Check the transfer and the
screening limits against independent forced-wave measurements.
