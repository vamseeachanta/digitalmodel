# Damaged ship roll in regular waves

The screen predicts a damaged natural period of **1.653 s** for the DTMB 5415
model against **1.518 s** measured, an overprediction of **8.88%** under the
assumptions below. The calculation reproduces the analytical resonance and
decay checks. Accuracy in forced waves is **not established**. The model test
checks period only. The dynamic floodwater moment still needs calibration.

Revision 2 removes a false pass. With a GZ table the roll is now always
integrated: the soft barge of the after-merge read gives **9.966 deg** at 3.0 m,
where revision 1 returned the linear 7.209 deg as valid. With GM alone the screen
returns a value only when the roll over restoring 0.9 to 1.1 × GM, a harmonic
allowance and an energy bound on any steady roll all stay within the verified
10% limit. Over 4,000 drawn sweep cases none of the 400 GM-only answers inside
the screening limits fell below the integrated roll (smallest ratio 1.022).
The largest remaining difference is an over-prediction of **7.070 deg**
(9.798 against 2.729 deg integrated). The fixed 0.9 to 1.1 band alone does
**not** bound the roll: a hardening GZ jumped to 25.6 deg where the band gave
9.444 deg.

Screening result. Verify with a qualified engineer before use. Use for planning
only. Do not use aboard for emergency decisions or in place of damage stability
rules. No regulatory acceptance or tow clearance follows from an angle margin.

Digitalmodel, issue #9478, slice 1, revision 2, 29 December 2026.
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
  [JMSE 14 (2026) 1829, Eq. 19](https://www.mdpi.com/2077-1312/14/19/1829)
  defines the effective wave slope function r(ω) = M / (Δ GM k H/2). Inverting
  it with r = 1 gives the beam-sea moment amplitude M = C kH/2; Eqs. 8–10 then
  give the linear roll. That paper treats **intact** ships in **beam** waves at
  **zero speed** (excessive-acceleration mode of the IMO second-generation
  criteria). Three steps are this module's assumptions, not the paper's:
  r = 1, the damaged hull, and oblique headings with speed through
  M = C (kH/2) sin β at encounter frequency Ω. Diffraction and speed-dependent
  changes in the hull coefficients are absent.
* Heading 0° or 180° gives M = 0 and therefore zero roll. That is not a
  statement that following or head seas are benign: parametric roll (a
  restoring change at twice the roll frequency) is not modelled, and the
  screen does not cover it.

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
is made.

The floodwater is **assumed to be driven by the absolute roll φ**, not by the
roll relative to the wave slope α = (kH/2) sin β cos Ωt. If it were driven by
φ − α, the extra moment would be F(φ − α) and, since M = C α, the response
would scale by |1 − F/C|. For the resonance check below F/C = 0.02 − 0.04i, a
change of −1.9%. For the barge of the after-merge read (5 m deep, 13 s) it is
−0.4%, and over 3.7 s to 60 s wave periods for that barge −6.3% at most. The
assumption therefore changes the roll by up to the size of |F|/C; it is not
established which drive is closer to a breached compartment. The existing `coupled_roll_response` solves the harmonic balance
with K = −Re F and Bt = −Im F / Ω. The response is
Φ = M / [C + K − J Ω² + iΩ (B + Bt)].

### Limits and interpretation

* `damage_stability_screening.damage_gz_analysis` finds the first end of
  positive GZ, bounded by table coverage. Report vanishing only when a zero
  or crossing exists. The available range ends at the earliest of that bound,
  downflooding and any supplied limit. Margin equals that end minus peak roll.
* The 10% criterion comes from #9478. Find the first exit of GZ from
  [0.9 GM φ, 1.1 GM φ] by intersecting each linear segment with the band.
  The linear amplitude is kept as a diagnostic only.
* **With a GZ table** the roll is always taken from integrating
  J φ″ + (B + Bt) φ′ + mg GZ(φ) + K φ = M cos(Ωt) from rest.
  `damage_stability.interpolate_gz` supplies the positive branch, reflected
  with odd symmetry. There is no switch at the 10% limit, so the answer is
  continuous in wave height. Revision 1 switched there and jumped by 3 deg
  for 1 cm of wave.
* **With GM only** the GZ is known only to lie in the 10% band up to the
  verified limit. Three conditions must all hold, otherwise the screen refuses
  and asks for the GZ curve:
  1. Harmonic balance over restoring c C with c from 0.9 to 1.1 stays within
     the limit. |Z(c)|² is quadratic in c, so the largest roll is at an end of
     the band or at the undamped resonance c = (JΩ² − K)/C when it lies inside.
     `linear_band_deg` gives the smallest and largest first-harmonic roll.
  2. The energy bound on **any** steady roll of period Te stays below the
     limit. Per cycle ΩB Σ n² Aₙ² ≤ M A₁, so A₁ ≤ M/(Ω(B + Bt)) and the peak
     is at most π/√6 times that. Above the verified limit the GZ is unknown,
     and a hardening curve can carry a large-amplitude branch (see the sweep).
  3. Higher harmonics are bounded. The residual mg GZ − Cφ lies within
     ±0.1 C |φ|, so by Parseval and Cauchy–Schwarz they add at most ε of the
     peak, ε = 0.1 √2 C [Σₙ≥₂ |Z(nΩ)|⁻²]^½. The screen refuses ε ≥ 0.5
     (superharmonic resonance, for example Te near 2 Tn, 3 Tn or 5 Tn, and
     long periods where the bound is loose) and otherwise reports
     roll = largest band roll / (1 − ε), with `harmonic_factor` = 1/(1 − ε).
* When the roll from the GZ integration could be exceeded by another steady
  state, because the energy bound reaches the governing limit, the result
  carries a warning. The integration reports the roll reached from rest only.
* Each refusal at a limit names the limit that governs: `limit_angle_deg`,
  the lost-buoyancy downflooding angle, the angle of vanishing stability or
  the end of the GZ table, the assumed 15 deg small-motion limit, or the
  assumed wall-rise limit.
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
| Resonance | m = 10⁶ kg, GM = 1 m, R² = 4.9 m², Ω² = g/5, H = 0.1 m in beam seas. With b = π m, tanh(πh/b) = 0.8, ζs = 0.25 and S/C = 0.1, D = 1.2 − 0.4i. For BΩ/C = 0.16, impedance divided by C is 1 − 0.98 − 0.02 + 0.20i. | Linear (0.01/0.20) rad = 2.864789°, relative tolerance 10⁻⁶; the straight GZ integrated to 2 × 10⁻⁵ |
| GM-only band | The same case with GM 1 m. Z(c)/C = c − 1 + 0.2i: resonance c = 1 inside the band gives 0.05 rad; both ends give 0.01/√0.05 rad. Z(nΩ)/C has real part 0.98(1 − n²) and imaginary part 0.2n, giving ε = 0.0526. | Band 2.562345° to 2.864789°, reported 3.023830°; a 3° limit is refused by the energy bound 3.674° |
| Soft barge | The after-merge read's barge with GZ = 3.2 sin φ (1 − 1.6 φ/60), φ in degrees. | 9.966°, 10.31° and 10.39° at 3.0, 3.05 and 3.06 m; 9.78° for the 1° table at 1.17 m, 12 s |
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

## After-merge read and repair (revision 2)

The after-merge read of #9484 used the barge of the withdrawn tool example:
12,000 t, effective radius 9.5 m, floodwater 20 m × 10 m, μ = 0.95,
1025 kg/m³, ζs = 0.1, here 5 m deep, with damping 0.1 of critical, a 13 s beam
wave and GZ = 3.2 sin φ (1 − 1.6 φ/60) tabulated every 5° to 60°. The
first-segment GM is 2.770 m and the 10% limit 7.335°.

| Case | Revision 1 | Revision 2 |
|---|---|---|
| 3.0 m, GZ table | 7.209° "valid" (linear) | 9.966° integrated |
| 3.05 m, GZ table | 7.330° "valid" | 10.311° integrated |
| 3.06 m, GZ table | 10.393° integrated | 10.393° integrated |
| 1.17 m, 12 s, damping 0.05, 1° table | 4.506° "valid" (limit 4.562°) | 9.777° integrated |
| 3.0 m, GM 2.770 m and 7.335° only | 7.209° | refused: 0.9 C gives 9.481° |
| 1.17 m, GM 3.115 m and 4.562° only | 4.506° | refused: 0.9 C gives 7.392° |

Table: Soft barge of the after-merge read, revision 1 against revision 2.

### Does a fixed 0.9–1.1 band bound the integrated roll?

No. `scripts/reusable/damaged_roll_band_sweep.py` compares, on the same case,
the GM-only answer (GM and the GZ's own 10% limit) with the integration of
the GZ table. It samples five GZ families (softening sin φ (1 − pφ) and
φ (1 − pφ²), hardening φ (1 + pφ²), and curves running along the lower or
upper band edge), 1° and 5° tables, Te/Tn from 0.6 to 6, damping 0.02 to
0.5 of critical and floodwater depths of 2 m and 5 m. The integration is run
from rest and from 1.0 and 1.5 times the screening roll, with the 15° and
wall-rise limits lifted so that only steady peaks are compared.

* **Band alone (exploratory run of a draft of the script, Te/Tn 0.75 to 1.5,
  damping 0.02 to 0.3, 3,000 cases):** of 691 answers inside the screening
  limits, 4 fell below the integration. The worst is a hardening GZ
  3 φ (1 + 4.70 φ²), 5° table, damping 0.02, Te = 0.818 Tn: band 9.444°
  below the 9.650° limit, while the roll from rest jumps to an upper branch
  at **25.6°** (2.71 times). Three further cases had a coexisting upper
  branch at 16° to 30°. `test_hardening_jump_refused_without_gz` pins a
  rounded version of this case (limit 9.658°, band 9.445°, jump 25.60°).
* **Band and energy bound (draft, 2,600 cases):** 273 answers, no upper
  branch, integration above the band by at most 0.18% (higher harmonics near
  resonance). The harmonic allowance was then added.
* **Revision 2 rule, committed script:**

| Run | Cases evaluated | Answers inside limits | Smallest reported/integrated | Largest over-prediction | Largest ratio | Upper branch |
|---|---|---|---|---|---|---|
| `--cases 2400 --seed 4` | 1,863 | 154 | 1.046 | 2.529° (8.629 vs 6.100°) | 1.753 | 0 |
| `--cases 1600 --seed 5 --edge` | 1,240 | 246 | 1.022 | 7.070° (9.798 vs 2.729°) | 3.591 | 0 |

Table: GM-only screening answer against the integrated GZ roll, revision 2 rule. Cases the unit-height probe refuses (mostly wave slope above 0.1) are not evaluated.

The largest over-prediction is a GZ running along the lower band edge
(0.9 GM φ beyond the first knot), 1° table, damping 0.02, Te = 0.932 Tn: the
band end at 1.1 C lies near resonance while the actual curve is 0.9 C.

The GM-only path now refuses most cases near resonance at low damping and at
Te above about 2 Tn. The rule is a bound under the model's assumptions
(damping linear and constant, coefficients at Ω, GZ in the band up to the
limit, periodic steady roll of period Te). Subharmonic responses are not
covered by the energy argument and were not searched for. The sweep is a
sample, not a proof.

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

Replace the Parseval harmonic allowance by a sharper bound so that GM-only
answers at long periods are not refused. Search for subharmonic and upper
branches with a continuation method instead of fixed restarts.

Obtain measured damaged inertia, effective flooded surface and a regular-wave
moment series for the same loading condition. Check the transfer and the
screening limits against independent forced-wave measurements.
