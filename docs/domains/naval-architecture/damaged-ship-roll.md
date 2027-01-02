# Damaged ship roll in regular waves

**Supply the damaged GZ curve if floodwater can offset the restoring arm
outside the verified GM range.** A compatible curve gives a steady peak of
**5.301°** about a 5° mean heel, exceeding a 5.2° limit by **0.101°**.
The first published screen (revision 1, GM only) returned 0.301° and called
it linear-valid. The revised screen refuses that case. With GZ it reports the 0.301° peak reached from rest and warns
that a larger response may coexist.

With a GZ table the screen uses the integrated peak for every forced case.
For the soft barge at 3.0 m this gives **9.966°**, where revision 1 called
the linear 7.209° valid. With GM alone, the result bounds encounter-periodic
roll within the stated envelope, including the mean heel. In two reproducible
sweeps, 227 of 4,000 draws gave a comparison. The smallest ratio of reported
to integrated roll was 1.117. The largest overprediction was **4.540°**.

For the DTMB 5415 model the damaged natural period is **1.653 s** against
**1.518 s** measured, an overprediction of **8.88%** under the assumptions
below. Accuracy in forced waves is **not established**. The model test checks
period only. The dynamic floodwater moment still needs calibration.

Screening result. Verify with a qualified engineer before use. Use for planning
only. Do not use aboard for emergency decisions or in place of damage stability
rules. No regulatory acceptance or tow clearance follows from an angle margin.

Digitalmodel, issue #9478, slice 1, revision 4, updated 30 December 2026.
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
  it with r = 1 gives the beam-sea moment amplitude M = C kH/2. The paper
  treats intact ships in beam waves at zero speed. This screen assumes unit
  effective slope for the damaged hull and projects the moment to oblique
  headings as M = C (kH/2) sin β at encounter frequency Ω. It omits
  diffraction and speed-dependent changes in the hull coefficients.
* Derive the linear response from J φ″ + B φ′ + C φ = M cos(Ωt). Substituting
  φ = Re[Φ exp(iΩt)] gives (C − JΩ² + iBΩ) Φ = M, hence
  |Φ| = M / √[(C − JΩ²)² + (BΩ)²]. The publisher's HTML for Eqs. 9 and 10
  omits the square on the real term in the denominator. Only Eq. 19 supplies
  the excitation definition here.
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

The floodwater model assumes **absolute roll φ** drives the water. With
K = −Re F and Bt = −Im F / Ω, `coupled_roll_response` solves
Φ = M / [C + K − J Ω² + iΩ (B + Bt)]. For an alternative drive relative
to the wave slope α = (kH/2) sin β cos Ωt, the excess moment is F(φ − α)
in phasor form. Since the wave moment is C times the slope amplitude,
the numerator changes by the factor 1 − F/C. Only the **linear amplitude**
scales by |1 − F/C|. A nonlinear peak requires a new integration. Which
drive better represents a breached compartment is not established.

For the resonance check below F/C = 0.02 − 0.04i, giving a linear amplitude
change of −1.918%. For the 5 m deep soft barge with the 5° table,
GM = 2.769815 m and Ts = 3.737229 s. In zero-speed beam seas the separation
criterion r < 0.8 admits **T > Ts/0.8 ≈ 4.671536 s**. Over this open lower
end through 60 s, the change tends to **−6.308%** at the excluded boundary,
is −0.419% at 13 s and −0.018% at 60 s. At 3.7 s, r = 1.010062 and the
formal change is +9.915%. The solver refuses that frequency.

To reproduce the range, put x = r² and a = 1 + S/C. Then |1 − F/C|² =
[(1 − ax)² + 0.04 a²x] / [(1 − x)² + 0.04 x] for ζs = 0.1. With
S/C = 0.048827475 the derivative is negative up to x = 0.64. Its first
zero is at x ≈ 0.778.

### Limits and interpretation

* Starting from upright, follow the positive GZ segments to the first zero.
  A zero at a knot ends the range even if the next arm is positive. For a
  sign change, interpolate the zero on that segment. For example, a drop
  from 0.05 m at 3° to −0.03 m at 6° gives 3° + 3° × 0.05/0.08 = 4.875°.
  If GZ stays positive through the last knot, the table ends there and the
  vanishing angle is unknown. Downflooding or a supplied limit can shorten
  the available range. Margin equals the available range end minus peak roll.
* The 10% criterion comes from #9478. Find the first exit of GZ from
  [0.9 GM φ, 1.1 GM φ] by intersecting each linear segment with the band.
  The linear amplitude is kept as a diagnostic only.
* **With a GZ table** the roll is always taken from integrating
  J φ″ + (B + Bt) φ′ + mg GZ(φ) + K φ = M cos(Ωt) from rest.
  `damage_stability.interpolate_gz` supplies the positive branch, reflected
  with odd symmetry. Using one solver removes the artificial switch at
  the 10% limit. Nonlinear branches can still jump as wave height varies.
  Divide both coordinates of the hardening table below by four and keep
  its period and damping. The peak from rest rises from **2.087191°** at
  0.6324 m to **6.379501°** at 0.6325 m, both below the 9.462° wall limit.
* **With GM only**, supply the first angle through which GZ is verified
  within the 10% band. For nonzero forcing the screen checks the restoring
  sign, peak-to-peak travel and mean plus higher harmonics as derived below.
  It refuses an inconclusive case and requests GZ. The guarantee covers
  steady motion of period Te within the positive GZ range and governing
  angle. It cannot certify transients, subharmonics or branches outside
  those limits. Without forcing, the upright solution from rest stays at
  zero, with harmonic factor one on the GM-only path.
* A forced GZ result describes the branch reached from rest. The screen
  checks the total restoring moment at every positive knot inside the
  governing angle and at the interpolated endpoint. Linear interpolation
  makes this a sign check on every segment. A nonpositive value, or a
  travel bound reaching the governing angle, triggers a coexistence warning.
  Absence of the warning does not establish uniqueness.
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
  10⁻⁵ times that cycle’s peak absolute angle. Measure each change as
  √[(Δφ)² + (Δφ′/Ω)²]. A fixed angular allowance can accept a transient
  when the wave moment is small. Refuse after 300 cycles without
  convergence. Turning points check peak roll including transients against
  limits. Use 256 equally spaced samples for the final harmonic.

### Why the mean heel matters

Write Bₜₒₜ = B + Bt. Multiplying the equation by roll rate and averaging
over a period cancels the inertia and restoring work. Cauchy–Schwarz gives
rms(φ′) ≤ M/(√2 Bₜₒₜ). Total angular travel in a cycle is at least twice
the peak-to-peak span and at most Te rms(φ′). Thus

**max φ − min φ ≤ π M / (√2 Ω Bₜₒₜ).**

The span bounds absolute heel if the cycle crosses upright. Average the
equation over the cycle. The mean total restoring moment must be zero.
A strictly positive mg GZ(φ) + K φ for positive heel, reflected oddly, forces
a crossing. It still permits nonzero mean heel. With GM only and K ≥ 0,
positive GZ suffices. For K < 0 require the verified band through the governing
angle and 0.9 C + K > 0. Otherwise a second equilibrium can lie inside the
envelope. Require the span bound strictly below the verified linear limit.

For the offset example take GM = 1 m, JΩ²/C = 0.98, K/C = −0.1024,
Ω Bₜₒₜ/C = 0.3648 and M/C = 0.05π/80. The heel knots are (0, 1, 2, 4.6, 8)°
and arms in metres are (0, 1, 2, 0.112, 3.512) × π/180. The 10% band holds
through 2.122990°. On the last segment the total restoring moment divided
by C is 0.8976 times the angle relative to 5°. The periodic excursion is
(0.05π/80) / √(0.0824² + 0.3648²) rad = 0.300810° about that equilibrium.
The minimum exceeds 4.6°, so the entire cycle stays on that segment. The
0.685066° span bound cannot exclude its 5.300810° peak.

### GM-only peak including the mean

Let P = max |φ|, `Zₙ = C + K − J(nΩ)² + i nΩ Bₜₒₜ`, and R = mg GZ − Cφ.
Inside the verified band |R| ≤ 0.1 C |φ|. For the mean and all modes n ≥ 2,
Zₙ Φₙ = −Rₙ. Parseval gives |R₀|² + Σₙ≥₁ |Rₙ|²/2 ≤ (0.1 C P)² for real
harmonic amplitudes. By Cauchy–Schwarz, the sum of absolute mean heel and
higher amplitudes is at most εP, with

**ε = 0.1 C √[1/|Z₀|² + 2 Σₙ≥₂ 1/|Zₙ|²].**

The sum includes n = 2 through 399 explicitly. For n ≥ N = 400,
|Zₙ| ≥ nΩ Bₜₒₜ and |Zₙ| ≥ n² [JΩ² − (C + K)/N²]. Integrate the inverse
squares from N − 1 to infinity, taking the smaller bound when the second
bracket is positive. Refuse ε ≥ 0.5.

This cutoff implies |Zₙ| > 0.1 C for every mode except the fundamental.
Applying Parseval to rms(R) ≤ 0.1 C rms(φ) and subtracting those modes
gives |R₁| ≤ 0.1 C |Φ₁|. In phase with Φ₁ the effective restoring coefficient
therefore lies in [0.9 C, 1.1 C]. In quadrature the forcing must cover
at least Ω Bₜₒₜ |Φ₁|, since energy is dissipated at every harmonic.
Thus |Φ₁| cannot exceed the largest linear amplitude over that stiffness
band. The maximum occurs at an endpoint or at c = (JΩ² − K)/C inside
[0.9, 1.1]. The minimum linear amplitude occurs at an endpoint.
`linear_band_deg` gives those two linear extremes. The screen reports
the maximum times `harmonic_factor` = 1/(1 − ε), since P ≤ |Φ₁| + εP.
Both the band maximum and the resulting peak must fit the verified range.

## Independent checks

All inputs below are synthetic except the damaged-ship comparison.

| Check | Independent derivation | Test criterion |
|---|---|---|
| Resonance | m = 10⁶ kg, GM = 1 m, R² = 4.9 m², Ω² = g/5, H = 0.1 m in beam seas. With b = π m, tanh(πh/b) = 0.8, ζs = 0.25 and S/C = 0.1, D = 1.2 − 0.4i. For BΩ/C = 0.16, impedance divided by C is 1 − 0.98 − 0.02 + 0.20i. | Linear (0.01/0.20) rad = 2.864789°, relative tolerance 10⁻⁶; the straight GZ integrated to 2 × 10⁻⁵ |
| GM-only band | The same case with GM 1 m and a 7° verified limit. Z(c)/C = c − 1 + 0.2i: resonance c = 1 inside the band gives 0.05 rad; both ends give 0.01/√0.05 rad. Z(nΩ)/C has real part 0.98(1 − n²) and imaginary part 0.2n, giving ε = 0.114798 including the mean. | Band 2.562345° to 2.864789°, reported 3.236312°. A 3° limit is refused by the span bound 6.363961° |
| Soft barge | The after-merge read's barge with GZ = 3.2 sin φ (1 − 1.6 φ/60), φ in degrees. | 9.966°, 10.31° and 10.39° at 3.0, 3.05 and 3.06 m; 9.78° for the 1° table at 1.17 m, 12 s |
| Free decay | φ″ + 0.2 φ′ + φ = 0 has roots −0.1 ± i√0.99. From 0.1 rad at rest, the first positive return is 0.1 exp(−0.2π/√0.99) rad with zero rate. | Absolute tolerance 10⁻¹⁰ in rad and rad/s |
| Straight GZ | At the same resonance the integrated first harmonic tends to −0.05i rad. | Relative tolerance 2 × 10⁻⁵ |
| Piecewise GZ | A slope change from 1 to 1.5 at 1° meets the upper band at 1.25°. The independent peak below is 2.043500°. The opening at 7° governs before the GZ zero at 20°. | Absolute tolerance 0.0001°, margin 4.9565° |

For weak forcing, use the barge below at zero speed with H = 0.01 m,
T = 22 s, damping 0.02 of critical and GZ = 0.75 φ at 0°, 5° and 20°.
At heading 0.1°, M/C = 7.255921 × 10⁻⁸ and the coupled impedance
Z/C = −0.005664055 + 0.046498691i. The straight arm makes |M/Z| the
exact peak in radians. The floodwater moment is |F| times that peak.

| Quantity at 0.1° | Exact steady response | Integrated from rest |
|---|---|---|
| Peak roll | 0.00008875158° | 0.00008875070° |
| Floodwater moment | 1.131284 N·m | 1.131273 N·m |
| Floodwater share | 0.150087 | 0.150085 |

Table. Weak forcing with straight GZ. The regression checks all three
quantities at 0.1°, 0.05° and 0.000001° to a relative tolerance of 2 × 10⁻⁵.
This checks numerical convergence for these inputs. Forced-wave accuracy
for a damaged hull remains unestablished.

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

No. The reproducible hardening case in `test_hardening_jump_refused_without_gz`
uses GZ = 3 φ (1 + 4.7 φ²) with φ in radians, 5° knots, damping 0.02,
H = 2.608 m and Te = 0.818 Tn. The band maximum 9.445119° is below both
the 9.658345° linear limit and the 9.462401° wall limit. The GM-only
screen refuses the 157.296° span bound. With GZ the integration reaches
the wall limit. Lifting that limit and the 15° cutoff for diagnosis gives
a steady peak from rest of **25.60°**.

`scripts/reusable/damaged_roll_band_sweep.py` compares the GM-only answer
with the integration of the same GZ table. It samples five families
(softening sin φ (1 − pφ) and φ (1 − pφ²), hardening φ (1 + pφ²), and
curves approaching the lower or upper band edge), 1° and 5° tables, Te/Tn
from 0.6 to 6, damping 0.02 to 0.5 of critical and depths of 2 m and 5 m.
Only the GZ integrations lift the 15° and wall limits. Starts are rest,
1.0 and 1.5 times the reported peak. The comparison uses the peak from
rest. An upper branch here means a restart exceeds that peak by over 1%.

| Run | Cases evaluated | Answers inside limits | Smallest reported/integrated | Largest overprediction | Largest ratio | Upper branch |
|---|---|---|---|---|---|---|
| `--cases 2400 --seed 4` | 1,679 | 40 | 1.124 | 1.155° (5.738 vs 4.583°) | 1.395 | 0 |
| `--cases 1600 --seed 5 --edge` | 1,131 | 187 | 1.117 | 4.540° (10.380 vs 5.840°) | 2.210 | 0 |

Table. GM-only answers against the integrated GZ roll. Cases refused at the
1 m probe are excluded from the evaluated count. Of the remaining cases,
994 and 498 exceeded the wave-slope limit at the final height, leaving
685 and 633 respectively for the roll checks.

The largest difference occurs on the lower-edge family with 5° knots,
damping 0.05 and Te/Tn ≈ 1.130. These fixed starts sample possible
responses. They cannot rule out other branches. The earlier exploratory
drafts are unavailable and their results are unconfirmed.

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

## Flooded barge roll against heading and speed (slice 3)

[`damaged_barge_roll_map.py`](../../../examples/naval_architecture/damaged_barge_roll_map.py)
uses the principal dimensions and summer displacement of the
[Crowley 400-L launch barge sheet](https://www.crowley.com/wp-content/uploads/2020/11/CM_Solutions_400LSeriesBarge_SpecSheet.pdf):
121.92 × 30.48 × 7.62 m and 21,327.91 t. The box hull, KG 7.0 m, the
20 × 10 m centre room (μ 0.95), the deck hatch, R = 0.40 B, 10% damping
and the 1.0 m, 8.0 s wave are assumed. By lost buoyancy the damaged GM is
9.701 m and Tn = 7.853 s. The hatch immerses at 13.239°, which sets the
range end. Peak roll from rest, in degrees:

| Heading (deg) | U 0 m/s | U 2 m/s | U 4 m/s |
|---|---|---|---|
| 0 | 0.00 | 0.00 | 0.00 |
| 30 | 4.48 | 2.72 | 1.74 |
| 60 | 7.82 | 5.98 | 4.31 |
| 90 | 9.07 | 9.07 | 9.07 |
| 120 | 7.82 | 6.35 | 4.15 |
| 150 | 4.48 | 2.67 | 1.43 |
| 180 | 0.00 | 0.00 | 0.00 |

Table: Roll of the flooded barge. 0° is following seas and 180° head seas.

Beam seas give 9.07°, leaving a margin of 4.17° to the hatch. The linear
value worked by hand is 9.02°, and the roll is larger because GZ softens once
the deck edge immerses at 6.44°. Speed only changes the encounter period off
beam. At 120° and 4 m/s, Te = 6.90 s is further from Tn than 8.0 s is, and
the roll falls to 4.15°. Eleven of the 21 cells warn that a larger steady roll is not
excluded. The zeros at 0° and 180° are not a finding, because parametric roll
is not modelled. `tests/naval_architecture/test_damaged_barge_roll_map.py`
checks GM, Tn and the linear value by hand.

## Continual improvement

Replace the Parseval harmonic allowance by a sharper bound so that GM-only
answers at long periods are not refused. Search for subharmonic and upper
branches with a continuation method instead of fixed restarts.

Obtain measured damaged inertia, effective flooded surface and a regular-wave
moment series for the same loading condition. Check the transfer and the
screening limits against independent forced-wave measurements.
