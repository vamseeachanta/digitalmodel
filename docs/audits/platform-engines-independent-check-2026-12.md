# Floating platform screens — independent check, 20 December 2026

Main understated heave in four of the six finite-depth cases with added mass.
It also allowed a hull contact to disappear, reported spare ballast on an
overweight unit and returned PASS with an undefined riser margin. The corrections
below address the calculations and data checks. Design suitability is **not
established**. The cases are invented except for the identified OC4 comparison.

The baseline is `d28bf0239` on main. The comparison covers #5474, #5468, #5475
and #5476. The geometry calculation in #5468 is `semisub_stability`. The separate
`floating_platform_stability` check also has a semisubmersible setting. Both were
exercised. The previous fixes for the missing added mass (#5484) and trimmed GM
(#5489) stand. Open PR #5494 concerns the trim description.

| Calculation | Independent cases | Baseline agreement | Corrected agreement |
|---|---:|---:|---:|
| Spread, intact and four losses per spread | 30 | 30 | 30 |
| Semisubmersible geometry and ballast | 30 | 22 | 30 |
| Semisubmersible righting arm and wind | 30 | 0 | 30 |
| Heave force, period and displacement ratio | 30 | 24 | 30 |
| Riser travel and both margins | 30 | 28 | 30 |

Table 1. A case counts only when every compared value meets its tolerance. The
righting-arm set deliberately puts both integration limits between samples.
These counts exclude invalid-input probes, extra limiting cases and the two
floods. Signed changes below are corrected minus main. Values are rounded for
display after comparison.

## Spread mooring

An unstretched element of length ds carries horizontal force H and vertical
force V. Moving down the line, vertical balance reduces V by w ds until
touchdown. Tangent direction is (H,V)/T with T = hypot(H,V). Multiplication
by stretched length (1 + T/EA) ds gives the vector increment
(H,V)(1/T + 1/EA) ds. Below touchdown the bed carries the weight. The
horizontal increment becomes (1 + H/EA) ds. A slack line with H = 0 can store
excess length on the bed.

The [separate calculation](../../tests/marine_ops/marine_engineering/test_spread_independent.py)
uses 48-point Gauss integration per suspended piece. The prescribed fairlead
components determine the initial span, rise and pretension. The two offset
components and all remaining H,V pairs are then solved simultaneously. Two
equations balance the applied force and the horizontal line forces directed to
their fixed anchors. Each line adds two equations for span and rise. All
residuals are below 1e−7 in m or kN. The production solver instead uses
closed-form segment integrals and nested scalar solves. The comparison converts
kN to N at the interface.

All four fairleads are 10 m below water at the plan origin. Azimuths are
0°, 90°, 180° and 270°. Each tuple below gives length in m, submerged weight
in kN/m, EA and breaking load in kN, starting at the anchor.

- A uses (300, 1, 100000, 1000) with H,V = 90,150 kN. Span is 265.811610 m,
  rise 85.041057 m and bed length 150 m.
- B uses the same chain with 200,300 kN at incipient lift-off. Span is
  239.552643 m and rise 161.005128 m.
- C uses (100, 1, 100000, 1000), (150, 0.2, 20000, 550), (50, 1, 100000, 1000)
  with 180,220 kN. Span is 238.312980 m and rise 179.425651 m. The anchor
  carries 220 − 100 − 30 − 50 = 40 kN vertically.

| Load kN / heading ° | A | B | C |
|---|---:|---:|---:|
| 0 / 0 | 23.885 / 5.4897 | 33.118 / 2.6268 | 27.151 / 1.9620 |
| 1 / 90 | 24.359 / 5.4746 | 33.351 / 2.6233 | 27.378 / 1.9576 |
| 10 / 180 | 28.893 / 5.3392 | 35.465 / 2.5913 | 29.425 / 1.9151 |
| 20 / 270 | 34.417 / 5.1890 | 37.845 / 2.5548 | 31.706 / 1.8637 |
| 25 / -20 | 36.420 / 5.0596 | 38.677 / 2.5230 | 32.495 / 1.8126 |
| 40 / 45 | 39.099 / 4.7358 | 39.776 / 2.4559 | 33.533 / 1.7154 |
| 50 / 405 | 43.147 / 4.5337 | 41.436 / 2.4108 | 35.085 / 1.6554 |
| 60 / 110 | 55.352 / 4.2794 | 46.498 / 2.3724 | 39.625 / 1.5902 |
| 90 / 225 | 58.299 / 3.7542 | 47.863 / 2.2270 | 40.896 / 1.4322 |
| 150 / 32 | 78.475 / 2.8483 | 60.802 / 1.9563 | 51.377 / 1.1297 |

Table 2. Each cell gives the largest single-loss offset in m and the smallest
single-loss segment factor. Different losses may govern. The factor is breaking
load divided by the larger end tension. All 150 equilibria include the expected
lines. Offset components and grounded lengths agree within 0.000020 m, forces
within 0.1 N and factors within 2 parts per million. At zero load in A, two
axial lines give 2 dH/dX at fixed rise and the two rotating lines give 2H/X.
The resulting stiffness agrees within 10 parts per million.

At the fairlead a hull point at −11 m gives −1 m clearance. Another at −9 m
gives +1 m. Reusing the name replaced contact with +1 m, an overstatement of
2 m. Duplicate names and invalid coordinates now stop the screen. Valid line
results are unchanged. Break transients and minimum three-dimensional distance
are not established by a static vertical-plane calculation.

## Semisubmersible stability

The [geometry and criteria calculations](../../tests/naval_architecture/test_platform_stability_independent.py)
use four 10 × 8 m columns on centres 50 × 40 m, a 5 m high pontoon and a
25 m column top. Both densities are 1 t/m³. Twin pontoon volume is
2 × 60 × 10 × 5 = 6000 m³. The ring encloses an additional
2 × 10 × 30 × 5 = 3000 m³. For draft D and pontoon volume P,

- V = P + 320(D − 5) and KB = [2.5P + 160(D² − 25)]/V by integration of z dV.
- Integrating y² and x² over the columns gives transverse and longitudinal
  waterplane moments 40(24³ − 16³)/3 and 32(30³ − 20³)/3 in m⁴.
  A small rotation moves the buoyancy centre by I/V times the angle.
- Two 20 × 8 × 5 m tanks take water mass W. Its centroid stands at W/640 m
  above the keel. Combined KG is [10(V − W) + W²/640]/V. Liquid transfer in
  each slack tank subtracts its free-surface moment divided by V from GM.
  The two total corrections are 40 × 8³/(12V) and 16 × 20³/(12V) m.
  Empty and pressed-full tanks contribute zero. GM = KB + I/V − KG − correction.

The matrix crosses both shapes with drafts 5.01, 15 and 24.99 m and W = 0,
400, 800, 1200 and 1600 t. With one tank unavailable, the margins are +800,
+400, 0, −400 and −800 t. The checks use relative tolerance 1e−6 with an
absolute floor of 1e−12 at zero. The direct GM function receives the
independently calculated inertia and fluid KG in all 30 cases.

| Form / draft m / water t | Baseline error | Change in GM transverse / longitudinal, m |
|---|---|---:|
| Twin / 5.01 / 0 | Spurious free surface | +0.284293 / +1.776830 |
| Twin / 5.01 / 1600 | KG 10 → 8.001066 m | +1.998934 / +1.998934 |
| Ring / 5.01 / 1600 | Spurious free surface | +0.189562 / +1.184764 |
| Ring / 24.99 / 0 | Spurious free surface | +0.110846 / +0.692785 |
| Ring / 24.99 / 1600 | KG 10 → 9.220617 m | +0.779383 / +0.779383 |

Table 3. Main understated GM. In the free-surface rows the two corrections
decrease by the listed amounts to zero. Summation and subtraction had moved
empty or full tanks across a discontinuity. Volumes now use accurate summation.
Only discrepancies within four floating-point spacings of displacement are
snapped to the nearest empty, single-loss or full boundary.

At W = 800 t, the twin 5.01 m and ring 24.99 m margins increased by
9.095e−13 and 3.638e−12 t to zero, changing insufficient to sufficient.
The ring 5.01 m margin decreased by 3.638e−12 t to zero. At that draft the
empty ring's apparent −3.638e−12 t water demand also becomes zero.

At 15 m the twin displaces 9200 t. A 9300 t dry weight needs −100 t of
ballast. Main reported 800 − (−100) = +900 t spare. The deficit is **−100 t**
(−1000 t change), so the result is insufficient. An empty tank list with
200 t required now reports the shortfall. Overlapping tank volumes, spaces
outside the buoyant boxes, duplicate flood labels and unknown hull keys are
refused. These checks prevent counting the same capacity twice or losing a case.

### Flooded equilibrium

Two separate 4 × 8 × 5 m voids at y = ±20 m each lose 128 m³ at permeability
0.8. With no ballast, the draft becomes 15 + 128/320 = 15.4 m. Subtract
128 × 2.5 from the new vertical volume moment and divide by the original
9200 m³. At slope u the column wedges add transverse shift BM u and vertical
shift BM u²/2. Zero moment about G requires
u(GM + BM u²/2) = 128 × 20/9200. The root gives ±1.697368° toward the
flooded side. Both draft and heel agree within 1e−6 m and 1e−6° respectively.
The inclined waterline remains wholly on the columns. Large-angle flooding
outside this range is not established by this comparison.

### Righting arm and wind

Wind pressure in kPa times area times lever gives kN m. Dividing by
9.81 × displacement in tonnes × GM gives sin(heel). GM values 0.99, 1, 2, 4
and 100 m cross ratios 0, 0.1, sin(16°), 0.3, 1 and 1e6. The last exceeds
the model's restoring moment and fails. The code's 16° and 1 m thresholds
are tested as implemented. Their applicability to a specific unit is not
established.

For GZ samples (0°, 0), (20°, 0.4), (50°, 0.1), the straight segment gives
0.3 m at 30° and 0.2 m at 40°. Main stopped both integrals at 20°. Clipping
the trapezoids gives 7.5 and 10 m-degrees. The areas in m rad rise from
0.069813 each to 0.130900 (+0.061087) and 0.174533 (+0.104720). Twelve
cases now pass the 0.05 and 0.08 m rad minima and the other criteria.

The opposite error matters more. For (0°, 0), (30°, 1), (50°, −9), the
30–40° contribution is −15 m-degrees. It cancels the first +15. The
0–40° area falls from 0.261799 to 0 m rad (−0.261799), changing PASS to
FAIL. Curves covering only 0–29°, 0–30°, 0–39° or 1–40° also lose their
passes. The old 29° proxy of 0.966667 m at 30° is now not established.
Unordered and repeated angles are refused. A 17° heel cannot pass using a
conflicting wind flag.

GM alone leaves KB, KG and BM not established. Those fields now return
`None` in the standalone verdict. Where the workflow has geometry, its
10250 t, 1.025 t/m³, 120000 m⁴ case returns KB 0 → 4 m, KG 0 → 10 m and
BM 6 → 12 m (+4, +10, +6 m). GM stays 6 m.

## Heave

The [independent wave calculation](../../tests/naval_architecture/test_heave_independent.py)
solves g k tanh(kh) = ω² by bracketing and integrates cos(kx cos β)
and cos(ky sin β) over each rectangle by quadrature. At unit wave amplitude
the incident pressure is ρg cosh(k(z+h))/cosh(kh). The vertical momentum
equation gives acceleration −(∂p/∂z)/ρ = −gk sinh(k(z+h))/cosh(kh).
It vanishes at the bed. Multiplying this acceleration by added mass gives the
inertia force. Main used −ω² times the pressure factor. The two depth factors
converge to exp(kz) in deep water. See [MIT wave kinematics](https://web.mit.edu/fluids-modules/www/potential_flows/LecturesHTML/lec19bu/n6.html)
and [the fluid acceleration term](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Morison%27sequation.htm).

Upward pressure on bottoms minus downward pressure on submerged tops plus
inertia gives F in kN/m. With restoring stiffness C = ρg A, mass M including
added mass, and damping B, harmonic balance gives Tn = 2π√(M/C) and
RAO = |F| / hypot(C[1 − (Tn/T)²], ωB). Setting plan phase to unity and
bracketing F = 0 gives the in-phase cancellation period Tc.

A 6 × 4 m column reaches −10 m. A 12 × 8 m base extends down to −18 m.
Density is 1 t/m³, gravity 9.80665 m/s², dry mass 1008 t, damping 80 kN s/m
and C = 235.3596 kN/m. Tn is 13.003018 s without added mass and 15.367925 s
with 400 t. Neither changes. The added mass supplied to the model is unchanged.

| Depth m / added t / heading ° | Tc s | 5 s | 10 s | 13 s | 15 s | 17 s | 30 s |
|---|---:|---:|---:|---:|---:|---:|---:|
| Deep / 0 / 0 | 10.580547 | 0.052051 | 0.086104 | 1.474916 | 1.363562 | 1.160597 | 1.008022 |
| Deep / 400 / 90 | 13.388111 | 0.071634 | 0.323238 | 0.098469 | 1.050403 | 1.407372 | 1.014524 |
| 200 / 0 / 30 | 10.580536 | 0.053926 | 0.087163 | 1.474347 | 1.364887 | 1.163551 | 1.014478 |
| 25 / 0 / 0 | 8.456434 | 0.049268 | 0.318325 | 3.113567 | 2.182341 | 1.624187 | 1.106651 |
| 25 / 400 / 0 | 10.119409 | 0.061163 | 0.008576 | 0.822928 | 3.337267 | 2.739217 | 1.173983 |

Table 4. Independent displacement ratios in m/m. The revised force, ratio and
Tc meet 1e−9 relative tolerance. Only the last row changes. Tc falls from
11.285788 to 10.119409 s (−1.166380 s).

| T s | Force on main → corrected, kN/m | Δ force | RAO on main → corrected, m/m | Δ RAO |
|---|---:|---:|---:|---:|
| 5 | −124.970191 → −121.751882 | +3.218309 | 0.062780 → 0.061163 | −0.001617 |
| 10 | −43.794325 → −2.782317 | +41.012008 | 0.134995 → 0.008576 | −0.126419 |
| 13 | 48.855205 → 83.301009 | +34.445804 | 0.482639 → 0.822928 | +0.340289 |
| 15 | 89.462351 → 118.439636 | +28.977286 | 2.520776 → 3.337267 | +0.816491 |
| 17 | 118.746896 → 142.995059 | +24.248163 | 2.274719 → 2.739217 | +0.464499 |
| 30 | 195.598330 → 204.747870 | +9.149540 | 1.121521 → 1.173983 | +0.052462 |

Table 5. Main overstated motion at 5 and 10 s and understated it at 13–30 s
in the tested set. At 15 s, each metre of wave amplitude consumes another
0.816491 m of travel at each riser stop, all else equal.

### Refusal and comparison checks

A 1000 m deep single column has only positive in-phase bottom pressure.
Multiplication of small positive forces underflowed and produced a false
3.249925 s cancellation. No cancellation now returns. Zero and missing
damping both withhold the response from 8.5 to 11.5 s inclusive for a 10 s
oscillator. Invalid environmental inputs, members below the bed, blank
coefficient sources and unknown input keys are refused.

A matching point at 15 s alone used to release the response. A supplied
reference now has to cover both 13 and 17 s with distinct positive periods
and one finite non-negative amplitude per period. A nonzero estimate at a
zero reference has no finite relative error and is refused. The comparison
includes every in-band reference and requested period, each whole second,
Tc and Tn. Exact knots alone missed the peaks at 15 and 15.25 s in the
synthetic tests. The greatest error between unsampled periods is not established.

### OC4 check at 200 m

The [OC4 comparison](semisub-heave-oc4-2026-12-20.md) uses the existing
[L02 fixture](../../tests/fixtures/solver/L02_OC4_semi_sub.xlsx). The independent
calculation integrated the circular chord width using
4R² ∫ sin²θ cos(kR cos θ) dθ over 0 to π/2 for each disk. Multiply each
area integral by the face pressure or, for the inertia term, by the centre
acceleration times added mass per plan area. The three outer stacks have
radii 6 and 12 m and a common phase sum 2 exp(−14.43ik) + exp(28.87ik).
The central column has radius 3.25 m. With the fixture's 14772.212623 t
added mass and 9.499508 kN s/m interpolated damping, Tn stays 17.439890 s.
The in-phase Tc drops from 15.278854 to 15.270802 s (−0.008052 s). The
interpolated reference there drops 0.349581 → 0.348041 m/m (−0.001540).

| Period s | Main m/m | Revised m/m | Change m/m |
|---|---:|---:|---:|
| 13 | 0.264804 | 0.264682 | −0.000122 |
| 14 | 0.205403 | 0.204901 | −0.000501 |
| 15 | 0.052579 | 0.050835 | −0.001744 |
| 16 | 0.371077 | 0.377093 | +0.006016 |
| 17 | 2.869072 | 2.903636 | +0.034564 |
| Tn | 200.650755 | 203.002945 | +2.352189 |

Table 6. Estimates for comparison only. At 17 s the maximum relative error
rises from 196.2420% to 199.8109% (+3.5688 percentage points). Both exceed
20%. The response remains refused. Additional comparisons at 13.5, 14.5,
15.5, 16.5 s and Tc give 0.242546, 0.145095, 0.103101, 0.960481 and
0.022607 m/m respectively.

## Riser travel

The [independent calculation](../../tests/drilling_riser/test_travel_independent.py)
uses a 50-digit decimal square root. Horizontal excursion X is the sum of
steady and dynamic amplitudes. The vertical leg of the triangle is
√(L² − X²), so set-down is the difference from L. Bottom tension is top
tension less wL. Integrating linear strain gives extension equal to L times
the mean of the end tensions divided by EA. Heave, tide and draft amplitudes
sum to E. The down margin is 200 − E − set-down. The up margin is 4 − E
with a tensioned neutral and decreases by the extension with an untensioned
neutral. All lengths are in metres. This is the specified coincident-peak
envelope. Actual phase and tensioner dynamics are not established.

| X / E / w (N/m) | Up, tensioned | Up, untensioned for three lengths | Down for three lengths |
|---|---:|---|---|
| 0 / 0 / 0 | 4 | 3.401, 1.604, −55.900 | 200, 200, 200 |
| 40 / 3.5 / 500 | 0.5 | 0.151, −0.896, −34.400 | 195.700, 196.100, 196.420 |
| 600 / 0 / 200 | 4 | 3.501, 2.004, −45.900 | 0, 107.878, 181.984 |
| 799 / 6.25 / 599 | −2.25 | −2.550, −3.448, −32.200 | −204.919, 27.216, 161.779 |
| 999.999999 / 3.75 / 50 | 0.25 | −0.324, −2.046, −57.150 | −803.705, −71.699, 146.124 |

Table 7. Independent margins for L = 1000, 2000 and 10000 m in that order,
EA = 1e9 N and top tension (599 N/m)L + 1 N. Both neutral settings give the
same down margin. All 30 verdicts agree. The revised travel and margins agree
within 1e−10 m, extension within 1e−12 relative.

At X = 999.999999 m and L = 1000 m, subtracting the squared sides inflated
the drop by 1.72e−10 m under both settings. Factoring and scaling the
radicand raises the down margin from −803.705278640690 to −803.705278640518 m.
The limit X = 600 m on that length gives a 200 m drop and exactly zero margin.

A separate scale test uses L = 5e160 m and X = 3e160 m with zero available
travel. Squaring overflowed, giving an undefined margin and PASS. The
3–4–5 triangle gives a **−1e160 m** down margin and FAIL. Unrepresentable
stretch and travel sums are refused. A 0.0001 m overrun formerly displayed
as 0.000 m now displays 0.0001 m. The numeric verdict remains FAIL.

## Reproduction

With the project's Python 3.12 test environment, run the independent checks
and the revised fixture assertions from the repository root.

```sh
python -m pytest -q \
  tests/marine_ops/marine_engineering/test_spread_independent.py \
  tests/naval_architecture/test_platform_stability_independent.py \
  tests/naval_architecture/test_heave_independent.py \
  tests/naval_architecture/test_semisub_heave.py \
  tests/drilling_riser/test_travel_independent.py
```

Using the baseline sources with these tests produced 94 failures and 114
passes. The failing checks comprise 5 mooring, 55 stability, 26 independent
heave, 2 heave fixture or sampling and 6 riser cases. Several failures exercise
the same defect. No baseline output supplies an expected value.
