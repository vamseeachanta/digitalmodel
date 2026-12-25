# MoorDyn matched cases against the repository catenary (#5778, pilot P15)

**Recommendation: adopt MoorDyn 2.7.2 as an optional adapter** for dynamic fairlead tension (extra `mooring-dynamics`, module `subsea/mooring_analysis/moordyn_adapter.py`). Keep the repository `CatenarySolver` for static work.

- **Statics.** MoorDyn agrees with the repository catenary within 0.028 % in fairlead H at 80 segments for a 76 mm chain and a 76 mm wire, and node heights agree within 0.019 m. The repository solver agrees with an independent closed-form solution within 1e-8.
- **Dynamics.** MoorDyn reproduces the published Low and Langley (OMAE2006-92171) fairlead-tension curves for a 10 m, 27 s fairlead oscillation within 0.81 kN. The acceptance limit in MoorDyn's own test suite is 1.0 kN.
- **Amplification.** On that line the quasi-static catenary underestimates the fairlead tension range by a factor of 6.3 (surge) and 4.7 (heave). Sway is excluded: its quasi-static range is only 0.042 kN, so the ratio is not meaningful. Quasi-static tension ranges therefore do not establish fatigue damage for lines with this level of dynamic response.

Test module: `tests/subsea/mooring_analysis/test_moordyn_matched_cases.py`. MoorDyn tests skip when the package is absent; the hand-calculation tests always run. Environment: MoorDyn 2.7.2 from PyPI, Python 3.12, Linux x86-64, on the worker's cloud sandbox.

## 1. Cases and comparators

| Case | Input | Quantity | Comparators |
|---|---|---|---|
| S1 chain | 76 mm chain from the MoorPy 1.3.0 default library: m 115.52 kg/m, volume diameter 0.1368 m, EA 494.408 MN, w 985.121 N/m. L 800 m, X 760 m, rise 150 m, anchor on a frictionless bed | Fairlead H, T and line shape | Hand calculation, repository solver, MoorDyn at 40 and 80 segments |
| S2 wire | 76 mm wire from the same library: m 30.572 kg/m, volume diameter 0.08968 m, EA 560.850 MN, w 236.320 N/m. L 500 m, X 470 m, rise 150 m, fully suspended | Fairlead H, T and line shape | As S1 |
| S3 Low and Langley static | L 170 m, X 100 m, rise 50 m, d 0.396 m, m 165 kg/m, EA 500 MN, EI 120.8 kN m², ρ 1000 kg/m³, g 9.807 m/s², w 410.295 N/m, fully suspended | Fairlead H, fairlead V and anchor V | Published values, hand calculation, repository solver, MoorDyn with EI 0 and with EI 120.8 kN m² |
| D1–D3 Low and Langley dynamic | Line S3. Fairlead motion of 10 m amplitude and 27 s period in surge (D1), sway (D2) or heave (D3), ramped in over one period | Fairlead tension history over 80 s | Published curves, repository quasi-static catenary at the extreme offsets |

Table 1. Matched cases. Seawater density for S1 and S2 is 1025 kg/m³ and g is 9.80665 m/s². The MoorPy values are generic open-library curves, not supplier catalogue data. Low and Langley is Y. M. Low and R. S. Langley, *Dynamic Analysis of a Flexible Hanging Riser in the Time and Frequency Domain*, OMAE2006-92171. The paper tabulates the line, the static reactions, the motions and the wave cases. The published tension curves were digitised by the MoorDyn authors and are copied, with the MoorDyn BSD-3-Clause licence, into `tests/fixtures/moordyn/low_langley_2006/`. The input here follows MoorDyn's `line.txt` for that test but omits its external wave kinematics, which cases D1–D3 do not use.

The hand calculation solves the elastic catenary closed form (Irvine, *Cable Structures*, 1981; Jonkman, NREL/TP-500-41958, 2007, Sec. 2.5, printed pp. 39–40) directly with `scipy.optimize.fsolve`. For a fully suspended line, Jonkman's (2-35), with Va = V − wL:

- X = (H/w)[asinh(V/H) − asinh(Va/H)] + HL/EA
- Z = (H/w)[√(1 + (V/H)²) − √(1 + (Va/H)²)] + (VL − wL²/2)/EA

For a grounded line, Jonkman's (2-37a,b) with the bed friction set to zero, and LB = L − V/w lying on the bed (2-38):

- X = LB + (H/w) asinh(V/H) + HL/EA
- Z = (H/w)[√(1 + (V/H)²) − 1] + V²/(2EAw)

## 2. Static results

| Case | Quantity | Hand calculation | Repository | MoorDyn 40 seg | MoorDyn 80 seg | Shape, max abs dz at 80 seg |
|---|---|---|---|---|---|---|
| S1 chain | H, kN | 402.169 | 402.169 | 401.679 (−0.122 %) | 402.056 (−0.028 %) | 0.019 m |
| | T fairlead, kN | 549.795 | 549.795 | 549.289 (−0.092 %) | 549.685 (−0.020 %) | |
| S2 wire | H, kN | 184.130 | 184.130 | 184.077 (−0.029 %) | 184.117 (−0.007 %) | 0.007 m |
| | T fairlead, kN | 219.571 | 219.571 | 219.519 (−0.024 %) | 219.560 (−0.005 %) | |

Table 2. Static fairlead loads. Percentages are relative to the repository solver. The repository and the hand calculation agree within 1e-8 relative in H and V. In S1, 419.800 m of chain lies on the bed. Shape is the largest difference in height between the 79 interior MoorDyn nodes (80 segments, 81 nodes ordered from anchor to fairlead) and the repository profile at the same horizontal position; the two end nodes are prescribed and are not counted.

| Quantity, kN | Published (MoorDyn test criterion 0.2) | Hand calculation, EI 0 | Repository, EI 0 | MoorDyn, EI 0 | MoorDyn, EI 120.8 kN m² |
|---|---|---|---|---|---|
| Fairlead H | 11.40 | 11.472 | 11.472 (+0.63 %) | 11.471 | 11.373 (−0.24 %) |
| Fairlead V | 45.71 | 45.722 | 45.722 (+0.03 %) | 45.722 | 45.716 (+0.01 %) |
| Anchor V | 24.04 | 24.028 | 24.028 (−0.05 %) | not extracted | not extracted |

Table 3. Case S3 against the published static values, which the paper tabulates. The 0.2 kN is the acceptance criterion of MoorDyn's own test, not an uncertainty given in the paper. Percentages are relative to the published value. MoorDyn values are 68 segments: the mean over the second half of a 20 s fixed-fairlead hold.

**Findings.**

- The MoorDyn error against the repository falls by a factor of 4 from 40 to 80 segments in S2, which is second-order convergence. In S1 it falls by 4.3. The error at 20 segments was +0.333 % in S1 (same run, not tabulated). This means bed contact makes coarse meshes non-monotonic. The 20/40/80 segment-convergence guard in the adapter remains necessary.
- In S3 the repository H exceeds the published H by 0.072 kN (0.63 %), which is inside MoorDyn's 0.2 kN test criterion. With EI set to 0, MoorDyn gives 11.471 kN and matches the repository and the hand calculation. With EI 120.8 kN m² it gives 11.373 kN. The difference therefore comes from bending stiffness, which the repository catenary omits; neither solver is in error. For a flexible pipe or jumper with this bending stiffness, the catenary H is about 0.9 % high. For chain and wire, where EI is negligible, no correction is needed.
- No error was found in the repository catenary; no issue was opened.

## 3. Dynamic results (published Low and Langley curves)

| Case | Motion | Published T max / min, kN | MoorDyn T max / min, kN | Max abs error, kN (RMS) | Quasi-static T max / min, kN | Peak amplification, published / MoorDyn | Range amplification, published / MoorDyn |
|---|---|---|---|---|---|---|---|
| D1 | surge ±10 m | 52.24 / 41.48 | 52.23 / 41.70 | 0.526 (0.154) | 48.165 / 46.455 | 1.085 / 1.084 | 6.29 / 6.16 |
| D2 | sway ±10 m | 49.12 / 44.29 | 49.16 / 44.40 | 0.331 (0.117) | 47.181 / 47.140 | 1.041 / 1.042 | excluded (quasi-static range 0.042 kN) |
| D3 | heave ±10 m | 57.78 / 36.78 | 57.61 / 36.95 | 0.810 (0.365) | 49.377 / 44.955 | 1.170 / 1.167 | 4.75 / 4.67 |

Table 4. Fairlead oscillation, 10 m amplitude, 27 s period, 80 s after the ramp. The quasi-static values come from the repository catenary at the extreme fairlead positions: span 110 m and 90 m in D1, span √(100² + 10²) m in D2, and rise 60 m and 40 m in D3. Peak amplification is the maximum tension divided by the quasi-static maximum. Range amplification is (max − min) divided by the quasi-static (max − min). In D2 the quasi-static range is 47.18129 − 47.13953 = 0.04176 kN, so the published ratio, 4.83022 / 0.04176 ≈ 115.7, reflects the near-zero denominator and is excluded. The comparison points are the digitised times of the published curves: 779, 791 and 775 points.

**Findings.**

- MoorDyn reproduces the published curves within 0.81 kN, which is 1.4 % of the D3 peak tension. Every sample meets MoorDyn's own 1.0 kN acceptance limit for these digitised curves; the test requires every time, reference and prediction to be finite and checks the error at each sample, as MoorDyn's driver does. The test replays MoorDyn's C++ `case123` driver through the Python API.
- On this line the dynamic peak is 4–17 % above the quasi-static peak. In surge and heave the dynamic range is 6.3 and 4.7 times the quasi-static range; sway is excluded (above). With an S-N or T-N slope of 3, these published range factors multiply the damage per cycle by about 249 (surge, 6.289³) and 107 (heave, 4.748³). Fatigue damage from a quasi-static tension range is therefore not established for lines with significant inertia and drag.
- The amplification belongs to this line, motion and set of coefficients (Cd 1.0, Ca 1.0). Dynamic amplification for a project line is **not established**. It needs project line properties, sourced hydrodynamic coefficients and fairlead motions from the vessel RAOs.

## 4. Recommendation

| Option | Decision | Reasons |
|---|---|---|
| Adopt as an optional adapter | **Yes** | It is the only open, BSD-3-Clause tool here that gives a dynamic tension history (Table 4), and it is validated against a published case. Statics close on the repository solver (Table 2). It installs from a PyPI wheel with no compiler. It is declared as the optional extra `mooring-dynamics` (`moordyn==2.7.2`), and its tests skip when the package is absent. |
| Learn from it | Yes, in part | Two lessons carry over: (1) bending stiffness changes catenary H by 0.9 % for flexible pipe (S3), and (2) the hold-and-average start and the segment-convergence guard are needed (section 2). A native lumped-mass solver in the repository would duplicate MoorDyn and is not recommended. |
| Skip | No | Without it, mooring fatigue rests on quasi-static ranges, which are 4.7–6.3 times low in surge and heave on the published case (sway excluded). |

Table 5. Adopt, learn or skip.

**Limits and open work.**

- Run time is 4–11 s per case against about 1 ms for the repository catenary. Static jobs should stay on the repository solver or MoorPy (`docs/oss-landscape/hydro-mooring.md`, section 4).
- Only single lines with a prescribed fairlead motion are covered. Wave kinematics on the line (Low and Langley cases 4–6), coupled bodies, seabed friction and multi-segment lines are not exercised.
- The adapter has no bending-stiffness input. Flexible pipe and jumper lines need one (S3).
- Wiring the tension history into the rainflow and T-N route of `mooring_fatigue` is not done. It is part of the first step in `hydro-mooring.md` section 5, Table 6, so #5778 stays open.
