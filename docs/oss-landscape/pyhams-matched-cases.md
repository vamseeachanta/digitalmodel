# pyHAMS matched cases: hemisphere and truncated cylinder (#5779, pilot P15)

## Answer

**Recommendation: adopt pyHAMS as an optional cross-check adapter, and learn
from it for the Capytaine wrapper.** On the floating hemisphere, pyHAMS 1.3.1
converges towards the four closed-form limit added masses. At 1024 panels
three of the four are within 0.20 % at displayed precision; the fourth, surge
at infinite frequency, is +0.71 %. Assuming second-order convergence, the
extrapolated errors are within 0.05 % for the first three and about +0.21 %
for surge at infinite frequency. Second order is an assumption: halving the
panel spacing on that limit gives an observed order of about 1.6. Its heave
and surge damping satisfy the Haskind relation within 0.11 % and 0.25 %.
Capytaine 3.1.0 with its default indirect (source) formulation is 1.5 % to
3.6 % from the same limits on the same 1024 panels. It reaches the pyHAMS
accuracy only when run with `method="direct"`, which
`hydrodynamics.capytaine.solver` refuses today. Most of the earlier 2.2 % to
6.0 % pyHAMS/Capytaine radiation gap on the case 2.1 cylinder
(`hydro-mooring.md`, Table 2b) comes from Capytaine's indirect formulation.
With `method="direct"`, Capytaine and pyHAMS agree within 0.9 % on that
cylinder for A33, B33 and surge A11 at 0.5, 1 and 2 rad/s. That agreement is
not accuracy: both direct solvers are still 1.45 % to 2.64 % below the
eigenfunction B33 at 384 panels.

Not established: hemisphere added mass and damping at finite frequency against
Hulme (1982). The paper's tables were not accessible to this pilot, so no value
is quoted from it. The finite-frequency hemisphere checks are the Haskind
consistency check and the agreement between solvers. Surge of the truncated
cylinder has no closed form here; only Haskind consistency is checked.

## Cases and references

Script: `scripts/oss_pilots/pyhams_matched_cases.py`. Tests:
`tests/scripts/test_oss_pilot_pyhams_matched.py`; the solver tests skip when
pyhams or capytaine is absent. All runs use the same panels for every solver,
rho = 1000 kg/m3, g = 9.81 m/s2, heading 0, and x86_64 with 4 threads, run on
23 December 2026. The versions are pyHAMS 1.3.1 and Capytaine 3.1.0, in an
environment with NumPy 2.

1. **Hemisphere limits.** Radius 1 m, centre at still water level, infinite
   depth. Reflecting the wetted half in z = 0 turns the omega -> 0 (rigid lid)
   and omega -> infinity (phi = 0) problems into a full sphere. Its normal
   velocity is the even or odd extension of the hemisphere's. A Legendre
   series of that velocity gives the added mass (derivation in the script
   docstring). Heave at infinity and surge at zero are a single dipole term,
   0.5 rho V exactly. Two terms of the heave-at-zero series give
   0.75 + 0.078125 = 0.828; the sum converges to 0.830951. Surge at infinity
   converges as n^-2 and extrapolates to 0.273240. Here V = 2/3 pi a^3 and
   rho V = 2094.4 kg.
2. **Haskind relation.** For an axisymmetric body in deep water,
   B33 = omega^3 |X3|^2 / (2 rho g^3) and B11 = omega^3 |X1|^2 / (4 rho g^3)
   per metre of wave amplitude, with the finite-depth group velocity at 10 m.
   This checks one solver's radiation against its own diffraction. It is not
   an independent reference.
3. **Truncated cylinder heave.** Radius 1 m, draft 0.5 m, 10 m depth: the
   case 2.1 geometry in a 10 m depth variant (case 2.1 itself is infinite depth).
   Comparator: the eigenfunction solution
   `hydrodynamics/diffraction/analytical_cylinder.py`.

## Results

| Limit | Reference, kg (/ rho V) | pyHAMS 256 / 1024 panels | Capytaine-direct 256 / 1024 | Capytaine default (indirect) 256 / 1024 |
|---|---:|---:|---:|---:|
| A33, omega -> 0 | 1740.3 (0.830951) | -0.79 % / -0.20 % | -0.79 % / -0.14 % | +2.39 % / +1.46 % |
| A33, omega -> inf | 1047.2 (0.5) | -0.85 % / -0.20 % | -0.98 % / -0.19 % | +3.44 % / +2.09 % |
| A11, omega -> 0 | 1047.2 (0.5) | -0.24 % / -0.03 % | -0.43 % / -0.05 % | +4.89 % / +2.69 % |
| A11, omega -> inf | 572.3 (0.273240) | +2.20 % / +0.71 % | +2.17 % / +0.69 % | +7.13 % / +3.55 % |

Table 1. Floating hemisphere, limit added mass against the closed-form series.
pyHAMS and Capytaine-direct converge towards the series. Extrapolating the 256 and
1024 panel errors, e_1024 + (e_1024 - e_256) / 3, assumes second-order
convergence (1024 panels halve the 256-panel spacing). In table order it gives
-0.003 %, +0.017 %, +0.040 % and +0.213 % for pyHAMS, and +0.077 %, +0.073 %,
+0.077 % and +0.197 % for Capytaine-direct. For surge at infinite frequency
the observed order is log2(2.20 / 0.71) = 1.63 for pyHAMS and
log2(2.17 / 0.69) = 1.65 for Capytaine-direct, below the assumed 2, so the
+0.21 % is an estimate, not a bound. The indirect formulation is 1.5 % to
3.6 % high at 1024 panels and does not follow that rate. At 64 panels
pyHAMS gives -3.17 %, -3.68 %, -1.42 % and +6.13 % in table order, a range of
-3.7 % to +6.1 % (`pyhams_matched_cases.py --meshes 16`).

| omega, rad/s | ka | A33 pyHAMS, kg | Capytaine-direct | Capytaine indirect | B33 pyHAMS, N s/m | Capytaine-direct | Capytaine indirect | A11 pyHAMS, kg | Capytaine-direct | Capytaine indirect | Haskind B33 / B11, pyHAMS |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.99 | 0.10 | 1803.3 | +0.07 % | +1.60 % | 375.2 | +0.11 % | +1.44 % | 1093.4 | -0.02 % | +2.73 % | +0.06 % / -0.19 % |
| 1.40 | 0.20 | 1659.8 | +0.07 % | +1.55 % | 816.3 | +0.10 % | +1.24 % | 1154.4 | -0.03 % | +2.73 % | +0.06 % / -0.19 % |
| 1.98 | 0.40 | 1349.7 | +0.07 % | +1.56 % | 1410.5 | +0.13 % | +0.92 % | 1292.1 | -0.03 % | +2.73 % | +0.07 % / -0.21 % |
| 2.80 | 0.80 | 983.5 | +0.02 % | +1.76 % | 1697.3 | +0.24 % | +0.39 % | 1344.3 | -0.04 % | +2.39 % | +0.11 % / -0.25 % |

Table 2. Floating hemisphere at finite frequency, 1024 panels. The Capytaine
columns give the difference from pyHAMS. The Haskind errors are
`B / B_Haskind - 1`. For the same panels they are +0.08 % to +0.12 % / +0.15 % to +0.21 % for
Capytaine-direct and +1.6 % / +2.0 % for Capytaine indirect. pyHAMS took 9.1 s,
Capytaine-direct 1.9 s and Capytaine indirect 1.2 s, including the limits.
The pyHAMS and Capytaine-direct differences are for A33, B33 and A11 only; the
B11 column is each solver's Haskind residual and does not compare B11 between
solvers.

| omega, rad/s | A33 analytical, kg | pyHAMS | Capytaine-direct | Capytaine indirect | B33 analytical, N s/m | pyHAMS | Capytaine-direct | Capytaine indirect | Haskind B11, pyHAMS / direct / indirect |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.5 | 2412.0 | +1.01 % | +0.50 % | -2.55 % | 137.4 | -1.52 % | -1.45 % | -5.04 % | -0.69 % / +0.65 % / +5.15 % |
| 1.0 | 2352.5 | +1.03 % | +0.47 % | -2.56 % | 383.6 | -1.71 % | -1.58 % | -5.03 % | -0.67 % / +0.65 % / +5.06 % |
| 2.0 | 1959.4 | +1.64 % | +0.88 % | -2.16 % | 1366.3 | -2.64 % | -2.25 % | -5.53 % | -0.58 % / +0.56 % / +4.62 % |

Table 3. Truncated cylinder, 10 m depth, 384 panels (32, 6, 6), against the
eigenfunction heave solution. For surge added mass at 0.5, 1 and 2 rad/s,
pyHAMS gives 674.5549, 700.7974 and 853.7899 kg against 670.0203, 696.0146 and
846.5717 kg for Capytaine-direct. The difference
100 × (pyHAMS / Capytaine-direct - 1) gives +0.68 %, +0.69 % and +0.85 %.
From the printed percentages, pyHAMS differs
from Capytaine-direct by +0.507 %, +0.557 % and +0.753 % in A33 and -0.071 %,
-0.132 % and -0.399 % in B33, for example
100 × (0.9736 / 0.9775 - 1) = -0.399 % for B33 at 2 rad/s. The Haskind B11
column is each solver's own residual, so it does not show that the two
solvers agree on B11. pyHAMS took 10.6 s, Capytaine-direct 0.5 s.
The pyHAMS values repeat Table 2a of `hydro-mooring.md` to the printed digit
on another machine. The analytical module uses its default g = 9.80665 m/s2,
against 9.81 m/s2 for the solvers.

## Recommendation and reasons

- **Adopt as an optional adapter** (`pip install pyhams`, tests skip when it is
  absent; never a required dependency). It solves the same panels with a
  direct formulation, converges towards the closed-form limits (the
  extrapolation in Table 1 assumes second order; two meshes do not establish
  the order, and the observed 256 to 1024 panel orders are 1.63 to 3.00), and
  writes WAMIT-format files that existing readers parse. The cost is speed:
  roughly 5 to 21 times slower than Capytaine on these cases (9.1 / 1.9 = 4.8,
  9.1 / 1.2 = 7.6, 10.6 / 0.5 = 21 from the printed seconds), slowest in
  finite depth. The `-waterDepth` sign trap stays (section 3a of `hydro-mooring.md`).
- **Learn from it:** the Capytaine wrapper is recommended to admit
  `method="direct"`, or to state the convergence penalty of the indirect
  default. On these bodies the default is 1.5 % to 3.6 % from the limits at
  1024 panels. Against the cylinder eigenfunction solution at 384 panels it
  is 2.16 % to 2.56 % low in A33 and 5.03 % to 5.53 % low in B33, against
  +0.47 % to +0.88 % and -1.45 % to -2.25 % for Capytaine-direct and
  +1.01 % to +1.64 % and -1.52 % to -2.64 % for pyHAMS. The indirect error is
  larger than the gap between the two codes once both use the direct method,
  but the direct solvers still miss the reference B33 by more than 2 % at
  2 rad/s.
- Two solvers on one mesh remain a representation check
  (`.claude/rules/geometry-validation.md`). The independent evidence here is
  the closed-form series and the eigenfunction solution, not the pyHAMS and
  Capytaine agreement.

## Left open

- Hulme (1982) finite-frequency hemisphere values: not established; the
  paper's tables were not accessible to this pilot.
- Excitation against an independent reference: only Haskind consistency.
- Irregular frequencies, QTFs and multiple bodies: not exercised.
