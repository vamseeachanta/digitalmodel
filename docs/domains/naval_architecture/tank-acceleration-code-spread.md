# Vertical acceleration at a tank point: ABS 5C-1-3/5.7 against IACS CSR

At the worked point of a generic 320 m tanker, the CSR rule gives a design downward
acceleration 4.3 % above ABS in head seas (12.485 against 11.970 m/s2) and 12.9 %
above ABS in oblique seas (12.748 against 11.291 m/s2). The largest single
difference is the constant of the acceleration parameter a_0: 1.58 in CSR against
1.3 in ABS (strength), a ratio of 1.215 on the leading factor. No existing
engineering number was changed.

`code_sensitivity("tank_vertical_acceleration", inputs, code)` runs one point
through both codes. DNV-RU-SHIP Pt 3 Ch 4 Sec 3 is not established: the current
rule text needs a sign-in that the repository does not hold.

## Quantity

Both rows give the downward acceleration felt at the point, gravity included, for
the most onerous load case of one wave-direction group:

| Code | Expression | Gravity term |
|---|---|---|
| ABS SVR (2014) 5C-1-3/5.7.2(a) | g cos(phi_e) cos(theta_e) + 0.71 C_dp w_v a_v | g cos(phi_e) cos(theta_e), g = 9.8 m/s2 |
| IACS CSR Pt 1 Ch 4 Sec 3 [3.2.4] | g + a_Z, with a_Z = C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L) | g = 9.81 m/s2; the angle terms are in a_X and a_Y |

Table 1: the compared expressions.

CSR a_Z acts in the sense of gravity: 5A-4-6/1.3.1 (p. 259) takes the dynamic tank
pressure as rho_L a_Z (z_0 - z) beside the static rho_L g (z_top - z). ABS a_v is
positive downward. Neither code applies a cos(roll) factor to the pitch term.

## Matched load cases

| Group | ABS 5C-1-3/Table 1A (p. 39) | CSR 5A-4-2 (pp. 190-198) |
|---|---|---|
| `head` | LC1 to LC4, mu = 0 | HSM-1, HSM-2 (Table 4), HSA-1, HSA-2 (Table 4) |
| `oblique` | LC7, LC8, mu = 60 deg, both weather sides (waves from port as the mirror image) | OST-1P to OST-2S, OSA-1P to OSA-2S (Table 6), both weather sides |

Table 2: the load cases enveloped for each group.

Table 1A is written for waves from starboard. The ABS row takes waves from port as its
mirror image, the same case at the mirrored point, so a port tank point is enveloped
over both weather sides, as the CSR P and S cases are (#7108). Before this, a point
20 m to port gave 10.435 m/s2 against 11.291 m/s2 at the mirror starboard point.

CSR FSM (following sea), BSR and BSP (beam sea) have no matched group. ABS Table 1A
has no following-sea case.

## Coordinate mapping

| Item | ABS SVR 2014 5C-1-3/5.7.1(c) | CSR 5A-1-4/3.6.1 (p. 46), 5A-4-1/1.2.2 (pp. 186-187) | Shared input |
|---|---|---|---|
| Longitudinal | x forward of the aft perpendicular | x forward of the aft end of L | `x_m` |
| Transverse | z from the centreline, positive to starboard | y from the centreline, positive to port | `offset_starboard_m`; CSR y = -`offset_starboard_m` |
| Vertical | y from the waterline, positive up; not used by a_v | z from the baseline, positive up; not used by a_Z | none: the height does not enter either result |
| Pitch | positive bow up | positive bow down | each code's own case signs |
| Roll | positive starboard down | positive starboard down | each code's own case signs |

Table 3: axes and signs.

## CSR coefficients

ABS Marine Vessel Rules, July 2024, Part 5A (IACS CSR Part 1 reprint); printed pages.

| Coefficient | Value or formula | Clause | Page |
|---|---|---|---|
| g | 9.81 m/s2 | 5A-1-4, symbols | 37 |
| f_T | T_LC / T_SC, not less than 0.5 | 5A-4-3, symbols | 205 |
| a_0 | (1.58 - 0.47 C_B)(2.4/sqrt(L) + 34/L - 600/L^2) | 5A-4-3, symbols | 205 |
| f_ps | 1.0 extreme sea; 0.8 ballast water exchange and flooded; 0.4 harbour | 5A-4-3, symbols | 205-206 |
| T_theta | 2.3 pi k_r / sqrt(g GM) | 5A-4-3/2.1.1 | 206 |
| theta | 9000 (1.25 - 0.025 T_theta) f_p f_BK / ((B + 75) pi); f_BK = 1.0 with bilge keels, 1.2 without | 5A-4-3/2.1.1 | 206 |
| k_r, GM | 0.35 B and 0.12 B full load; 0.40 B and 0.24 B at 0.6 T_SC or less; 0.45 B and 0.33 B ballast; linear between 0.6 and 0.9 T_SC | 5A-4-3/Table 1 | 207 |
| T_phi | sqrt(2 pi lambda_phi / g), lambda_phi = 0.6 (1 + f_T) L | 5A-4-3/2.1.2 | 208 |
| phi | 1350 f_p L^-0.94 (1 + (2.57/sqrt(gL))^1.2) | 5A-4-3/2.1.2 | 208 |
| a_heave | f_p a_0 g | 5A-4-3/2.2.3 | 208-209 |
| a_roll | f_p theta (pi/180)(2 pi/T_theta)^2, theta with f_p = 1 | 5A-4-3/2.2.4 | 209 |
| a_pitch | f_p (3.1/sqrt(gL) + 1) phi (pi/180)(2 pi/T_phi)^2, phi with f_p = 1 | 5A-4-3/2.2.5 | 209 |
| a_Z | C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L) | 5A-4-3/3.2.4 | 210 |
| C_ZH, C_ZR, C_ZP | HSM, HSA, FSM | 5A-4-2/Table 4 | 195 |
| C_ZH, C_ZR, C_ZP | BSR, BSP | 5A-4-2/Table 5 | 195-196 |
| C_ZH, C_ZR, C_ZP | OST, OSA | 5A-4-2/Table 6 | 197-198 |

Table 4: CSR coefficients with clause and page.

In the reprint the second block of rows of Table 5 (p. 196) and of Table 6
(pp. 197-198) repeats the header of the first block. 5A-4-2/2.2.1 states that
Table 5 holds BSR and BSP and Table 6 holds OST and OSA, and 1.1.1 lists BSP after
BSR and OSA after OST, so the second blocks are taken as BSP and OSA. The OSA rows
govern the oblique group at the worked point.

## Worked case

Generic 320 m tanker of #5693, full load: L = 320 m, B = 58 m, C_B = 0.82,
T_SC = T_LC = 21 m, V_d = 15.5 kn, bilge keels. Point x = 272 m (x/L = 0.85),
20 m to starboard (CSR y = -20 m). The #5693 point is also 9 m above the
waterline; that height changes neither result.

| Step | ABS | CSR |
|---|---|---|
| a_0 | 0.21452 | 0.280199 |
| Pitch angle, deg | 6.2457 | 6.1111 |
| Pitch period, s | 14.524 | 15.6827 |
| Roll angle, deg | 21.450 | 17.3656 |
| Roll period, s | 15.389 | 17.7515 |
| Head: governing case | LC1 | HSA-1 |
| Head: gravity + dynamic, m/s2 | 9.7964 + 2.1732 = 11.9696 | 9.81 + 2.67474 = 12.48474 |
| Oblique: governing case | LC7 | OSA-2P |
| Oblique: gravity + dynamic, m/s2 | 9.7662 + 1.5245 = 11.2907 | 9.81 + 2.93834 = 12.74834 |

Table 5: worked case. The hand working is in
`tests/naval_architecture/test_abs_tank_accelerations.py` and
`tests/naval_architecture/test_csr_tank_accelerations.py`; the comparison is
pinned in `tests/code_sensitivity/test_tank_acceleration_codes.py`.

These are rule design values for the strength assessment (CSR f_ps = 1.0, ABS
strength formulation, C_dp = 1.0), not seakeeping predictions. The CSR heading
correction f_beta of the tank pressure is not applied. The comparison does not say
which code to use.
