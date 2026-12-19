# Wind-assisted propulsion (`digitalmodel.wind_propulsion`)

Concept-design screening of sail thrust, side force, heel, speed and route saving for square rigs, wing sails and rotor sails. Issue #5012, part of the wind programme (#4974, #5003).

## Placement

The package sits beside `digitalmodel.wind`, the wind-load package proposed in PR #4976, which is not merged at the time of writing. It is to move to `digitalmodel.wind.propulsion` once #4976 is on main; the move changes import paths only.

## Method

| Step | Equation | Basis |
|---|---|---|
| True wind at rig height | `v_z = v_10 (z/10)^(1/9)`, z held at 300 m above 300 m | MEPC.1/Circ.896 para 2.4.3.1.3 (confirmed) |
| Apparent wind | `u = V + U cos TWA`, `v = U sin TWA`, `AWS = hypot(u, v)`, `AWA = atan2(v, u)` | velocity triangle; Circ.896 para 2.4.3.1.4 |
| Lift, drag | `L = q A CL`, `D = q A CD`, `q = 0.5 rho AWS^2` | coefficients are caller inputs with a source |
| Thrust, side force | `X = L sin AWA - D cos AWA`, `Y = L cos AWA + D sin AWA` | `X/(q A)` is CFx of Circ.896 para 2.4.2.3 |
| Heeling moment | `M = Y z_lever`; screening heel `asin(M / (Delta g GM))` | lever and GM are inputs; the stability file governs (Circ.896 para 2.4.4.4) |
| Rotor sail | CL, CD, CP against spin ratio `SR = omega R / AWS`; `A = h d`; `P = CP q AWS A` | polar is a caller input |
| Speed | solve `X(V) + T_prop = R(V)` by bisection | `R(V)` is a caller input with a source |
| Route saving | `dP = min(max(X,0), R) V / eta_D - P_drive`, probability-weighted | Circ.896 para 2.4.3.1.6 item .8 (thrust limited to resistance) |
| Fuel saved | `dP * hours * SFOC` | SFOC is an input |
| f_eff P_eff | `(1/sum_q W)(0.5144 V_ref/eta_D sum_q F W - sum_q P W)`, forces sorted descending, q the first count with cumulative W >= 1/2 | Circ.896 para 2.3.1 (confirmed against the printed formula) |

Air density defaults to 1.225 kg/m3 (Circ.896 para 2.4.3.1.6.2) and eta_D to 0.7 where no verified value exists (para 2.3.1.4). Both are arguments.

The global wind probability matrix W_k (Circ.896 Appendix 2, Table 1: 26 speed bins of 1 m/s by 72 angles of 5 degrees) is shipped as `src/digitalmodel/wind_propulsion/data/imo_circ896_global_wind_matrix.csv`, parsed from the text layer of the IMO PDF. The printed entries are rounded to 4 decimals and sum to 0.996, not 1.

## Source status

| Item | Locator | Status |
|---|---|---|
| f_eff P_eff formula, 1/2 probability rule | MEPC.1/Circ.896 para 2.3.1 | confirmed |
| eta_D = 0.7 default | para 2.3.1.4 | confirmed |
| 10 m reference height; 5 degree, 72-sector wind angle | paras 2.2.1.5, 2.2.1.7 | confirmed |
| bin-centre wind speed | para 2.4.3.1.2 | confirmed |
| power law alpha = 1/9, constant above 300 m | para 2.4.3.1.3 and footnote 5 | confirmed in Circ.896; the ITTC 7.5-04-01-01.1 (2017) clause it cites is to verify |
| rho = 1.225 kg/m3 | para 2.4.3.1.6.2 | confirmed |
| force zero outside operating domain; thrust limited to resistance | paras 2.4.3.1.6 (.6, .8), 2.4.4.2 | confirmed |
| leeway, heel and rudder drag ignored | para 2.1.2 | confirmed |
| centre of the open top speed bin (>= 25 m/s) taken as 25.5 m/s | not stated in Circ.896 | to verify (all printed entries in that row are 0.0000) |
| ITTC guideline on power prediction for wind assisted ships (30th ITTC Specialist Committee) | number and clauses not identified | to verify; no number in the package is taken from it |

Caption: references used by the package and whether each clause was read in the source.

## Limits

- No rig-rig, rig-hull or superstructure interaction; units are summed (Circ.896 para 2.4.1.4 requires a validated interaction method for that).
- No hull windage, leeway, heel or rudder added resistance (as Circ.896 para 2.1.2).
- One reference height per rig; no wind gradient across the rig.
- A polar outside its tabulated range raises an error; it is not extrapolated.
- The heel angle is a linear small-angle estimate; it does not replace the stability file.
- A rotor whose drive power exceeds its propulsive gain in a bin is taken as idle in that bin.

## Published case

Li B., Zhang R., Li Y., Zhang B., Guo C. (2021), "Study of a new type of Flettner rotor in merchant ships", Polish Maritime Research 28(1):28-41, doi:10.2478/pomr-2021-0003 (open access).

| Quantity | Paper | Package |
|---|---|---|
| Rotor | D = 40 m, H = 12.5 m (p. 31) | A = D H = 500 m2 (to verify: the paper names A "cross-sectional area of cylinder") |
| Wind | ship 5 m/s, wind 10 m/s perpendicular (pp. 31, 34) | AWS 11.180 m/s, AWA 63.43 degrees |
| Thrust coefficient | CT max 8.63, level 5, SR 2.5 (p. 36) | input |
| Thrust | 1,649,351 W / 5 m/s = 329,870 N (p. 37) | 330,367 N with rho = 1.225 kg/m3 (to verify: rho is not stated) |

Caption: published rotor case; the package result is 0.15 % above the paper, within the rounding of CT to two decimals.

The paper plots CL and CD (Fig. 8) but does not tabulate them, so the case checks the apparent-wind triangle and `F = CT q A`, not a CL/CD polar. The paper's Fig. 6 and Fig. 13 give different forces for SR 2.0 (CT 3.96 and 8.13); the SR 2.5 point is used.

## Lookup table

`src/digitalmodel/wind_propulsion/data/thrust_per_m2_lookup.csv`: thrust and side force per m2 per unit CL and per unit CD, AWS 2 to 30 m/s by AWA 0 to 180 degrees. A rig-specific table (N/m2 for one rig) follows from `thrust_per_m2_table(rig, ...)` once that rig's polar and source are supplied; no rig table is shipped because no tabulated, cited CL/CD polar was available. Candidate source, to verify: Bordogna, TU Delft PhD thesis, wind-tunnel data on rotor, wing and DynaRig sails.

## Tests

`tests/naval_architecture/test_wind_propulsion.py`: hand calculations written in each test (velocity triangle, forces at 90 and 60 degrees, rotor, heel, speed balance, single-bin route saving and fuel, the Circ.896 formula on a 4-element matrix, the 26 x 72 matrix load), and the published case below.
