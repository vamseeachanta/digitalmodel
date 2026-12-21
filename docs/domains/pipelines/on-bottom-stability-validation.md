# On-bottom stability: hand-calculated chain, sensitivity and limit states

The empty pipe fails the lateral check by 144.73 N/m. Flooding gives a
529.09 N/m surplus. The absolute, simplified and E305 calculations give
these margins for the matched synthetic loads below (#3302).
Reproduce all three with
`python -m pytest tests/subsea/on_bottom_stability/test_sensitivity_limit_states_3302.py`.

Comparator class: `closed-form`. Each expected value is arithmetic written in
the test file from the equations the module states it implements. No expected
value is module output, and no value is a DNV-RP-F109 table entry.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| Initial | 2026-12-21 | Added the hand-calculated chain, sensitivity, limit-state and negative-control checks for #3302. |
| Update | 2026-12-21 | Extended the hand calculation to the simplified peak check and E305 phase search. |

Revision history of this page.

## Scope and limits

- The chain covered is submerged weight (clauses 1.5 and 2.3), extreme-cycle
  peak loads (clause 3.6.4, Eqs. (3.40)-(3.41)) and no-slip acceptance
  (clause 3.6.2, Eqs. (3.38)-(3.39)), as cited in the module docstrings.
- The peak coefficients `C_H = 1.5` and `C_Z = 0.9`, the friction coefficient
  `mu = 0.6` and the factor `gamma_SC = 1.0` are synthetic inputs chosen for
  arithmetic. They are not Table 3-9 or Table 3-10 values and not a clause
  3.6.3 factor selection.
- Agreement with an external published worked example is not established; a
  public F109 example with stated inputs and answer has not been located.
- Coefficient selection, the generalised and dynamic methods (clause 3.5) and
  site-specific qualification remain open.

## Inputs

| Quantity | Value | Unit |
| --- | --- | --- |
| Steel outer diameter | 0.3239 | m |
| Steel wall thickness | 15.900 | mm |
| Concrete coat thickness | 50.000 | mm |
| Steel density | 7850 | kg/m3 |
| Coat density | 3040 | kg/m3 |
| Contents density (empty, installation) | 0 | kg/m3 |
| Seawater density | 1025 | kg/m3 |
| Extreme oscillation velocity `U` | 1.2 | m/s |
| Associated period `T` | 10.0 | s |
| Transverse current `V` | 0.3 | m/s |

Inputs of the hand case. All values are synthetic.

## Method and answer

| Step | Arithmetic | Result |
| --- | --- | --- |
| Coated diameter `Dc` | 0.3239 + 2(0.050) | 0.4239 m |
| Steel, coat, buoyancy mass | 0.015385(7850); 0.058732(3040); 0.141129(1025) | 120.772; 178.546; 144.657 kg/m |
| Submerged weight `Ws`, empty | (120.772 + 178.546 - 144.657)(9.81) | 1517.22 N/m |
| Submerged weight, flooded | adds 0.067012(1025)(9.81) | 2191.04 N/m |
| Dynamic pressure `q` | 0.5(1025)(0.4239)(1.5)^2 | 488.810 N/m |
| Peak horizontal `F_H` | 1.5 q | 733.215 N/m |
| Peak lift `F_Z` | 0.9 q | 439.929 N/m |
| `KC`, `M` | 1.2(10)/0.4239; 0.3/1.2 | 28.3086; 0.25 |
| Lateral utilisation, empty | (733.215 + 0.6(439.929)) / (0.6(1517.22)) | 1.09539 |
| Uplift utilisation, empty | 439.929 / 1517.22 | 0.28996 |
| Required weight | (733.215 + 0.6(439.929)) / 0.6 | 1661.95 N/m |
| Lateral utilisation, flooded | same demand / (0.6(2191.04)) | 0.75852 |

Hand calculation reproduced by the module to a relative tolerance of 1e-5.

Against the acceptance criterion utilisation <= 1.0 of Eqs. (3.38)-(3.39), the
empty pipe fails (1.09539) and the flooded pipe passes (0.75852) for these
synthetic inputs. The 144.73 N/m shortfall equals the required weight less the
empty weight.

## Simplified peak check and E305 phase search

The same pipe has no corrosion, absorption, field joints, growth or added
mass in this example. The simplified check takes the peak forces in kN/m
and returns required weight in N/m. The E305 calculation instead searches
one wave cycle for the greatest simultaneous demand.

The independent check uses the Morison equations in
[`simplified.hydrodynamic_loads`](../../../src/digitalmodel/subsea/on_bottom_stability/simplified.py)
and the force balance in
[`e305_simplified.evaluate_case`](../../../src/digitalmodel/subsea/on_bottom_stability/e305_simplified.py).
Choose synthetic drag, lift and inertia coefficients of 1.5, 0.9 and 0.
Use the extreme wave case, unit wave velocity multiplier, unit weight
multiplier and unit target factor. Count the current once. The recorded
`gamma_st` is 1 and does not scale demand.

With zero inertia, drag magnitude and lift both peak where
`|0.3 + 1.2 cos(phase)|` reaches 1.5 m/s at zero phase. This gives
`q = 488.8096875 N/m` and required weight
`q (1.5 / 0.6 + 0.9) = 1661.9529375 N/m`. The simplified and E305 checks
each give 1.09539 empty and 0.75852 flooded against a limit of 1.
With exactly the required weight, raising the target factor from 1 to
1.00004 raises utilisation from 1 to 1.00004 and changes both verdicts
from pass to fail.

The matched peaks depend on the chosen coefficients. Equivalence to a
specific E305 edition and site qualification are not established. The
example has no independent coefficient selection or site measurements.

## Sensitivity checks

| Parameter | Closed-form dependence | Check |
| --- | --- | --- |
| `U + V` | utilisation proportional to `(U + V)^2` | scaling by 0.5, 1.5 and 2.0 gives `k^2` to 1e-12 |
| `gamma_SC`, load reduction | linear | factor 1.5 and reduction 0.7 scale utilisation exactly |
| `mu` | `gamma (C_H/mu + C_Z) q / Ws` | five values from 0.2 to 1.0 match; utilisation falls with `mu` |
| Steel wall | weight added inside a fixed `Dc` | utilisation scales by `Ws_old / Ws_new` |
| Coat thickness | slope `eta (2/Dc - pi Dc (rho_c - rho_w) g / Ws)` | finite difference matches to 1e-4 |

Sensitivity checks in the test file.

Thickening the coat raises the load through `Dc` and the weight through the
annulus. Setting the two logarithmic derivatives equal gives a critical coat
density `rho_c* = rho_w + Ws / (2 g A_c)`, where `A_c` is the displaced area.
For the hand case `rho_c* = 1025 + 1517.22 / (2(9.81)(0.141129)) = 1572.94`
kg/m3. A thicker coat lowers utilisation only above that density. This
derivation is made here, not quoted from the standard.

## Limit states and negative controls

- The required weight returned by `absolute_stability_margin` gives
  utilisation 1.0 to 1e-12 and is accepted; a weight 1e-6 lower is rejected.
- Bisection on coat thickness finds the root of utilisation = 1; at the root
  `mu Ws = F_H + mu F_Z` holds to 1e-9.
- With zero passive resistance, lateral utilisation exceeds uplift
  utilisation by exactly `gamma F_H / (mu Ws)`, so uplift cannot govern unless
  passive resistance is credited.
- Negative controls: the empty phase fails where the flooded phase passes,
  and an extra millimetre of a 1300 kg/m3 coat (below `rho_c*`) raises
  utilisation while the same millimetre of 3040 kg/m3 coat lowers it.
- Three deliberate defects in `dnv_rp_f109.py` (velocity exponent 2.02, lift
  not multiplied by friction in the lateral demand, buoyancy on the steel
  diameter instead of the coated diameter) each fail between 7 and 14 of the
  23 tests.
