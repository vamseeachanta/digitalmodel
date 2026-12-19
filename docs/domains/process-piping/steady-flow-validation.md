# Steady single-phase pipeline flow: independent validation

Answer: the repository's steady single-phase liquid and gas pipe-flow functions agree with independent analytic references within the stated tolerances, with two recorded disagreements (D1, D2) whose causes are documented approximations, and one input-validation defect (D3) that is fixed.
Transient flow, surge, multiphase pressure drop and leak detection are outside this validation and no claim is made about them.

Executable cases: `tests/process_piping/test_steady_flow_validation.py`.
Each reference value is computed in the test file from the published equation, not from the function under test.

## Functions in scope

| Function | Flow | Friction law | Elevation |
|---|---|---|---|
| `common.hydraulics.swamee_jain_friction_factor` | any | 64/Re below Re 2300, Swamee-Jain above | n/a |
| `infrastructure.utils.pipe_friction.swamee_jain_friction_factor` | any | same as above (second copy) | n/a |
| `field_development.onshore_layout.darcy_weisbach_pressure_drop` | liquid | shared Swamee-Jain | rho g dz |
| `process_piping.line_sizing.evaluate_line` | liquid | shared Swamee-Jain | rho g dz |
| `process_piping.line_sizing.evaluate_line` | gas, horizontal | shared Swamee-Jain | rejected |
| `subsea.pipeline.pressure_loss.Pressureloss` | liquid, vertical | Haaland (1983) form, rounded inputs | depth head |
| `subsea.umbilicals.chemical_flow.friction_factor` | liquid | 64/Re, Blasius above Re 4000 | separate function |

Table 1. Steady-flow functions validated here.

Not covered: `production_engineering.vlp_correlations` (multiphase vertical traverse), `marine_ops.ct_hydraulics`, `well.completion.pump_down.friction`, `subsea.capping_stack.containment_flow` and `foam_system.sizing`.
None of them is validated by this set.

## Validation cases

| ID | Case | Reference and source | Criterion | Result |
|---|---|---|---|---|
| V1 | Turbulent friction factor, Re 5e3 to 1e8, eps/D 1e-6 to 1e-2 (30 points, both Swamee-Jain copies) | Colebrook equation solved iteratively; Colebrook, C.F. (1939), J. Inst. Civil Eng. 11(4), 133-156 | relative difference at most 3.0 % | maximum 2.83 % at Re 5e3, eps/D 1e-2; below 1.3 % for Re at least 1e5 |
| V2a | Fully rough limit, Re 1e8, eps/D 1e-3 to 1e-2 | Re to infinity limit of Colebrook, 1/sqrt(f) = -2 log10(eps/3.7D) | 0.1 % | at most 0.033 % |
| V2b | Laminar limit, onshore function | Hagen-Poiseuille, dp = 128 mu L Q / (pi D^4); White, F.M., Fluid Mechanics, ch. 6 | 1e-12 relative | exact to round-off |
| V2c | Smooth pipe, umbilical friction factor, Re 5e3 to 1e5 | Blasius (1913) f = 0.3164 Re^-0.25; Colebrook with eps = 0 | 1e-12 against Blasius; 3 % against Colebrook | exact; maximum 2.45 % at Re 1e4 |
| V3a | Laminar oil, 50 m uphill, `evaluate_line` NPS 4 Sch 40 | Hagen-Poiseuille plus rho g dz with g = 9.80665 m/s2 | 1e-12 relative | exact to round-off |
| V3b | Elevation sign, onshore function, dz = -120, 0, +35 m | rho g dz, positive uphill | 1e-9 Pa absolute | exact |
| V3c | Turbulent liquid, onshore function, 5 km, 0.1524 m bore | Darcy-Weisbach with Colebrook f | 3 % | 0.02 % below |
| V4a | Isothermal gas, 5 MPa inlet, NPS 6, two flows (dp/p1 0.26) | RK4 integration of dp/dx = -(f G^2 RT/2Dp)/(1 - G^2 RT/p^2); Shapiro (1953), isothermal flow with friction | 1e-6 relative on outlet pressure | agreement about 1e-14 |
| V4b | Gas small-drop limit, dp/p1 below 1e-3 | incompressible Darcy-Weisbach at inlet density | 1e-12 relative | exact |
| V5 | `Pressureloss`, 6 in bore, 1000 ft vertical, 10 bbl/min, 10 ppg, 20 cP | Darcy-Weisbach with Colebrook f, unrounded SI conversion | 2 % on friction head | 6.32 m against 6.283 m (+0.6 %) |

Table 2. Independent cases, sources, criteria and results.

The 3 % criteria in V1 and V2c are the acceptance limits chosen for this validation; they are not accuracy statements by Swamee and Jain or Blasius.
The 30-point grid is a sample, not an exhaustive search of the fit range.

## Disagreements

**D1. Gas inlet-density branch (not changed).**
`evaluate_line` uses inlet density whenever the inlet-density drop is at most 10 % of inlet pressure.
At 0.065 m3/s through 20 km of NPS 6, dp/p1 is 0.097 and the branch under-predicts the integrated isothermal drop by 5.1 %.
The docstring records the 10 % switch as project policy, not as an accuracy limit, so the code is unchanged; a lower switch threshold or always solving the isothermal equation needs an owner decision.

**D2. `Pressureloss` intermediate rounding (not changed).**
The retained method rounds the bore to 3 decimals in metres, the area to 4, velocity to 2 and the friction factor to 3.
For the V5 case the friction head is 0.6 % above unrounded Colebrook and 1.2 % above unrounded Haaland.
It also uses 64/Re up to Re 3000, where the other functions switch at 2300.
Existing regression tests depend on the rounded values, so the method is unchanged.

**D3. Non-finite inputs propagated as NaN (fixed).**
`infrastructure.utils.pipe_friction.swamee_jain_friction_factor` returned NaN for a NaN Reynolds number and accepted negative relative roughness.
`darcy_weisbach_pressure_drop` returned NaN or infinite pressure drops for NaN diameter, viscosity or elevation and infinite length, and accepted roughness entered in millimetres (eps/D 0.30).
Both now raise ValueError; the onshore function rejects eps/D above 1e-2, the Swamee-Jain fit range already enforced by `evaluate_line`.

## Unit and boundary checks

- Conversion constants in `Pressureloss` (bbl, ppg) and `line_sizing` (lb/ft3) match the exact definitions of the foot, inch, pound and the 231 in3 gallon (NIST SP 811, Appendix B) to 1e-6 or better.
- Roughness entered in millimetres instead of metres raises in both liquid functions.
- Viscosity entered in centipoise instead of Pa s cannot be detected; the reported regime changes from turbulent to laminar, which is the only visible sign.
- The laminar switch is at Re = 2300 in both Swamee-Jain copies; the friction factor is discontinuous there.
- `evaluate_line` accepts eps/D = 1e-2 and rejects 1.01e-2, rejects Re above 3e8, rejects nonzero elevation for gas, and rejects choked gas flow.

## What this does not establish

- Transient or surge behaviour, leak detection, and multiphase pressure drop are not validated.
- No case compares against measured field or laboratory pressure-drop data; every reference is analytic or a published equation.
- Non-isothermal gas flow, real-gas Z variation along the line and gas elevation terms are outside the implemented model.
- Fitting resistance (K values) is not checked against published loss coefficients.
