# Semisubmersible heave estimate against the OC4 diffraction result (PRO-136)

This note answers item 3 of #5465. `naval_architecture.semisub_heave` is compared with the OrcaWave L02 OC4 semi-sub result in `tests/fixtures/solver/L02_OC4_semi_sub.xlsx`, at heading 0 deg and 200 m water depth. The test is `tests/naval_architecture/test_semisub_heave.py::test_oc4_against_the_orcawave_diffraction_result`.

The inputs are taken from the L02 OrcaFlex model in `docs/domains/orcaflex/examples/yml/L02/`:
- three upper columns, D = 12 m, from -14 m;
- three base columns, D = 24 m, from -20 to -14 m;
- one main column, D = 6.5 m, from -20 m;
- mass 14,072.718 t.

The braces are left out. Two values are taken from the diffraction result itself:
- added mass: the heave A33 at 30 s, 14,772 t;
- damping: the heave B33 interpolated at the natural period, 9.50 kN s/m (radiation damping only).

| Quantity | Estimate | Diffraction | Difference |
|---|---|---|---|
| Heave stiffness | 3,744 kN/m (rho g A_w) | 3,717 kN/m (model) | +0.7 % (braces left out) |
| Natural period | 17.44 s | not tabulated; RAO peak between 17 and 19 s | — |
| Cancellation period | 15.27 s | heave damping least (0.42 kN s/m) at 15 s | 0.27 s above damping minimum |
| RAO at 15.27 s | 0.023 m/m | 0.348 m/m | −93.5 % |
| RAO at 13 s | 0.265 m/m | 0.286 m/m | −7.5 % |
| RAO at 14 s | 0.205 m/m | 0.277 m/m | −25.9 % |
| RAO at 15 s | 0.051 m/m | 0.296 m/m | −82.8 % |
| RAO at 16 s | 0.377 m/m | 0.487 m/m | −22.6 % |
| RAO at 17 s | 2.904 m/m | 0.968 m/m | +199.8 % |
| RAO at resonance (17.44 s) | 203.0 m/m | 1.162 m/m | the estimate has no viscous damping |

Table 1. Heave estimate against the OrcaWave L02 OC4 result.

The [independent calculation](platform-engines-independent-check-2026-12.md) uses vertical water acceleration for the finite-depth inertia term. Between 13 and 17 s the difference exceeds 20 %, so the function refuses the RAO and retains the natural and cancellation periods (item 4 of #5465). The damping minimum gives a comparison point. The exact diffraction cancellation period is not established.
