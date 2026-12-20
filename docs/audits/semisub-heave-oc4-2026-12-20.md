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
| Cancellation period | 15.28 s | heave damping least (0.42 kN s/m) at 15 s | consistent |
| RAO at 15.28 s | near zero | 0.350 m/m | the diffraction RAO does not vanish |
| RAO at 13 s | 0.265 m/m | 0.286 m/m | −7.5 % |
| RAO at 14 s | 0.205 m/m | 0.277 m/m | −25.7 % |
| RAO at 15 s | 0.053 m/m | 0.296 m/m | −82 % |
| RAO at 16 s | 0.371 m/m | 0.487 m/m | −24 % |
| RAO at 17 s | 2.869 m/m | 0.968 m/m | +196 % |
| RAO at resonance (17.44 s) | 200.7 m/m | 1.162 m/m | the estimate has no viscous damping |

Table 1. Heave estimate against the OrcaWave L02 OC4 result.

Between 13 and 17 s the difference exceeds 20 %, so the function refuses the RAO and reports only the natural and cancellation periods (item 4 of #5465). The periods agree with the diffraction result. The amplitudes near cancellation and resonance are outside what a strip estimate establishes.
