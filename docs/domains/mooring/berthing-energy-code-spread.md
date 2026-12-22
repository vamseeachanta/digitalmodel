# Berthing energy: how far the codes lie apart

**For one 50,000 t bulk carrier at an open berth, the fender rated energy needed runs from 516.6 kNm (BS 6349-4:2014) to 1,150.4 kNm (EAU 2012), a spread of 2.23.** PIANC WG33 (2002) needs 601.7 kNm. A fender rated at 700 kNm passes under PIANC 2002 and BS 6349-4 and fails under PIANC WG211 (2024), EAU 2012, ROM 2.0-11 (2012) and UFC 4-152-01. Most of the spread is the design berthing velocity each code reads for the same approach. UFC adds a larger added mass.

`code_sensitivity("berthing_energy", inputs, code)` runs one ship and berth through each method of `digitalmodel.hydrodynamics.fender_design.energy_by_method`. It does not say which code to use. The example `examples/code_sensitivity/berthing_energy_spread.py` writes the [calculation report](berthing-energy-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Bulk carrier: displacement 50,000 t, 40,000 DWT, LBP 175 m, beam 30 m, draught 11 m. Water depth 13.2 m (keel clearance 0.2 D). Open (piled) berth. First contact at the quarter point, 43.75 m from the bow, berthing angle 0. Brolsma curve b (difficult berthing, sheltered). Condition moderate, tug assisted, 100 berthings a year, consequence class B. Fender rated energy 700 kNm. `tests/code_sensitivity/test_berthing_energy_codes.py` works PIANC 2002, BS 6349-4 and the WG211 factors by hand and checks every other value against its coefficients.

| Method | v (m/s) | Cm | Ce | Cc × other | Factor | Divisor | Normal (kNm) | Needed (kNm) | 700 kNm fender |
|---|---|---|---|---|---|---|---|---|---|
| PIANC WG33 (2002) | 0.119 | 1.725 | 0.563 | 1.000 | 1.75 | 1.0 | 343.8 | **601.7** | PASS |
| PIANC WG211 (2024) | 0.150 | 1.725 | 0.563 | 1.000 | 1.819 | 1.1 | 546.3 | **1,092.9** | FAIL |
| BS 6349-4:2014 | 0.110 | 1.733 | 0.563 | 1.000 | 1.75 | 1.0 | 295.2 | **516.6** | PASS |
| EAU 2012 | 0.165 | 1.725 | 0.563 | 1.000 | 1.75 | 1.0 | 657.4 | **1,150.4** | FAIL |
| ROM 2.0-11 (2012) | 0.150 | 1.725 | 0.563 | 0.950 | 1.5 | 1.0 | 518.9 | **778.4** | FAIL |
| UFC 4-152-01 (2017 C1) | 0.107 | 3.323 | 0.539 | 0.950 | 1.5 | 1.0 | 489.1 | **733.7** | FAIL |
| Ueda Cm, PIANC 2002 v and factor | 0.119 | 1.682 | 0.563 | 1.000 | 1.75 | 1.0 | 335.2 | 586.6 (shown only) | — |
| IS 4651-3:1974 (withdrawn) | 0.200 | 1.733 | 0.500 | 1.000 | 1.0 | 1.0 | 780.0 | 780.0 (shown only) | — |

Table 1. The same ship and berth through each method. "Needed" is the design energy times the divisor: the rated energy a catalogue fender must have. "Cc × other" is the berth configuration factor times any further coefficient (Cg = 0.95 in ROM and UFC). Cs = 1.0 in every method except IS 4651 (0.9).

## Where the spread comes from

- **Velocity.** PIANC 2002 reads Brolsma curve b at 40,000 DWT (0.119 m/s). BS 6349-4 reads the same curve at 50,000 t displacement (0.110 m/s). WG211, ROM and EAU take their own velocity for a moderate approach (0.150 to 0.165 m/s). Energy goes with v², so these steps alone account for up to a factor of 2.2. Each method's own velocity is used, so `navigation` and `condition` should describe the same approach.
- **Added mass.** UFC 4-152-01 gives Cm = 3.32 at this keel clearance, against 1.73 in the others. Its smaller velocity and Cg = 0.95 offset most of this.
- **Abnormal, accidental or partial factor.** The factor is 1.75 under PIANC 2002 Table 4.2.5 for the smallest bulk carriers, 1.5 under ROM and UFC, and 1.819 under WG211 (γ_Eref 1.82 × γ_n 0.999). BS 6349-4's own table is not held, so the PIANC factor is used for it.
- **Fender side.** WG211 divides the fender's energy by γ_m = 1.10, so its needed rated energy is 1.1 times its design energy. Its velocity, temperature, angle and tolerance factors on the catalogue fender are not applied here. The rated energy compared should be the fender's converted design performance.

## Not compared

- **Ueda Cm** is shown but kept out of the spread. It is PIANC 2002 with another added-mass formula, a variant of one method rather than a separate code.
- **IS 4651-3:1974** is shown but kept out of the spread, because it is withdrawn.
- **WG211 values** come from the 2024 background papers (R24A and R24B). The final guideline tables are not read, and the result rows carry that flag.
- **Wiki citations** of the coefficients are not checked in this comparison (`citations="off"`). `fender_design` checks them when it runs on its own.

No FEA capacity is registered for this module; the report says so on page 1.
