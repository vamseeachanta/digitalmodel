# Unstiffened plate in longitudinal compression: how far the DNV methods lie apart

**For a simply supported plate 800 mm wide and 15.000 mm thick, of 355 MPa steel, under 200 MPa longitudinal compression with a material factor of 1.15, the buckling utilisation is 0.922 under DNV-RP-C201 Sec. 6.2 and 1.057 under the DNV Classification Note 30.1 method as recorded in digitalmodel, a spread of 1.146.** The plate passes under C201 and fails under the Classification Note method. One step drives the spread: the reduction of yield to the characteristic resistance (0.703 for C201 against 0.613 for CN 30.1).

`code_sensitivity("plate_longitudinal_buckling", inputs, code)` runs one plate through the functions of `digitalmodel.infrastructure.calculations.plate_buckling`. The Classification Note clauses are those recorded in `plate_buckling_combined` from a legacy engineering workbook; their edition is not stated there and the method is not verified against the Classification Note, so its row is the workbook's method. It does not say which method to use. The example `examples/code_sensitivity/plate_buckling_spread.py` writes the [calculation report](plate-longitudinal-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Plate: breadth 800 mm, thickness 15.000 mm, simply supported, yield 355 MPa, E 210 000 MPa, ν 0.3. Load: 200 MPa uniform longitudinal compression. Material factor 1.15 on both methods. `tests/code_sensitivity/test_plate_buckling_codes.py` works every value below by hand.

| Step | DNV Classification Note 30.1 (as recorded) | DNV-RP-C201 Sec. 6.2 |
|---|---|---|
| Elastic buckling stress | 4 π² E / (12 (1 − ν²)) (t/b)² = 266.906 MPa (3.3.6) | not used |
| Reduced slenderness | √(355/266.906) = 1.1533 (3.3.1) | 0.525 (b/t) √(f_y/E) = 1.1512 |
| Reduction formula | λ > 1: 1 / (√2 λ) = 0.6131 (3.3.4) | λ_p > 0.673: (λ_p − 0.22) / λ_p² = 0.7026 |
| Characteristic resistance | 217.660 MPa | 249.437 MPa |
| Design resistance (÷ 1.15) | 189.270 MPa | 216.902 MPa |
| **Utilisation** | **1.057, FAIL** | **0.922, PASS** |

Table 1. The same plate and stress through each method.

## Where the spread comes from

- **Reduction formula.** The two slenderness values are the same quantity (0.525 is √(3 (1 − ν²)) / π to three figures). C201 applies the Winter curve, (λ_p − 0.22) / λ_p²; the recorded Classification Note method applies 1/(√2 λ) above λ = 1 and 1/√(1 + λ⁴) below it.
- **Stocky plate.** At 450 mm breadth (λ_p 0.648) C201 takes the full yield, C_x = 1, while the Classification Note method gives 355/√(1 + λ⁴) = 327.206 MPa. Under 300 MPa the utilisations are 0.972 (C201, PASS) and 1.054 (CN 30.1, FAIL).
- **Material factor.** It is one shared input, so it scales both utilisations alike and causes no spread.

## Not compared

- **Clause basis.** The Classification Note row rests on clauses recorded from a legacy workbook and not verified against the standard; the C201 module does not state its edition. Both gaps are carried in the row basis of the report.
- **Stiffened panels** (DNV-RP-C201 Sec. 7) are the `structural.structural_analysis.panel_buckling` module, not this check.
- **EN 1993-1-5** is not compared, because digitalmodel holds no plate buckling function for it.
- **Clamped edges, transverse compression, shear and lateral pressure** are not compared; the C201 function covers simply supported plates in longitudinal compression only.

No FEA capacity is registered for this module; the report says so on page 1.
