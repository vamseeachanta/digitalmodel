# Tubular column in compression: how far the codes lie apart

**For one 508 × 12.7 mm tube with a 15 m effective length and 2500 kN of unfactored axial force, API RP 2A-WSD (21st edition) gives a utilisation of 1.003 (FAIL) and EN 1993-1-1 (2005) gives 0.835 (PASS), a spread of 1.20.** The column curves differ by 17 %. The spread is mainly the safety format. API divides the column strength by 1.90; EN 1993-1-1 divides by γ_M1 = 1.0 and multiplies the load by 1.35.

`code_sensitivity("tubular_column_compression", inputs, code)` runs one tube through `structural.jacket_topside.member_checks.axial_compression_uc` (API RP 2A-WSD Sec. 3.2.2) and `structural.structural_analysis.buckling.ColumnBucklingAnalyzer.check_column_buckling` (EN 1993-1-1 6.3.1). It does not say which code to use. The example `examples/code_sensitivity/tubular_column_spread.py` writes the [calculation report](tubular-column-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Tube: 508 mm outside diameter and 12.7 mm wall (D/t = 40), effective length KL = 15 m (KL/r = 85.63), fy = 345 MPa, E = 210 000 MPa. Unfactored axial force 2500 kN, so the stress is 126.508 MPa. For EN 1993-1-1: buckling curve a (hot-finished tube, Table 6.2), load factor 1.35 and γ_M1 = 1.0. `tests/code_sensitivity/test_tubular_column_codes.py` works every value below by hand.

| Step | API RP 2A-WSD (21st edition), Sec. 3.2.2 | EN 1993-1-1 (2005), 6.3.1.2 |
|---|---|---|
| Slenderness | KL/r = 85.63, Cc = 109.61 (Eq. 3.2.2-1 range) | λ̄ = 1.105 |
| Column strength over yield | 1 − (KL/r)²/(2 Cc²) = 0.695 | χ = 0.593 (curve a, α = 0.21) |
| Factor on strength | 5/3 + 3λ/8 − λ³/8 = 1.900 | γ_M1 = 1.0 |
| Allowable or design stress | Fa = 126.172 MPa | χ fy / γ_M1 = 204.496 MPa |
| Load factor | 1.0 (unfactored) | 1.35 |
| Stress checked | 126.508 MPa | 170.786 MPa |
| **Utilisation** | **1.003, FAIL** | **0.835, PASS** |

Table 1. The same column through each code. The EN 1993-1-1 load factor and γ_M1 are inputs. EN 1990 Table A1.2(B) recommends 1.35 for permanent and 1.5 for variable actions, EN 1993-1-1 6.1 recommends γ_M1 = 1.00, and the national annex sets both.

## Where the spread comes from

- **Safety format.** API RP 2A-WSD puts its whole margin on the resistance: a factor of 1.67 at KL/r = 0 rising to 1.92 at Cc. EN 1993-1-1 puts it on the load (1.35 here) and γ_M1 = 1.0 on the resistance. The comparison names the resistance factor as the largest differing step.
- **Column curve.** API's parabola gives 0.695 of yield at this slenderness; curve a gives 0.593. With curve c (cold-formed tube) χ drops further. This term favours API, so it partly offsets the safety format.
- **Elastic range.** Above KL/r = Cc, API uses the Euler stress over 23/12 (Eq. 3.2.2-2). At KL = 30 m both codes fail; the spread is 1.28.
- **Local buckling.** Above D/t = 60, API replaces Fy with the local buckling stress (3.2.2.b). EN 1993-1-1 tubes above d/t = 90 ε² are class 4 and need an effective area, which the function does not take. For them the EN 1993-1-1 row says it cannot run this case and gives the reason.

## Not compared

ISO 19902 (2007) 13.2.3, NORSOK N-004 (2004) 6.3.3, API RP 2A-LRFD (1993) and AISC 360 are not compared, because digitalmodel holds no function for a tubular column under them. Young's modulus is shared, at 210 000 MPa by default. API's own default of 29 000 ksi (199 948 MPa) would lower its Fa slightly.

No FEA capacity is registered for this module; the report says so on page 1.
