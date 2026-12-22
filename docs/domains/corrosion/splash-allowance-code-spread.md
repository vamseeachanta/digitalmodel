# Splash-zone corrosion allowance: how far the codes lie apart

**For a thin-coated carbon-steel structure with a 25-year design life, the splash-zone corrosion allowance is 8.0 mm under NORSOK M-001 Rev. 4 (2004) 4.3.4 and 7.5 to 12.5 mm under DNV-OS-J101 (2007) Sec. 11 B200, a spread of 1.667.** A provided allowance of 10 mm meets NORSOK M-001 and the lower J101 rate and does not meet the upper J101 rate. Two steps drive the spread: the corrosion rate (0.4, 0.3 and 0.5 mm/yr) and the coating credit (5 years for NORSOK, none for J101 by default).

`code_sensitivity("splash_corrosion_allowance", inputs, code)` runs one design life through `digitalmodel.corrosion_allowance.allowance.evaluate` for the splash zone of a structure, with the values of its register `data/corrosion_basis_register.yml`. Each row reports its register entry's `clause_status`; the values used here are all `confirmed`. It does not say which code to use. The example `examples/code_sensitivity/splash_allowance_spread.py` writes the [calculation report](splash-allowance-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Structure: carbon steel in the splash zone, design life 25 years, thin coating, no J101 coating credit, 10 mm allowance provided. `tests/code_sensitivity/test_splash_allowance_codes.py` works every value below by hand.

| Step | NORSOK M-001 Rev. 4 (2004) | DNV-OS-J101 (2007), lower | DNV-OS-J101 (2007), upper |
|---|---|---|---|
| Clause | 4.3.4 | Sec. 11 B200 | Sec. 11 B200 |
| Corrosion rate | 0.4 mm/yr | 0.3 mm/yr | 0.5 mm/yr |
| Coating credit | X = 5 years (thin) | 0 years (input) | 0 years (input) |
| Allowance by rate | (25 − 5) × 0.4 = 8.0 mm | 0.3 × 25 = 7.5 mm | 0.5 × 25 = 12.5 mm |
| Minimum | 5 mm (thin coating) | none | none |
| **Required allowance** | **8.0 mm, PASS** | **7.5 mm, PASS** | **12.5 mm, FAIL** |

Table 1. The same structure and design life through each rule; the verdict is the 10 mm provided against the required value.

## Where the spread comes from

- **Rate.** J101 gives a North Sea range of 0.3 to 0.5 mm/yr; NORSOK M-001 one rate of 0.4 mm/yr. Both J101 bounds are reported as rows, because the code gives the range and not one value.
- **Coating credit.** NORSOK subtracts X = 5 years (thin) or 10 years (thick) from the design life. J101 is run with the `coating_credit_yr` input, 0 by default; at 5 years its values fall to 6.0 and 10.0 mm and the 10 mm allowance then meets all three rows.
- **Design life.** At 15 years NORSOK's rate rule does not apply (15 ≤ 17.5 years), so the thin-coating minimum of 5 mm governs; J101 gives 4.5 and 7.5 mm.
- **Thick coating.** NORSOK falls to (25 − 10) × 0.4 = 6.0 mm. At 17.5 years or less a thick coating has no NORSOK value, because the register does not hold the thick-coating minimum; the row is then reported as not available with that reason.

## Not compared

- **Scope.** DNV-OS-J101 is written for offshore wind support structures and NORSOK M-001 for petroleum structures; both state a splash-zone allowance for carbon steel, so both rows answer the case.
- **DNV-OS-F101 (2013) riser splash minimum** is a riser rule and is not part of a structure case.
- **Pipelines, mooring chain and the submerged zone** are other rows of `corrosion_allowance` and are not part of this comparison.

No FEA capacity is registered for this module; the report says so on page 1.
