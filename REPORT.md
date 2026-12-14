# ABS panel buckling · #4673

All three generic panels match the independent plate and column calculations to at least four significant figures. The tests compare intermediate results and mode stresses at a relative tolerance of `1e-7`.

## Scope

[American Bureau of Shipping, Marine Vessel Rules, July 2024, Part 3, Appendix 3-2-A4, pp. 480–487](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/other/1-rules-for-building-and-classing-marine-vessels-2024/1-mvr-part-3-jul24.pdf#page=484) supplies the buckling equations and working-stress limits. **Ultimate strength remains open.** The appendix ends at 9.1 and provides no separate ultimate-strength equation for either plates or longitudinals. Implementing that check requires an applicable ultimate-strength clause and independent target values.

The solver takes net dimensions in mm and working compression in MPa. The attached plate spans one stiffener spacing. Torsional restraint uses the specified restraint spacing and the 0.1 lower bound for flanged sections. Evaluate it at each load. The flange check uses as-built thickness. Hull-girder load derivation and corrosion deductions are upstream inputs.

## Verification

The plate coefficients and stresses and the column elastic stress use generic inputs evaluated with the formulas of an independent in-house calculation. Section properties were checked by integrating rectangles about the outer plate face. Torsion and web buckling were calculated separately from 3-2-A4/3.3.2–3.3.3. The tests also check transverse framing alternatives.

| Critical stress (MPa) | Flat bar | Tee | Angle |
| --- | ---: | ---: | ---: |
| Plate compression | 32.96 | 161.5 | 341.1 |
| Plate shear | 46.06 | 112.6 | 202.9 |
| Column | 60.98 | 221.1 | 362.3 |
| Torsion | 274.1 | 212.7 | 359.1 |
| Web | 346.8 | 227.9 | 356.5 |
