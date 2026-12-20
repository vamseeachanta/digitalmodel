# Holtrop-Mennen resistance: check against the published example

The calculation in `src/digitalmodel/naval_architecture/holtrop_mennen.py` now
reproduces the numerical example of the 1982 paper: total resistance 1792.19 kN
against 1793.26 kN printed (-0.06 %). Before the correction of 19 December 2026
it gave 1812.13 kN (+1.05 %), with bulb resistance 38 % and wave resistance
3.5 % too high.

## Sources

| Key | Paper | Pages used |
| --- | --- | --- |
| H82 | J. Holtrop and G.G.J. Mennen, *An approximate power prediction method*, International Shipbuilding Progress 29 (335), 1982, pp. 166-170, DOI 10.3233/ISP-1982-2933501 | Equations pp. 166-168, water and trial condition p. 169, example p. 170 |
| H84 | J. Holtrop, *A statistical re-analysis of resistance and propulsion data*, International Shipbuilding Progress 31 (363), 1984, pp. 272-276 | Section 2: Froude number and bulb height limits |
| G21 | W.R. Gaafer, [*Marine Energy Design Index and the Effects of Hydrodynamic Design*](https://www.researchpublish.com/upload/book/paperpdf-1609748158.pdf), International Journal of Interdisciplinary Research and Innovations 9 (1), 2021 | p. 4, limitation table of the method by ship type (secondary source) |

Table 1. H82 and H84 were read in one
[open university copy](https://moodle2.units.it/pluginfile.php/493107/mod_resource/content/0/Holtrop%20calcolo%20statistico%20resistenza.pdf)
on 19 December 2026, SHA-256
`3bcdf4138a95bfa7813b360279bcbb746975b757af4cc4b669bc2261521210da`.

## Edition

The code implements H82 throughout. Before the correction it combined the H82
form factor with the H84 wave exponent m4, a combination found in neither paper.
H84 offers a new form factor and m4 for Froude numbers up to 0.4, and keeps the
H82 appendage, bulb, transom and correlation formulas. H84 prints no worked
example, so the H84 variant cannot be checked against its source.

## Comparison with the example

Inputs: L 205 m, B 32 m, T and TF 10 m, volume 37500 m³, CM 0.98, CWP 0.75,
ABT 20 m², hB 4 m, AT 16 m², appendages 50 m² with 1+k2 of 1.5, Cstern 10,
25 knots. The centre of buoyancy is printed as 2.02 % aft of half Lpp. The
formulas take it relative to half L, and the result table gives that as -0.75 %.

| Quantity | Paper | Code before | Code after | After, difference (%) |
| --- | --- | --- | --- | --- |
| Friction RF (kN) | 869.63 | 869.72 | 869.72 | +0.01 |
| Form factor 1+k1 | 1.156 | 1.1564 | 1.1564 | +0.04 |
| Appendages RAPP (kN) | 8.83 | 8.84 | 8.84 | +0.08 |
| Wave RW (kN) | 557.11 | 576.87 | 556.95 | -0.03 |
| Bulb RB (kN) | 0.049 | 0.0677 | 0.0492 | +0.4 |
| Transom RTR (kN) | 0.00 | 0.00 | 0.00 | 0 |
| Correlation RA (kN) | 221.98 | 220.57 | 220.57 | -0.63 |
| Total (kN) | 1793.26 | 1812.13 | 1792.19 | -0.06 |
| Effective power (kW) | 23063 | 23306 | 23050 | -0.06 |

Table 2. "Before" uses the correct centre of buoyancy, -0.75 %.

The printed RA does not follow from the printed CA: 0.000352 with the printed
wetted area gives 220.3 kN. The code gives CA 0.0003525. The paper prints neither
its viscosity nor its gravity value. `test_holtrop_published_example.py` in
`tests/naval_architecture/` compares 28 of the 31 printed resistance quantities,
including the coefficients. The other three, PB, Fni and FnT, are checked through
RB and RTR.

## Causes

| Term | Before | Paper | Effect |
| --- | --- | --- | --- |
| c3 (H82 p. 167) | Bulb height hB missing | TF - hB | RW +5.5 % in the example |
| c5 (H82 p. 167) | Waterplane coefficient CWP | Midship coefficient CM | RW -1.3 % in the example |
| Wave exponent (H82 p. 167) | m4 of H84 | m2 = c15 CP² exp(-0.1 Fn⁻²) | RW -0.5 % in the example |
| Immersion Froude number (H82 p. 168) | 0.15 V² missing | g(TF - hB - 0.25 √ABT) + 0.15 V² | RB +38 % in the example |
| c15, 512 < L³/volume < 1727 (H82 p. 167) | Cube root missing | -1.69385 + (L/volume^(1/3) - 8)/2.36 | None in the example; -1.270 instead of -1.694 at 512 |
| CA (H82 p. 168) | c2 missing, mean draught | c2 and forward draught TF | None in the example, since TF/L > 0.04 |

Table 3. The first three errors partly cancelled: 1.055 × 0.987 × 0.995 = 1.036.

Every other constant in `holtrop_coefficients.py` and `holtrop_mennen.py` agrees
with the printed equation: 1+k1, LR, c12, c13, S, c1, c2, c7, iE, lambda, m1,
c16, RB, c6, FnT, CA and c4. The upper branch of c12 and the volume term of iE
had already been corrected on 3 December 2026.

## Limits

Refused with a ValueError:

- Fn above 0.4 (H84 section 2) and hB above 0.6 TF (H84 section 2);
- CP outside 0.25 to 0.95, or a combination of CP and centre of buoyancy for
  which the length of run or a power base is not positive;
- CWP of 1, transom area above the midship area, negative areas, and a bulb for
  which the immersion Froude number has no real value.

Flagged by `range_flags`, by a UserWarning from `total_resistance`, and in
`method_range_flags` of the `hull-resistance` workflow: CP outside 0.55 to 0.85,
L/B outside 3.9 to 9.5, B/T outside 2.1 to 4.0 (the envelope of all ship types
in G21), and Cstern outside -10 to 10 (H82 p. 166). H82 and H84 print no
numerical range for these ratios. H82 limits the method in words to hulls that
resemble the average ship of its data, hence a flag and not a refusal. The B/T
limits rest on the one secondary source.

## The two hulls of issue #2020

The near-equal totals are a coincidence of one common speed, 7.72 m/s. The
differences between the components cancel:

| CT × 1000 at 7.72 m/s | Series 60 hull | Tanker | Difference |
| --- | --- | --- | --- |
| Viscous CF(1+k1) | 1.759 | 1.944 | +0.185 |
| Wave | 0.400 | 0.357 | -0.043 |
| Correlation | 0.478 | 0.353 | -0.125 |
| Total | 2.637 | 2.654 | +0.016 (+0.6 %) |

Table 4. The tanker has the higher form factor (1.316 against 1.116). The shorter
hull runs at Fn 0.223 against 0.172 and has the higher allowance.

| Common Froude number | Series 60 hull | Tanker | Tanker higher by (%) |
| --- | --- | --- | --- |
| 0.15 | 2.363 | 2.459 | 4 |
| 0.20 | 2.507 | 3.129 | 25 |
| 0.25 | 2.969 | 5.679 | 91 |
| 0.30 | 3.480 | 8.205 | 136 |

Table 5. CT × 1000 at equal Froude number.

The old expected values of these hulls (CT 0.00385 and 0.00175, and a form factor
band of 1.18 to 1.25 for a third hull) had no source and are removed. No published
resistance is known for these exact inputs, so the hulls carry no expected value.
The tanker value was also out of reach of the method: friction and correlation
alone give 0.00183.

## Reproduce

```sh
PYTHONPATH=src uv run --no-project --with pyyaml python scripts/validation/reproduce_holtrop_discrepancy.py
```

## Not established

Agreement with the example shows that the code follows the paper. It does not
show agreement with a measured ship. Agreement with tank or trial data for a
specific hull needs its own comparison.

## Revision history

| Revision | Date | Change |
| --- | --- | --- |
| 1 to 4 | 2026-10-20 to 2026-12-02 | Component diagnostics of unsourced fixture values; c12 and iE corrected. |
| 5 | 2026-12-19 | Both papers read; example reproduced; six terms corrected; unsourced values removed. |
