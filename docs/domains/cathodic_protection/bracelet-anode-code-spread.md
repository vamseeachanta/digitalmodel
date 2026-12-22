# Bracelet anode mass on a coated pipeline: how far the DNV-RP-F103 editions lie apart

**For a 10 km, 323.9 mm pipeline with three-layer FBE/PP coating, 4 % field joints and a fluid at 60 °C, the net bracelet anode mass for 25 years is 156.271 kg under DNV-RP-F103 (October 2010) and 195.338 kg under DNVGL-RP-F103 (September 2019, amended May 2021), a spread of 1.25.** A provided net mass of 180 kg meets the 2010 edition and does not meet the 2019 edition. One step drives the spread: the mean current density, 0.060 A/m² in 2010 Table 5-1 against 0.075 A/m² in 2019 Table 6-2.

`code_sensitivity("bracelet_anode_mass", inputs, code)` runs one pipeline through `digitalmodel.cathodic_protection.dnv_rp_f103.design_bracelet_cp` once with each edition's tables. It does not say which edition to use. The example `examples/code_sensitivity/bracelet_anode_spread.py` writes the [calculation report](bracelet-anode-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Pipeline: outer diameter 323.9 mm, wall 15.900 mm, length 10 km, three-layer FBE/PP linepipe coating, field joints 4 % of the surface with FBE and a PP heat-shrink sleeve (2010 id 3C, 2019 id 2C(2)), non-buried, fluid 60 °C, design life 25 years. Anodes: aluminium bracelets of 100 kg at ambient temperature. `tests/code_sensitivity/test_bracelet_anode_codes.py` works every value below by hand.

| Step | DNV-RP-F103 (2010) | DNVGL-RP-F103 (2019, amended 2021) |
|---|---|---|
| Surface, linepipe and field joint | 10,175.619 m²; 9,768.594 m² and 407.025 m² | same |
| Mean breakdown, linepipe (a + b t/2) | 0.001 + 0.00003 × 12.5 = 0.001375 (Table A.1) | 0.001375 (Table A-1) |
| Mean breakdown, field joint | 0.01 + 0.0003 × 12.5 = 0.01375 (Table A.2) | 0.01375 (Table A-2) |
| Mean current density, >50 to 80 °C, non-buried | 0.060 A/m² (Table 5-1) | 0.075 A/m² (Table 6-2) |
| Mean current demand | 0.060 × 19.028 = 1.142 A | 0.075 × 19.028 = 1.427 A |
| Capacity and utilisation | 2000 Ah/kg, 0.80 (B401 Tables 10-6 and 10-8) | 2000 Ah/kg, 0.80 (Table 6-3, [6.4.2]) |
| **Net anode mass** I_cm × t × 8760 / (ε u) | **156.271 kg, PASS** | **195.338 kg, FAIL** |

Table 1. The same pipeline through the tables of each edition; the verdict is the 180 kg provided against the required net mass.

## Where the spread comes from

- **Mean current density.** It is the only differing table value for this coating. The 2019 table splits the 2010 band of 50 °C and below at 25 °C and gives higher densities at the 30, 60 and 100 °C checked (non-buried 0.06, 0.075 and 0.10 against 0.05, 0.06 and 0.07 A/m²): at 20 °C both editions give 0.050 A/m² (130.226 kg each), at 60 °C the ratio is 1.25.
- **Buried pipe.** Buried, the densities are 0.025 and 0.040 A/m² at 60 °C, with 1500 Ah/kg in sediment in both editions: 86.817 and 138.907 kg, a spread of 1.60.
- **Coating and field joints.** The three-layer FBE/PP constants and the FBE + PP sleeve field-joint constants are the same in both editions, so they cause no difference here. Other coatings or field-joint systems can differ; the field-joint id is an input per edition, because the two editions number the systems differently.

## Not compared

- **ISO 15589-2 (2004)** is not compared: `cathodic_protection.iso_15589_2` holds no coating breakdown table, so it cannot run the same coated pipeline. Its anode mass for a given breakdown factor is part of the `cathodic_protection` entry.
- **DNVGL-RP-F103 (July 2016)** is not on file; the edition helper maps it to the 2019 print, which carries the same tables.
- **Anode count, spacing, protected length and the final current-output check** are reported in the row notes and are not part of the compared value.

No FEA capacity is registered for this module; the report says so on page 1.
