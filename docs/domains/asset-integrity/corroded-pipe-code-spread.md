# Corroded pipe allowable pressure: how far the methods lie apart

**For one 40 %-deep, 254 mm-long defect in a 508 × 12.7 mm L360 pipe at a design factor of 0.72, DNV-RP-F101 (October 2010) Part B allows 11.430 MPa, ASME B31G (2012) original 11.474 MPa and modified B31G 11.702 MPa: a spread of 2.4 %.** At a MAOP of 11.45 MPa both B31G methods pass and DNV-RP-F101 fails. The small spread hides large opposing differences. DNV starts from a higher strength (SMTS against 1.1 SMYS) and a smaller bulging factor, then takes 10 % off with its modelling factor F1 = 0.9.

`code_sensitivity("corroded_pipe_pressure", inputs, code)` runs one defect through the three methods held in `digitalmodel.asset_integrity.corroded_pipe` and `digitalmodel.asset_integrity.dnv_rp_f101`. It does not say which code to use. The example `examples/code_sensitivity/corroded_pipe_spread.py` writes the [calculation report](corroded-pipe-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Pipe: 508 mm outside diameter, 12.7 mm wall (D/t = 40), API 5L L360 (X52): SMYS 360 MPa, SMTS 460 MPa. Defect: 5.08 mm deep (d/t = 0.40) and 254 mm long, so z = L²/(D t) = 10. Design factor F = 0.72, MAOP 11.45 MPa. `tests/code_sensitivity/test_corroded_pipe_codes.py` works every value below by hand.

| Step | ASME B31G (2012), original | ASME B31G (2012), modified (0.85 dL) | DNV-RP-F101 (2010), Part B |
|---|---|---|---|
| Strength basis | 1.1 SMYS = 396.0 MPa | SMYS + 10 ksi = 428.948 MPa | SMTS = 460.0 MPa |
| Defect-free pressure | 2 S t / D = 19.800 MPa | 2 S t / D = 21.447 MPa | 2 t SMTS / (D − t) = 23.590 MPa |
| Bulging factor | M = √(1 + 0.8 z) = 3.000 | M = √(1 + 0.6275 z − 0.003375 z²) = 2.634 | Q = √(1 + 0.31 z) = 2.025 |
| Metal-loss area | 2/3 d/t = 0.267 | 0.85 d/t = 0.340 | d/t = 0.400 |
| Failure pressure | 15.937 MPa | 16.253 MPa | 17.638 MPa |
| Factors on it | F = 0.72 | F = 0.72 | F1 = 0.9 (Sec. 8.2) × F2 = F = 0.72 |
| **Allowable pressure** | **11.474 MPa, PASS** | **11.702 MPa, PASS** | **11.430 MPa, FAIL** |

Table 1. The same defect through each method. Pass means the MAOP of 11.45 MPa is at most the allowable pressure.

## Where the spread comes from

- **The design factor is one input.** B31G divides the failure pressure by 1/F. B31G practice rounds 1/0.72 to 1.39; here 1/F is used exactly. DNV-RP-F101 Part B takes F as F2. The design factor therefore causes no difference.
- **Strength and bulging pull in opposite directions.** DNV-RP-F101 uses SMTS and a gentler bulging factor, so its failure pressure is 11 % above original B31G. Its full-depth area d/t pulls the other way, and the modelling factor F1 = 0.9 brings the allowable pressure below both B31G values. The comparison names the metal-loss area as the largest differing step.
- **Validity limits differ.** B31G is qualified up to d/t = 0.80 and DNV-RP-F101 up to 0.85. For a defect at d/t = 0.82, B31G gives a number but no pass. DNV still gives a verdict.

## Not compared

- **RSTRENG effective area** (ASME B31G (2012) Level 2) is not compared. It needs a measured river-bottom depth profile, which one depth and length do not establish. `asset_integrity.pipeline_defect_screen` runs it from a profile.
- **DNV-RP-F101 Part A** (partial safety factors) is not compared. It needs the sizing accuracy StD[d/t], the sizing method and a safety class, and this case states none of them.
- **API 579-1/ASME FFS-1 Part 5** is not compared. It takes a thickness grid and a remaining strength factor.

No FEA capacity is registered for this module; the report says so on page 1.
