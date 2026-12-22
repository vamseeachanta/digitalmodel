# Pipeline wall: how far the codes lie apart

`code_sensitivity("propagating_buckle", inputs, code)` and `code_sensitivity("required_wall_thickness", inputs, code)` run one pipe through every code the wall-thickness module holds. The result gives each code's value, its ratio to the chosen code and the step that differs. It does not say which code to use. Pressure containment and collapse are registered already (`pressure_containment`, `collapse`) and are not repeated here.

All values are from `structural.analysis.wall_thickness` and are hand-worked in `tests/code_sensitivity/test_pipe_wall_codes.py`. Where the module's own comments record that a factor is not verified against the edition text, the row says so; page numbers of the standards are not established in the module, so the clause is named without a page.

## Worked case

508 mm outside diameter, 25.400 mm nominal wall, 1.000 mm corrosion allowance, 12.5 % mill tolerance, seamless, SMYS 448 MPa, SMTS 531 MPa, safety class medium, pipeline zone.

### Propagating buckle at 6 MPa external pressure

| Quantity | DNV-ST-F101 (DNV-OS-F101, 2013) | API RP 1111, ASME B31.4, ASME B31.8 | ISO 13623, PD 8010-2 |
|---|---|---|---|
| Wall used | 24.400 mm (corroded, t2) | 25.400 mm (nominal) | 24.400 mm (corroded, t2) |
| Propagation pressure | 7.611 MPa, 35 f_y alpha_fab (t2/D)^2.5, f_y = 0.96 SMYS | 8.110 MPa, 24 SMYS (t/D)^2.4 | 7.365 MPa, 24 SMYS (t2/D)^2.4 |
| Factor | divide by 1.14 x 1.15 x 1.0 | multiply by 0.80 | multiply by 0.80 |
| Design resistance | 5.805 MPa | 6.488 MPa | 5.892 MPa |
| Utilisation | 1.034, fails | 0.925, passes | 1.018, fails |

Table: propagating buckle, one pipe at 6 MPa external pressure. Clauses: DNV-OS-F101 (October 2013) Sec. 5 D501, Eqs. 5.15 and 5.16; API RP 1111 Sec. 4.3.2.3.2, Eq. (18), with the 0.80 of the 5th edition recorded as unverified against the edition text (#4277 U5); ASME B31.4 S403.2.3.

DNV-ST-F101 gives 1.12 times the API RP 1111 utilisation, and the verdict changes with the code. ASME B31.4 and B31.8 run the API formula on the same wall: no step differs.

### Required nominal wall at 20 MPa internal pressure

| Code | Required nominal wall | Ratio to API RP 1111 | Overall resistance factor |
|---|---|---|---|
| DNV-ST-F101 | 16.050 mm | 0.971 | 0.764 (1 / (1.138 x 1.15)) |
| API RP 1111 | 16.526 mm | 1.000 | 0.720 (0.90 x 0.80) |
| ASME B31.4, B31.8, PD 8010-2 | 16.749 mm | 1.014 | 0.720 |
| ISO 13623 | 16.762 mm | 1.014 | 0.719 (1 / 1.39) |

Table: required nominal wall for pressure containment, including the 1.000 mm corrosion allowance. ASME B31.4 and B31.8 use design factor 0.72 as held in the module; the ISO 13623 factor 1.39 and the PD 8010-2 factor 0.72 are recorded in the module without a verified clause, as the PD 8010-2 text is not held.

The spread from lowest to highest is 4.4 % (16.762/16.050). It is the wall at which each code's own containment check reaches a utilisation of 1, found by bisection on the nominal wall; it is not a commercial wall. No verdict is given.

## Where the spread comes from

**Propagating buckle**

- **Physics, shared.** Every code takes the propagation pressure to rise with yield strength and with a power of the wall over diameter, 2.4 or 2.5. At the same wall, DNV's formula gives 1.038 times the API formula (1.4 x 0.05^0.1 at t/D = 0.05); the constants and exponent are fits to the same kind of test data.
- **Convention, wall basis.** DNV, ISO 13623 and PD 8010-2 take the corroded wall; API RP 1111 and ASME B31.4 and B31.8 take the nominal wall. With a 1.000 mm allowance this alone lowers the propagation pressure by 9.2 % (7.365/8.110).
- **Convention, factor.** DNV divides by 1.14 x 1.15 (a usage factor of 0.763); the others multiply by 0.80. Alone this is 4.7 % in the other direction (0.763/0.80).
- **Product.** The three effects give the DNV to API design resistance ratio of 0.895 (1.033 x 0.953 x 0.908). With no corrosion allowance ISO 13623 and API RP 1111 give the same number.
- **Not compared.** API STD 2RD, API RP 2RD and DNV-ST-F201: the module's strategies for these riser codes hold no propagation check. Buckle arrestor spacing and the arrest pressure are not in this module.

**Required wall**

- **Physics, shared.** For a thin wall every code reduces to t = p D / (2 sigma), with sigma an allowable hoop stress. The codes differ in sigma and in the wall they apply it to.
- **Convention, resistance formula.** DNV's burst resistance has the 2/sqrt(3) factor on 0.96 SMYS (430.080 MPa), and its factors give an equivalent allowable stress of about 379.5 MPa, against 322.6 MPa for ASME B31.4, B31.8 and PD 8010-2 (0.72 SMYS), 322.3 MPa for ISO 13623 (SMYS/1.39) and 317.2 MPa for API RP 1111 (0.648 (SMYS + SMTS)/2, thin-wall branch).
- **Convention, tolerance.** DNV sizes the minimum wall t1 (13.043 mm) and divides by (1 - 0.125) to the nominal wall, adding 14.3 %. The other codes apply the stress to the wall less the corrosion allowance, so the module takes the nominal wall as that wall plus the allowance with no tolerance. This is why the DNV result is the lowest in this case although its allowable stress is the highest: the mill tolerance is a different step in each code.
- **Not compared.** Riser codes (DNV-ST-F201, API RP 2RD, API STD 2RD) are shown with their value and the reason they are left out when the zone is pipeline. BS 8010-3 and 49 CFR 192 and 195 have no function.

## Not registered

Current drag on a circular member (`current_loads.codes`) is not registered. The register holds one drag coefficient pair for DNV-RP-C205 (0.65 and 1.05, Sec. 6.7.1.5, p. 56, confirmed), and the same values for API RP 2A-WSD and ISO 19902 with clauses marked `to verify`; API RP 2SK holds no value. With a common profile the three codes give the same force, so a spread would show only the analyst's profile choice, not a code difference. It waits for confirmed coefficients and a code-defined profile.
