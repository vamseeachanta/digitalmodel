**20 confirmed, 11 wrong, 1 inconclusive** among 32 listed tools. Eight tools mishandled inclusive limits. Four missed unit slips, including one of those eight.

| Tool and inputs | Expected | Returned | Likely cause |
|---|---|---|---|
| `stability_weight` with H = 137 N/m entered as 0.137, lift 87 N/m, weight 558.34 N/m, μ 0.4, γ 1.3 | Warn or refuse. At 137 N/m, 558.35 N/m required, unstable | No warning, 113.54525 N/m required, stable | A kN/m number fits the N/m range |
| `sling_tension` with 137000 N entered as 137000 kN, angle 32° | Warn or refuse. At 137 kN, 80.774 kN per leg | 80773.721 kN per leg without warning | Positive force alone passes validation |
| `wave_number` with 9300 ms entered as seconds, depth 23.7 m | Warn or refuse. At 9.3 s, wavelength 115.822 m | 141780.786 m. Only a depth warning | Period range extends to 90000 s |
| `cost_escalation_factor` with 43672500 cents entered as USD, 2014 to 2017 | Warn or refuse. At USD 436725, result USD 373472.51 | USD 37347250.53. Only a provisional-index warning | Both magnitudes fit the price range |
| `stability_weight` with H 137 N/m, lift 87 N/m, μ 0.4, γ 1.3, 0.682 kN/m entered as N/m | Warn about units. At 682 N/m, stable | Unstable, lateral utilisation 818.695. Only failure warnings | No scale check on weight |
| `pipe_burst` with D 0.403 m, t 0.013 m, yield 415 MPa, tensile 527 MPa, factor 0.72, net 20.3472 MPa | PASS at 20.3472 MPa | FAIL at 20.347199999999997 MPa allowable | Rounded capacity |
| `pipe_combined_loading` with same pipe, internal 28.434 MPa, external 3 MPa, tension 0 kN, operational | PASS at ratio 0.9 | FAIL at 0.9000000000000001 | Rounded pressure ratio |
| `stability_weight` with H 82 N/m, lift 87 N/m, μ 0.4, γ 1.3, weight 379.6 N/m | Stable at 379.6 N/m | Unstable at 379.6000000000001 N/m required | Rounded utilisation |
| `slay_strain` with D 0.234 m, overbend 23.4 m, sagbend 79 m | PASS at strain 0.005 | FAIL at 0.005000000000000001 | Rounded strain |
| `berthing_energy` with 10000 t, 0.1 m/s, Cm 1.5, Ce 0.7, Cs 1, fender 52.5 kJ | Meets 52.5 kJ rating | Does not meet rating at 52.50000000000001 kJ | Rounded energy |
| `towline_load` with 33.2 tf, other area, line 99.6 tf | Meets 99.6 tf minimum | Fails at 99.60000000000001 tf | Rounded product |
| `pipe_bending_external_pressure` with D 0.224 m, t 0.00448 m, yield 415 MPa, outside 6.8 MPa, inside 0, strain 0.24%, ovality 0.3%, ERW, in place | Evaluate at D/t = 50, utilisation 3.40523, FAIL | Refused as above 50 | Rounded D/t |
| `corrosion_capacity` with D 22 in, wall 0.204 in, defect 0.1734 in deep by 7.3 in long, tensile 70400 psi | Evaluate at d/t = 0.85, 325.588 psi | Refused as above 0.85 | Rounded d/t |
| `bsee_production_lookup` with field WR627, 2015 only | 33 rows totalling 0 bbl oil, 0 Mcf gas, 0 bbl water | Three nulls and a no-records warning | Inconclusive. The snapshot may omit all-zero rows or the source may have changed |

The eight equality failures are consistent with binary floating-point comparison. Each of the six completed checks returned utilisation 1.0000000000000002. The two refusals arose before calculation. Compare exact decimal limits or use a narrowly bounded rounding allowance and test both sides. A displayed rounded value alone cannot establish a pass.

The unit probes use known intended quantities. The calculations match the literal inputs. A single plausible number cannot reveal the intended unit with certainty. A unit confirmation or a prominent conversion would reduce this risk. All 32 negative and all 32 missing inputs were refused by field name. Of 32 primary scale probes, 27 were refused and one mooring weight received an explicit unit warning. The extra stability probe changed the decision without a warning.

## First-use review

All 32 ordinary responses state assumptions. A year followed by * means the citation gives a year while the result says the edition was not established. This occurred in 10 responses. Another nine expressly leave the edition open. A method name or publication date alone does not verify compliance.

| Tool | Input clarity and limit tested | Edition or source in result |
|---|---|---|
| `berthing_energy` | Displacement and normal speed clear. Just over fender rating | PIANC WG33 2002 |
| `bollard_pull_required` | Wind parts need individual coefficients. Current alone, efficiency 1 | H103 2011* and C301 2012* |
| `bsee_production_lookup` | Code type and inclusive years clear. Zero-production year | OGOR-A files, dates below |
| `cathodic_protection_anode_design` | Mounting controls geometry. One anode, bare steel | B401 2010 amended 2011* |
| `corrosion_capacity` | Inches and psi explicit. Depth fraction 0.85 | F101 Part B, edition open |
| `cost_escalation_factor` | USD and money years clear. Full 1998–2026 interval | BLS via FRED, provisional 2026 |
| `current_drag` | Choose Cd or roughness. Supplied Cd at near-zero speed | C205 2010* |
| `decline_and_eur` | Calendar start clear. Forecast time convention appears in result. Six months and one forecast step | Arps 1945 |
| `mooring_catenary` | H, height, length and weight lack unit suffixes. Weight is submerged kg/m. Nearly zero grounded length | LibreTexts, The Catenary |
| `morison_pipe_loads` | Signed simultaneous inputs clear. Zero velocity with acceleration | Morison equation |
| `mudmat_bearing_capacity` | Soil-specific inputs clear. Effective width nearly zero | Hansen 1970, C212 edition open |
| `ovality_collapse` | Fraction and denominator clear. Zero ovality | EPRG 2022, TU Delft 2016 |
| `pile_axial_capacity_clay` | Shaft overburden defined. Alpha cap | API RP 2GEO, edition open |
| `pipe_bending_external_pressure` | Ovality uses percent and a different denominator from ovality collapse. D/t just below 50 | API RP 1111 2009* |
| `pipe_burst` | Optional check needs two inputs. D/t just below 15 | API RP 1111 2009* |
| `pipe_collapse` | Manufacture labels differ in case from bending. Depth 3999.9 m | API RP 1111, edition open |
| `pipe_combined_loading` | Effective tension distinguished from wall tension. Zero differential pressure | API RP 1111 2009* |
| `pipe_pressure_containment_dnv` | Tolerance in percent, allowance in metres. Almost no wall left | DNV-ST-F101, edition open |
| `pipe_wall_thickness` | Tolerance is a fraction. B31.4 and B31.8 only, gas factor 0.8 | ASME editions unverified |
| `propagating_buckle` | Optional depth in metres. Near transition | API RP 1111, edition open |
| `scatter_workability` | Hs, Tp and limits need descriptions for units. One bin exactly on limit | Weighted count |
| `slay_strain` | Radii distinguished. Just above assumed 0.5% | API RP 1111, edition open |
| `sling_tension` | Angle from vertical clear. Nearly horizontal | Static equilibrium |
| `sn_fatigue_life` | Ranges and histogram duration clear. Near knee and damage limit | C203 2011* |
| `snapback_energy` | Suffix t means tonnes-force here. Load at MBL | Linear spring |
| `stability_weight` | Force per length explicit. Weight just below demand | F109, edition open |
| `submerged_pipe_weight` | Radial thickness clear. Near neutral buoyancy | F109, edition open |
| `tank_sloshing_period` | Diameters and heights clear. Minimum 0.1 m discovered by refusal, retested at 0.101 m | API 650 2007* |
| `towline_load` | Suffix t means tonnes-force. Just below 40 tf | DNV-ST-N001 2023* |
| `wave_number` | Depth and period clear. Shallow water | Linear dispersion |
| `weather_window` | Time units clear. Duration just longer than longest window | DNVGL-ST-N001 2016* |
| `wind_lcoe` | Mixed kW and MW bases explicit. Full-year output | NREL 2024 |

The checkout also contained `thermal_growth` and `seabed_pressure`. Both were absent from the connected list and are not independently checked.

## Evidence and scope

- The S–N check uses the class D air table intercept 15.606 below the knee. Enforcing continuity at ten million cycles from the first intercept 12.164 gives 15.6066667. At 52.61 MPa, the tabular life is 18.01938 years and the continuous result is 18.04707 years. Both pass 18 years. The response discloses continuity.
- [WR627 monthly sums](wr627.csv) come from BSEE OGOR-A delimited files retrieved 14 October 2026. The extract groups records by field (column 14) and month (column 3), summing columns 6–8. The service cites ogora2015delimit.zip, ogora2018delimit.zip and ogora2019delimit.zip retrieved 25 November 2026. The 2018–19 sums match at 18737513 bbl oil, 2006961 Mcf gas and 9564 bbl water. Archive hashes differ. The November raw file was unavailable for an independent recount.
- Cost escalation uses the published annual means in the 18 December 2026 snapshot for PCU213111213111 and PCU333132333132. The calculation checks the equal-weight conversion through 2026. The underlying monthly index observations were not independently checked.
- The numerical checks cover selected outputs of the named methods. They do not establish design compliance or validate untested options. Screening result. Verify with a qualified engineer before use.
