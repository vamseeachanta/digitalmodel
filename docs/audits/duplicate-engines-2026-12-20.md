# Duplicate engines: one calculation, one number (PRO-108)

This note answers #5433. It lists the calculations that have more than one implementation in `src/`, compares the members of each group on the same 50 cases, and corrects the wrong member where a difference is not explained by another standard or edition.

Each group of formulas has an audit script under `scripts/audits/duplicate_engines/`. Each script writes one CSV per group under `docs/audits/duplicate-engines-2026-12-20/`, named `<script>_<group>.csv`, so that no file exceeds the 1000 KB limit for added files:

| Script | Groups |
|---|---|
| `pipe_pressure.py` | burst, collapse, propagation buckling |
| `stress_buckling_sections.py` | hoop and combined stress, column and plate buckling, section properties |
| `fatigue_spectra.py` | S-N life, rainflow counting, wave spectra |
| `hydro_mooring_cp.py` | drag, wave number, catenary, anode design |

Table 1. The four audit scripts.

The cases are seeded and deterministic. Each CSV row records group, formula, member, case, value, reference member and relative difference.

Members are compared only with members that claim the same formula, standard and edition. A difference between standards or editions is reported with its size, together with a check that each member states which one it uses.

`tests/structural/test_duplicate_engines_*.py` holds one test per group, 13 in all, comparing all of that group's members. Every test that covers a correction fails on main and passes on this branch; main was simulated by copying each changed source file back from `origin/main`.

## Corrections

| Group | Member | Main | Cause | Unsafe side on main |
|---|---|---|---|---|
| Collapse | `subsea.pipeline.calculations.stress_calculations.APISTD2RDCalculations.calculate_collapse_pressure`, `structural.pipe_capacity.custom.API_STD_2RD.APISTD2RDMethods.APISTD2RDCollapse` | +27.13 % at D/t 10 against the other 12 API RP 1111 / API STD 2RD shell-form members | p_y and p_el used t/ID, where the formula uses t/D (RP 1111 (2009) Annex D Table D.2 reproduces with OD) | yes: higher capacity |
| Propagation buckling | `subsea.pipeline.pipeline_pressure_dnv.dnv_propagating_buckle_pressure` | +4.167 % (1/0.96) against the four other DNV-OS-F101 Eq. 5.16 members | SMYS where the formula uses f_y = α_U·SMYS | yes: higher capacity |
| Propagation buckling, minimum wall | `evaluate_collapse_propagation_minimum_thickness_API_RP_1111` in `structural.pipe_capacity.common` and `asset_integrity.custom` `PipeCapacity` | no value: `TypeError` for a plain external pressure | always indexed `['fluid_density']`; the third copy already used `resolve_pressure_value` | not applicable |
| Plate shear buckling | `structural.structural_analysis.buckling.PlateBucklingAnalyzer.check_plate_buckling`, `infrastructure.calculations.plate_buckling` shear coefficient, `infrastructure.base_solvers.structural.plate_buckling.get_buckling_coefficient` | −12.74 % for a < b | k_τ = 5.34 + 4(b/a)² used outside its range a ≥ b | no: lower capacity |
| Rainflow | `structural.fatigue_apps.rainflow_counter.RainflowCounter` | ranges rounded to 6 decimals in the input unit; damage −0.030 % (seed 108037) | `round(range, 6)` as the aggregation key | yes: smaller ranges |
| Rainflow | `marine_ops.marine_engineering.calm_buoy_fatigue.RainflowFatigue` | ranges rounded to 8 decimals and zero keys dropped; damage −7.3e-6 relative | `round(range, 8)` as the aggregation key | yes: smaller ranges |
| Drag | `structural.parachute.parachute_drag` | −3.6e-7 relative | `LBS_TO_NEWTONS = 4.44822`, shortened from 4.4482216152605 (NIST SP 811) | yes: lower force |
| Thickness correction (D3, #5433) | `structural.fatigue.sn_curves.ThicknessCorrection.apply_thickness_effect` for curves without a DNV class exponent (API, BS 7608) | stress factor 0.795 at t = 10 mm, t_ref = 25 mm, k = 0.25, against 1.000 in the four other members (`fatigue.damage.thickness_correction`, `fatigue.sn_curve_algebra.thickness_factor`, `structural.fatigue.sn_definitions.thickness_stress_factor`, ANSYS `calculate_thickness_correction`); life ×2.0 at m = 3 | (t/t_ref)^k applied below t_ref; it now calls the shared `max(1, (t/t_ref)^k)` | yes: longer life |

Table 2. Corrected members. Percentages are the largest relative difference over the 50 cases against the group reference.

Each corrected member now calls the shared function where that leaves its interface unchanged:
- collapse: `pipeline_pressure.api_collapse_pressure` and `api_elastic_collapse_pressure`;
- propagation: `code_checks.dnv_os_f101.propagation_pressure`;
- minimum wall: `resolve_pressure_value`;
- shear coefficient: `girder_web_frame.web_shear_buckling_coefficient`.

Three existing tests pinned the old values and are updated, each with the corrected value written beside it:
- `test_dnv_propagating_buckle_pressure_formula`, now ×0.96;
- `test_none_external_pressure_passthrough`, now `ValueError` instead of `TypeError`;
- `test_edge_coefficients_at_round_aspect_ratios[SIMPLY_SUPPORTED-1.5]`, now 16.015 instead of 14.34.

The generated parachute module report is rebuilt. Its force rises from 475.3346931214 N to 475.3348657273 N.

## Groups that agree

Within each formula and edition, every member agrees to floating-point precision, apart from the rounding and solver tolerances listed under open findings:
- **Burst:**
  - DNV containment, 7 members;
  - API RP 1111 (2009) Eqs. (4)/(5), 6 members;
  - API STD 2RD (2013) ln form, 10 members;
  - Barlow and modified Barlow, 13 members.
- **Collapse:** DNV-OS-F101 cubic, 5 closed-form members; API TR 5C3 (2008), 4 members.
- **Hoop stress:** each of the OD, inner-radius, mean-diameter, Lamé, ASME UG-27 and API 579 forms, with each form equal to its analytic ratio × pD/2t to 4.4e-15.
- **Von Mises:** full, single-shear, plane-stress and uniaxial-plus-shear forms.
- **Column buckling:** Euler, 4 members; Johnson-Ostenfeld; Perry-Robertson.
- **Section properties:** area, second moment, polar moment, elastic modulus and radius of gyration of a tube, up to 20 members each.
- **S-N life:** 12 DNV-RP-C203 (2011) members.
- **Spectra:** JONSWAP and Pierson-Moskowitz within each normalisation.
- **Wave number:** the exact dispersion relation, 9 members at matched g.
- **Catenary:** touchdown, angle, force and two-point forms.
- **Anode design:** net mass, count, and stand-off and flush resistance, where the long form applies.

## Differences between standards or editions

| Group | Pair | Size | Basis stated |
|---|---|---|---|
| Burst | API RP 1111 two-range / API STD 2RD ln form | ratio 0.9985 to 1.0000 | yes |
| Burst | thin Barlow / modified Barlow | ratio 0.900 to 1.000 | yes |
| Collapse | API RP 1111 shell form / DNV-OS-F101 cubic | ratio 0.9547 to 1.2431 | yes |
| Propagation | API RP 1111 24S(t/D)^2.4 / DNV-OS-F101 35·f_y·α_fab(t/D)^2.5 | ratio 0.8992 to 1.2385 | yes |
| Hoop | inner radius p·r_i/t / OD pD/2t | −19.87 % | now stated in `vm_stress` and `stress_calculator` |
| Column | API RP 2A-WSD F'e = 12π²E/(23(KL/r)²) / Euler | 12/23 | yes |
| Plate | k = 4 lower bound / minimum over half-wave counts | −22.50 % | now stated in both k = 4 members |
| Plate | DNV-RP-C201, ABS 2024 coefficients / classical | −22.40 % and −10.93 % | yes |
| Section | thin-wall plastic modulus (D − t)²t / exact (D³ − d³)/6 | −1.90 %, exactly t³/3 | yes |
| S-N | free-span screening cut-off at the fatigue limit / two-slope curve | infinite life below 52.63 MPa (D) and 41.52 MPa (F) | yes; infinite life is the unsafe side for variable-amplitude damage |
| Rainflow | `structural.fatigue.rainflow` default range merging / exact | damage +0.17 % | yes; higher damage than the exact count |
| Spectra | band renormalisation (Hs²/16 over the grid) / full spectrum | +0.589 % on the 0.05–6.0 rad/s grid | stated in `orcaflex.environment` and, since PRO-119, in `hydrodynamics.wave_spectra` |
| Spectra | DNV-RP-C205 (2014) normaliser 1 − 0.287 ln γ / full spectrum | m0 −1.753 % at γ = 7 | yes; lower energy |
| Wave number | g = 9.81 / g = 9.80665 | k −0.0342 % | now stated in each member |
| Wave number | deep water ω²/g / finite depth | ratio tanh(kh) | yes |
| Anode resistance | Dwight (API RP 1632, DoD TP-16) / DNV-RP-B401 short form for L < 4r | −17.48 % | yes |

Table 3. Differences that come from a different standard, edition or stated variant. Sizes are the extreme over the 50 cases.

## Open findings

The following members are left unchanged. Each row gives the reason:

| Group | Member | Difference | Reason |
|---|---|---|---|
| S-N | `calm_buoy_fatigue.CHAIN_SN_SEAWATER` | life ×2.617 against DNVGL-OS-E301 (2018) Table 4 | Its docstring already states "source not established". |
| Collapse | `DnvStF101Strategy`, `WallThicknessAnalyzer`, ISO 13623 and PD 8010-2 solvers | +1.247e-7 relative | A 1 Pa bisection bracket, by design and pinned by tests (#1920). |
| Collapse | ISO 13623 without α_U, PD 8010-2 without α_fab | not compared | The standards' text is not held, so the omissions are not established either way. |
| Plate | clamped shear coefficient 9 + 5.6(a/b)² for b > l | not compared | The correct form is not established from the code or its sources. |
| Plate, von Mises | legacy `base_solvers` plate engine; `multiaxial_fatigue.von_mises_equivalent` | +3.9e-4 and +1.4e-6 | Deliberate output rounding (0.1 MPa, k to 0.01, and 0.001 MPa). |
| Anode | ABS Ships (Dec 2017) `CathodicProtection.calculate_anode_resistance` | −17.48 % for L < 4r | It is not established whether the guide gives a short-anode form. The docstring now states that the member has no L ≥ 4r check. |

Table 4. Findings left open, with the reason and the evidence still missing.

Four rows of this table were closed by PRO-119; see the second part below.

Two items found in passing are not part of this job:
- `calm_buoy_fatigue.OrcaFlexTensionReader` refers to an undefined name `io` (ruff F821 at three lines, also on main).
- `docs/registry/implementation-map.yaml` has stale entries on main. The entries for the three edited dispersion files are refreshed here.

## Second part (PRO-119)

### Leftovers of the first part

| Item | Main | Now | Unsafe side on main |
|---|---|---|---|
| `orcaflex.code_check_engine.APIRP2RDInput.plastic_moment` | SMYS·k_T·t(D² + d²)/4, −50.0 % against (D³ − d³)/6 | SMYS·k_T·(D³ − d³)/6, equal to `DNVOSF201Input.plastic_moment_resistance` to 1e-9 | no: lower capacity; the property has no caller |
| `fatigue.sn_curves.get_sn_curve` (pyLife), seawater with CP and in air | knee at (SD, ND = 1e6 or 1e7); log a2 rebuilt from the knee is up to 0.000667 above the table, life below the knee up to +0.1536 % (B1, B2: +0.0576 %) | SD kept; ND lowered to 10^(log a2 − m2·log SD) where the rebuilt log a2 exceeds the table (B1, B2, C1, D, F, F3, W1). Below the knee the life equals Table 2-1/2-2; above it the life is 0.1534 % shorter (B1, B2: 0.0576 %). F1 and W3, whose tabulated log a2 is the higher one, and the classes without an offset keep ND | yes: longer life below the knee |
| `hydrodynamics.wave_spectra.WaveSpectra` | band renormalisation not stated | stated in the class docstring, with its size against the full-spectrum and DNV-RP-C205 forms | not applicable |
| `drilling_riser.envelope.CurrentProfile.drag_load_n_per_m` | ρ = 1025 and Cd = 1.2 fixed and not stated | stated in the docstring | not applicable |

Table 5. Leftovers of Table 4, closed.

The pyLife change follows the desk decision of 20 Dec 2026: the life must never be longer than the one from the shared curve (`fatigue.sn_library`), and the `WoehlerCurve` interface is kept. A `WoehlerCurve` holds one knee and no second intercept, so the knee cycles carry the table rounding. The shorter life above the knee is the stated difference.

Atlas rebuild, `python -m digitalmodel.parametric.refresh --apply` and `scripts/parametric/build_drilling_riser_operability_atlas.py`:

| Atlas | Old id | New id | grid.parquet | validation.json |
|---|---|---|---|---|
| code_check (api-rp-2rd-riser) | b17bb4533347 | 8c9ebd4c9b54 | byte-identical | byte-identical |
| drilling_riser_operability | 669b6421a02c | 982c2e1c718a | byte-identical | byte-identical |
| spectral_fatigue | 1bf57be204c7 | 52e99ba5bdab | byte-identical | byte-identical |
| riser_fatigue | 7066dddf4f0d | f26049f4ead5 | byte-identical | byte-identical |
| mooring_fatigue | 944e46c340e7 | 61baa0489121 | byte-identical | byte-identical |

Table 6. Rebuilt atlases. Only the atlas id, code version and content fingerprint in `manifest.yaml` and `surrogate.json` change.

The two fatigue grids are unchanged because their curves are not affected: the riser-fatigue atlas uses class F1 with cathodic protection, whose tabulated log a2 is above the rebuilt value, and the mooring-fatigue atlas uses DNVGL-OS-E301 chain and rope curves.

`fatigue.weld_fatigue_quickcheck`, which the MCP tool `sn_fatigue_life` on aceengineer.com ports, does not use the one-knee curve: it takes its allowable cycles from the shared curve of `fatigue.sn_library` (log a1 at and above the knee stress, the tabulated log a2 below it), so both segments give the Table 2-1/2-2 value (desk, 20 Dec 2026). Its reference case (class F in air, 90 MPa, above the knee) keeps damage 0.2544881338. Below the knee its life falls by up to 0.1536 % to the table value; the website port is job PRO-131.

### Six more groups

The script `scripts/audits/duplicate_engines/strength_geotech_motion_heat.py` adds six groups: weld and bolt strength, padeye, tubular joint, soil resistance, vessel motion and heat transfer. It writes one CSV per group, `strength_geotech_motion_heat_<group>.csv`, from 50 seeded cases with the columns used above. `tests/structural/test_duplicate_engines_strength_geotech_motion_heat.py` holds one test per group, 6 in all. Where a quantity has one implementation, the comparator is an independent closed-form hand value; that check confirms the transcription only and is not a second implementation.

No member is corrected in these groups: no two members that claim the same formula and edition differ beyond floating-point precision or their stated rounding or tolerance.

Statements of basis are added to 8 members: seakeeping `natural_roll/heave/pitch_period` and `VesselClient.calculate_natural_periods` (g = 9.81), `flange_analysis.calculations.analyze` (0.785 and 3.14), `parachute.deployment_checks.Hardware` (0.707 throat), `parachute.member_check.bolt_shear_check` and `weld_throat_check`, and the three pipeline `get_friction_force` methods. Three of the six tests fail on main, on these statements only. The parachute module report is rebuilt for its source hashes; its numbers are unchanged.

Groups that agree:
- **Weld throat shear** P/(L·a): 3 members, 2.2e-16.
- **Bolt and pin shear** V/(n·πd²/4): 3 members, 2.2e-16.
- **PCC-1-2019 sec. 12 bolt load and torque:** 1 member, against a hand value.
- **Padeye nominal stresses:**
  - pin bearing P/(d·t): 5 members;
  - net tension: 3 members;
  - tear-out on 2(R − Dh/2)·t: 5 members, including both code-check modules divided by their coefficient;
  - loose-fit contact bearing 0.18√(P(1/d − 1/D)Eβ/t): DNV 2.7-3 A.3 and DNVGL-ST-N001 P.2.7 with β = 1.
- **Tubular joint strength:**
  - API RP 2A-WSD (2007) Eq. 4.3-1 T/Y axial, IPB and OPB: 1 member, against a hand value;
  - Efthymiou T/Y axial chord saddle × F1 (DNV-RP-C203 App. B): 2 members, the library within its 3-decimal rounding.
- **Soil resistance:**
  - API RP 2GEO alpha method: 3 members per unit friction, 2 integrated;
  - Nc·Su·A full-base end bearing: 4 members;
  - sand min(βσ', f_lim): 2 members;
  - Brinch Hansen Nq and Nγ: 2 members;
  - pipe-soil Coulomb friction μ·W: 5 members.
- **Vessel motion:**
  - SDOF period 2π√((m + a)/k): 6 members, the capytaine member within its 1e-6 iteration tolerance;
  - roll and pitch from the gyradius: 2 members at matched g;
  - deep-water encounter frequency: 2 members;
  - undamped amplification: 2 members.
- **Heat transfer:** `thermal.lumped_network` matches hand values for cylinder conduction, insulated-pipe U-value, Dittus–Boelter, Gnielinski and flat plate (laminar and turbulent). `lh2_fuel_chain` U·A·ΔT agrees with `node_temperature`.

| Group | Pair | Size | Basis stated |
|---|---|---|---|
| Gasket loads | ASME VIII-1 (2019) App. 2 with 0.785 and 3.14 (`flange_analysis`) / 2023 with π (`process_piping.bolting`) | Wm1 and Wm2 −0.0507 % | now stated in `analyze` |
| Fillet throat | 0.707·leg (`Hardware` default) / leg/√2 | throat −0.0151 % | now stated |
| Padeye tear-out | DNVGL-ST-N001 (2016) P.2.8, coefficient 1.7 / DNV 2.7-3 (2011) A.4, coefficient 2.0 | −15.0 % | yes, clauses in output |
| Padeye contact bearing | N001 P.2.7.4 β = 0.5 / 0.7 / 1.0 / DNV 2.7-3 A.3 | ×√β: −29.29 % / −16.33 % / 0 | yes |
| Natural periods | g = 9.81 (seakeeping, vessel client) / g = 9.80665 | T −0.0171 % | now stated |
| Client heave | box with A33 = M, 2π√(T_d/(0.5g)) / waterplane form without added mass | form-dependent | yes |
| Duct convection | Dittus–Boelter (heating) / Gnielinski | −30.75 % to +7.94 % | yes |

Table 7. Differences in the six new groups that come from a different standard, edition or stated variant. Sizes are the extreme over the 50 cases.

| Group | Member | Difference | Reason | Verdict (PRO-139, #5467) |
|---|---|---|---|---|
| Gasket loads | `flange_analysis.calculations.analyze` | Wm1 and Wm2 −0.0507 % against π | If App. 2-5(c) uses π, the lower required bolt load lies on the unsafe side. The App. 2-5(c) text is not held; the PVEng (2008) example pinned in the tests uses the rounded factors. An owner decision is needed. | Corrected by desk decision: H, Hp, Wm2 and HD use π. Whether App. 2-5(c) prints 0.785 and 3.14 is not established, because the text is not held. Wm1 and Wm2 rise by 0.0507 %, and both gasket members now agree exactly. The PVEng values hold within their printed precision; operating J is 0.09414 against the printed 0.094. Hand test: `tests/structural/test_engine_findings_t8_5467.py`. |
| Fillet throat | `parachute.deployment_checks.Hardware.weld_throat_in` | throat −0.0151 % | Rounding on the higher-demand side. A change alters the generated parachute report values. | Corrected: throat = leg / √2 = 0.0848528 in for the 0.120 in leg (+0.0151 %). The parachute module report was rebuilt with `build_parachute_module_report.py` and is byte-identical; it does not carry the throat. |
| Pipe-soil friction | `buckling_common`, `lateral_buckling`, `upheaval_buckling` `get_friction_force` | not established | The normal force is μ × "mass in water". Whether that input is a mass or a weight per length is not established; the unit convention of the `pipe_properties` mass entries is the missing evidence. | Evidence found: `pipe_properties` forms mass from lb/in³ densities and in² areas, so the entry is lb/in, equal to lbf/in at standard gravity, and the US-unit inputs gave the right force. An SI caller giving kg/m would be low by g. `pipeline.soil.submerged_load_basis` must now be `weight_per_length` (lbf/in) or `mass_kg_per_m` (× 9.80665, then converted to lbf/in, the unit of every consumer). A missing or other value is refused. This also applies to the trench model. The two example inputs and the pipeline base config state `weight_per_length`, and their values are unchanged. Hand test: `tests/subsea/pipeline/test_friction_load_basis_5467.py`. |
| Tubular joint | `jacket_topside.joint_checks.joint_strength_uc` | single implementation | No ISO 19902, NORSOK N-004 or DNV joint-strength member exists in src/, so no cross-standard comparison is possible. The API RP 2A-WSD text is not held; the hand check reproduces the equations in the code. | Still open: there is still no second member, and the API RP 2A-WSD text is not held. |
| Vessel motion | diffraction RAOs | not compared | Only SDOF amplification is compared. Comparing RAOs needs solver output. | Still open: a comparison needs two diffraction results for the same hull. This pass did not establish such a pair in the repository. |
| Heat transfer | pipe cooldown | not established | No cooldown implementation exists in src/. | Still open: src/ still has no cooldown implementation. |

Table 8. Findings left open in the six new groups, with the reason and the evidence still missing.

## Fatigue thickness correction (#5433, family D3 of #4949)

| Member | Exponent default | Below 25 mm | Result on main before 22 Dec 2026 |
|---|---|---|---|
| `fatigue.damage.thickness_correction` | 0.25 | no credit | agrees |
| `ansys.fatigue_postprocessor.calculate_thickness_correction` | 0.20 (or the config exponent) | no credit | agrees |
| `subsea.pipeline.free_span._bilinear_sn.get_sn_curve` | DNV class exponent | no credit | agrees |
| `structural.fatigue.sn_curves.ThicknessCorrection.apply_thickness_effect` | DNV class exponent, else 0.25 | credit for non-DNV curves | 10 mm, k 0.25: life x1.99 (unsafe); now no credit |

Table 9. The four thickness-correction members, run on 50 thicknesses from 5 mm to 100 mm with k 0.20 and 0.25. With the same exponent all four now give a stress factor of max((t/25)^k, 1), the DNV-RP-C203 (October 2011) Sec. 2.4.3 form. The exponent defaults differ, and each member states its own default. No committed example uses a non-DNV curve below 25 mm, so no published number changes. Test: `tests/structural/test_duplicate_engines_fatigue_spectra.py::test_thickness_correction_members_give_the_same_stress_factor`.

## Spectral fatigue (#5433, family D5 of #4949)

| Method | Members | Largest relative difference |
|---|---|---|
| Narrow band, one slope | `fatigue.spectral_fatigue.narrow_band_damage` (reference), `structural.fatigue.frequency_domain.NarrowBandMethod`, `SingleMomentMethod`, `structural.spectral_fatigue.narrow_band_damage` (moments in Hz, N = T/Tz) | 2.3e-15 |
| Narrow band, DNV-D two slopes | `subsea.viv_analysis.measured_damage.narrow_band_damage_rate` (incomplete gamma functions), `NarrowBandMethod` on the same two-slope curve | 1.3e-14 |
| Dirlik (1985) | `fatigue.spectral_fatigue.dirlik_damage`, `DirlikMethod` | 1.1e-15 |
| Benasciutti-Tovo BT2 | `fatigue.spectral_fatigue.benasciutti_tovo_damage`, `TovoBenasciuttiMethod` | 7.2e-16 |

Table 10. Spectral fatigue members compared on 50 cases (10 stress PSDs with irregularity factor α2 from 0.56 to 0.997, times the slopes 3, 3.5, 4, 4.38 and 5 with log10(a) 12.164). The two-slope check uses 5 RMS stresses from 0.5 MPa to 200 MPa.

All members of each method agree to floating-point precision, so no member is corrected. Wirsching-Light has one member, `fatigue.spectral_fatigue.wirsching_light_damage`, so it has no comparison. Test: `tests/structural/test_duplicate_engines_spectral_fatigue.py`. Neither wide-band method exceeds narrow-band damage in the 50 cases above. In a separate bimodal test at slope 3, both Dirlik implementations give 1.02916 times the narrow-band damage. Family D8 (plotting) is still to be compared; D6 and D7 are below.

## Miner sum (#5433, family D2 of #4949)

| Member | S-N curve object | Largest relative difference |
|---|---|---|
| `fatigue.damage.miner_damage` (reference) | pyLife `WoehlerCurve`, knee at (N0, S0) | 0 |
| `fatigue.histogram_rebin.histogram_damage` (k = 0.5) | (log a1, m1, log a2, m2) | 7.8e-15 |
| `structural.fatigue.damage_accumulation.LinearDamageAccumulation` | `PowerLawSNCurve`, `BilinearSNCurve`, `analysis.MultislopeSNCurve` | 6.7e-15 |
| `fatigue.fatg.fatg_sea_state_damage` | one slope, nine block-heading bins | below 1e-9 |
| `fatigue.fatigue_margin.rainflow_miner_damage` (no mean correction) | one slope, its own rainflow cycles | below 1e-9 |

Table 11. Linear Miner sums compared on 50 cases: 10 stress-range histograms (1 to 40 bins, 0.5 MPa to 400 MPa, several straddling the knee) times 5 curves: single slopes m = 3, 4 and 5 with log a 12.164, and the DNV-RP-C203 (October 2011) Table 2-1 two-slope curves D and F in air (checked against page 18 of [the October 2011 edition](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2011-10/RP-C203.pdf): D log a1 12.164, log a2 15.606; F log a1 11.855, log a2 15.091; m1 3.0, m2 5.0). FATG and the rainflow member run on 3 and 2 slopes against their own bins. The FATG and rainflow members agree within the test tolerance of 1e-9 relative, with no absolute floor. With the same curve all members agree, so no member is corrected.

Two curve conventions differ, and each states its own. `PowerLawSNCurve` with one slope caps life at `cutoff_cycles` (default 1e7) above the fatigue limit; with the default cap the damage in these cases is up to 6.7e4 times the uncapped sum, on the side of shorter life. `BilinearSNCurve` places the slope change at `transition_cycles`; with 1e7 in place of the knee N0 (1.0023e7 for curve D) the damage is up to 9.5e-7 relative higher, also on the side of shorter life. The comparison passes N0 and an infinite cap. `ModifiedMinersRule` and `NonlinearDamageAccumulation` are not linear sums and are not in this family. Test: `tests/structural/test_duplicate_engines_miner_sum.py`.

## S-N fitting (#5433, family D6 of #4949)

| Member | Method | Largest relative difference in m and log a |
|---|---|---|
| `structural.fatigue.sn_curves.SNDataFitting.fit_power_law` (reference) | least squares on every row | 0 |
| `fatigue.woehler_fitting._fallback_log_regression` | least squares on the failures | below 1e-9 |
| `fatigue.woehler_fitting.fit_woehler_curve`, `method="elementary"` | pyLife `Elementary`, finite zone | below 1e-9 |
| `fatigue.fatlas_benchmark.fit_sn` | maximum likelihood, run-outs right-censored | below 1e-6 (optimiser tolerance) |

Table 12. S-N fitting members compared on 50 failure-only data sets: 5 generating curves (m 3 with log a 12.164 and 11.855, m 3.5 with 13.0, m 4 with 13.5, m 5 with 15.606) times 10 seeds of `generate_test_data`, run-outs dropped. Each data set has 16 failures. With normal scatter in log life and no censoring, maximizing the likelihood minimizes the sum of squared residuals. All four slopes and intercepts agree. For failure-only data pyLife 2.3.0 reports SD = 0 but evaluates ND at 0.1 MPa (`Elementary._transition_cycles`). The comparison recovers log a as log10(ND) + m log10(0.1) in that case.

When the cycles spanned more than 100 times, `fit_power_law` set the fatigue limit to the 10th-percentile test stress, below which `PowerLawSNCurve` gives infinite life. Every row of that function is a failure, so the limit fell above stresses where specimens failed: in 31 of the 50 data sets the limit was 70 MPa while two specimens each failed at 60 MPa, and those 62 failed specimens had infinite fitted life (unsafe). The fatigue limit is now 0.0: failure-only data do not establish one. The function also refuses NaN, infinite, zero or negative, boolean, complex, time and text entries, missing or duplicate columns and a single stress level (stresses within 1e-9 relative count as one). The fit requires decreasing life with increasing stress. A horizontal line has no unique inverse, and constant lives leave R² undefined. The fitted curve must give finite positive life at every test stress before the cycle cap. No caller in `src/` or `examples/` uses it, so no published number changes.

One difference of method stays, and each member states it. `fit_power_law` does not recognise run-outs. On the 50 data sets with their 4 run-outs each counted as failures, its uncapped log-linear prediction at the highest test stress is 0.033 to 0.056 in log10 N longer than the censored `fit_sn` fit (unsafe), and at the lowest test stress 0.11 to 0.19 shorter. Its docstring now says to give failures only or use `fit_sn`. pyLife `MaxLikeFull` (`method="maxlike"`) is not in this comparison. Test: `tests/structural/test_duplicate_engines_sn_fitting.py`.

## Critical plane (#5433, family D7 of #4949)

| Member | Input | Before | Now |
|---|---|---|---|
| `fatigue.multiaxial_fatigue.findley_critical_plane` (reference) | stress ranges, R = -1 | signed normal amplitude: lower in 16 of 50 cases, by up to 101 % | plane search on the +range/2, -range/2 history |
| `structural.fatigue.damage_accumulation.CriticalPlaneAnalysis`, `criterion="findley"` | stress tensor history | no plane search: 2 (max abs tau_xy + k mean sigma_xx); lower in 48 of 50 cases, by up to 100 % | same plane search on the history |

Table 13. Findley members compared on 50 cases: 10 in-plane, fully reversed, proportional stress states (uniaxial, shear, biaxial, mixed signs, one built as 15 x 0.4 and 0.1 x 3 MPa) times k = 0, 0.2, 0.3, 0.5 and 1.0. Both members now call the shared `fatigue.multiaxial_fatigue.findley_history_range`: on planes normal to the xy-plane at 1 degree steps, the largest tau_a + k sigma_n,max (Findley 1959), returned as twice that value. They agree to 1e-9 relative plus the 0.0005 MPa rounding of the reference.

Two defects are corrected, both unsafe. A lower equivalent stress gives a longer life. `CriticalPlaneAnalysis` used the shear peak of the xy component and the mean of sigma_xx, with no plane search. A uniaxial 100 MPa range gave 0 in place of 50 (k + sqrt(1 + k^2)) MPa, for example 80.899 MPa at k = 0.5 on the 1 degree grid (closed form 80.902). `findley_critical_plane` used the signed normal amplitude, so reversing every component changed the result. At R = -1 the states s and -s are the same load, half a cycle apart. The uniaxial range -100 MPa at k = 0.5 gave 30.899 MPa in place of 80.899 MPa. With sigma_x -120, sigma_y -40 and tau_xy 25 MPa at k = 1.0 it gave -2.0 MPa in place of 146.698 MPa. Only states whose critical plane carries a negative normal amplitude change, so sigma_x + sigma_y >= 0 gives the same number as before. The FATLAS multiaxial benchmark passes non-negative ranges, so its results do not change.

The two members keep different k defaults, and each states its own: 0.3 for `findley_critical_plane` and 0.5 for `CriticalPlaneAnalysis`. Both search in-plane planes only and refuse out-of-plane components, so an equibiaxial state has zero shear on every searched plane. For same-sign in-plane principal stresses this restriction can underestimate the maximum over all plane orientations. Both members and the shared search refuse masked, NaN, infinite, boolean, text, None, complex and time entries and a negative k. The shared search accepts one or more rows of three finite stresses and a positive integer angle count. It retains plane extrema across blocks of rows. `CriticalPlaneAnalysis` also refuses masked entries and a history whose shape is not (n >= 1, 6). The Brown-Miller and SWT options of `CriticalPlaneAnalysis` have one member each, so they are not compared. Test: `tests/structural/test_duplicate_engines_critical_plane.py`.
