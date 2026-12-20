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

The MCP tool `sn_fatigue_life` on aceengineer.com ports `weld_fatigue_quickcheck`, which uses this curve. Its reference case (class F in air, 90 MPa, above the knee) moves from damage 0.2544881338 to 0.2548790875 (×1/0.998466). `tests/contracts/mcp_ported_functions.yaml` is updated; the website port still anchors the knee at 1e7 cycles and needs the same change.
