# Independent check, pipe tools (group A)

**91 of 97 cases pass on 14 tools.** The 6 failures are all in `ovality_collapse`. The captured tool takes SMYS as the yield strength in the plastic collapse term, but DNV-OS-F101 uses f_y = (SMYS - f_y,temp) α_U, which is 0.96 SMYS for the material case assumed here (no temperature de-rating, α_U = 0.96). As a result it returns collapse pressures 0.3 to 4.2 % too high (unconservative). This is aceengineer-website#510: digitalmodel fixed the same fault in #5792, but the captured revision still uses SMYS. The plastic pressure alone is 1 / 0.96 − 1 = 4.17 % high in all six cases. The other 13 tools pass every case.

The same cases were also run through the digitalmodel functions that the tools port (main at `3767fcee6`): **all 96 cases pass**, and 90 compare returned numbers and 6 check input rejections (235 matching rows and 70 tool-only fields). The three faults this check found and filed are fixed on main, and their cases now pass: #6195 (`api_combined_loading_external_check` accepted D/t above 50, a limit that `slay_bending_check` enforces; fixed by #6450), #6187 (a negative MAOP when the wall is consumed) and #6188 (`api_burst_pressure` returned NaN for a NaN D or t), both fixed by #6218. The unusual-input tests also passed on two faults filed earlier and since fixed (NumPy integers in `compare_b31_wall_thickness`, #5992 and #6174). A NaN surface pressure in `seabed_pressure` (#6029) is fixed on main by #6130. PR #6482 corrected standard gravity to 9.80665 m/s² (#6179). The seabed cases supply gravity explicitly.

Tools covered: `pipe_burst`, `pipe_collapse`, `pipe_combined_loading`, `pipe_pressure_containment_dnv`, `pipe_wall_thickness`, `pipe_bending_external_pressure`, `ovality_collapse`, `propagating_buckle`, `submerged_pipe_weight`, `slay_strain`, `thermal_growth`, `jtube_pull_in`, `morison_pipe_loads`, `seabed_pressure`.

## What is compared

- [`cases.py`](cases.py) holds 97 cases, 6 to 9 per tool, of four kinds: typical, at a limit, in a non-linear region, and unusual inputs (zero values, JSON integers, refusals). The expected value of each case is computed in that file from a published closed form, or taken from a published worked example: OpenStax Example 1.2 (the Golden Gate bridge: 1275 × 0.000012 × 55 = 0.8415 m, printed as 0.84 m), OpenStax Example 14.1 (the dam, 392000 Pa) and the BSEE 1999 API RP 1111 burst example. None is copied from a tool, from digitalmodel or from a capture. Each case states its units and a relative tolerance: 1e-9 for closed forms, 1e-12 for the exact psi definition, 1e-8 for the ovality cubic, 1e-7 for the RK4 J-tube bend, and 1e-4 to 2e-3 for examples published to 3 to 5 figures.
- [`observations.json`](observations.json) holds the tool responses. They were captured from `mcp-server/local.js` of aceengineer-website at commit `c6f946f` ([`capture.py`](capture.py)). This is the same handler and the same commit that the public service reported in `code.commit` on 23 Dec 2026. As a check, one case per tool was called on the public service, and all 14 matched the capture exactly ([`live_spot_check.json`](live_spot_check.json)). Each observation records its `response` type: `result`, `refused` (the tool's "Input refused." rejection), `tool_error`, `rpc_error` or `no_reply`. A refusal case passes only on `refused`, so a missing reply or a server fault cannot pass it; all 7 captured refusals are `refused`. The type was added to the stored capture by the same rule that `capture.py` now applies; the capture was not re-run. The capture also sends raw JSON with `NaN`, which gets a JSON-RPC parse error (`rpc_error`), and `1e400`, which is refused as "a number too large to represent".
- [`engine.py`](engine.py) runs each case through the digitalmodel function that the tool's `portedFrom` names, converting units. Cases that test only a rule of the tool's input schema are skipped there: radius below 10 D. Only fields listed in `TOOL_ONLY` may be missing from a function result. They appear as `not returned` in `engine_results.csv`. Other missing fields fail. A case with no judged field stops the check, so three cases whose tool fields are only verdicts also carry `engine_expected` numbers: the external pressure and both limit depths for `propagating_buckle/between_limits` (620.137070 < 697.654 < 775.171337 m, 7.0150853835 MPa), the external and propagating pressures for `deep` (30.16575 and 7.794541589 MPa), and the MAOP for `pipe_pressure_containment_dnv/design_within` (35.7764077008 MPa, 7.008e-7 MPa above the design pressure, more than the 3.6e-8 MPa tolerance). A refusal counts only when the `ValueError` or `TypeError` is raised inside digitalmodel; the same exception from an adapter line is an `adapter_error` and fails.
- [`check.py`](check.py) judges both sets of results and writes [`results.csv`](results.csv) (tools) and [`engine_results.csv`](engine_results.csv) (functions). A failing case must carry the number of its issue. The tests in `tests/benchmarks/test_mcp_pipe_tools_check.py` replay both sets and run two unusual-input sweeps on the functions: NaN and infinity in the first numeric input of each tool (each must be refused by digitalmodel), and NumPy scalars (`int64` and `int32` integers, `float64`) in each of the 90 non-refusal cases. Further tests feed a refusal case a missing reply, JSON-RPC internal and parse errors, a tool fault, an adapter exception and an unclassified error (each must fail), and a result missing every expected field.

```sh
python -B benchmarks/mcp_independent_check/pipes/check.py            # replay the tools, standard library only
python -B benchmarks/mcp_independent_check/pipes/check.py --engine   # the digitalmodel functions
python -B benchmarks/mcp_independent_check/pipes/capture.py --server <website>/mcp-server/local.js --commit <sha>
```

## Units and defaults: tool against code

| tool | tool units and defaults | digitalmodel function | agree? |
|---|---|---|---|
| pipe_burst | m, MPa; no default factor (factor, net pressure and type together) | m, MPa; without factor and basis, pipeline design 0.72 | yes; the tool is stricter |
| pipe_collapse | m, MPa; E and nu required; the depth check takes only E 207000, nu 0.3; rho 1025, g 9.81 | same constants (`_E_STEEL`, `_NU_STEEL`, `_RHO_SW`, `_G`) | yes |
| pipe_combined_loading | tension in kN | `T_e` in N; `phi` default 0.90 | yes (kN x 1000); the tool requires `load_condition` |
| pipe_pressure_containment_dnv | tolerance %, allowance m, de-rating MPa, all default 0; class required | same units, defaults 0; class default normal | yes |
| pipe_wall_thickness | MPa, mm | Pa, m | yes |
| pipe_bending_external_pressure | strain and ovality in % | fractions; `in-place` spelled with a hyphen | yes |
| ovality_collapse | ovality required; no alpha_U, no alpha_fab | f_0 default 0.005; f_y = 0.96 SMYS; alpha_fab default 1 | **no**: aceengineer-website#510 |
| propagating_buckle | rho default 1025, g 9.81 | same | yes |
| submerged_pipe_weight | kg/m3, m; g 9.81 | same | yes |
| slay_strain | ovality %; no defaults for the check | fraction; no defaults | yes |
| thermal_growth | m, 1/°C, °C | consistent units | yes |
| jtube_pull_in | degrees, kN, m | radians, kN, m | yes |
| morison_pipe_loads | SI, all coefficients required | same | yes |
| seabed_pressure | g and surface pressure required | g default `G_STANDARD` = 9.80665, surface default 0 | yes for explicit inputs |

## Sources

The original check cites public sources for each formula and records assumptions in `SOURCES`. The links are at the top of `cases.py`. A value that only one acceptable source states is marked *assumed* in `SOURCES`. These are: the thin-wall burst form and the switch at D/t = 15, f_d 0.90 and the riser factor 0.75, the incidental factor 0.90, the collapse factor 0.6 for cold-expanded pipe (BSEE-R only; UKM gives 0.7 for collapse and 0.8 for propagation, not 0.6), the numerical factors 0.90/0.96/0.96 of Eq. (8) (Smith slide 16 only; Orcina takes the factor as a variable), the exponent 2.4 and f_p 0.80, the D/t <= 50 limit of Eq. (13) and the way the safety factor enters it, the DNV wall deductions for fabrication tolerance and corrosion, γ_SC 1.046 and 1.308 and the low-class test factor 1.03 (found only in DNV's own PDFs), f_y = 0.96 SMYS as the collapse yield strength, the lift expression 0.5 ρ C_L D U² (Orcina line theory only; the MIT handout covers horizontal drag and inertia), the B31.1 equation, and g = 9.81 as the F109 constant. The DNV burst form, f_cb, α_U 0.96, γ_m 1.15, γ_inc 1.10 and γ_SC 1.138 have a second source, a published subsea reliability study (Eqs. 3-7); TVB covers external collapse only. The B31.4 form without T is 49 CFR 195.106(a); 30 CFR 250.1002(a) carries T and refers to B31.8, so it matches the B31.4 form only at T = 1 (leaving out T = 0.967 in the hot gas case would give 10.53125 mm instead of 10.856515 mm). No unofficial copy of a standard was used, and no standard text is quoted. It is not established whether the May 2011 errata to API RP 1111 changes the collapse factor of Eq. (13): its text is not public. The tools note this themselves.

The independent replay checked the bridge, dam, buoyancy, friction and drag against [OpenStax University Physics](https://github.com/openstax/osbooks-university-physics-bundle) (vol. 2 §1.3 and vol. 1 §§14.1, 14.4, 6.2 and 6.4) and the psi conversion against [SciPy constants](https://github.com/scipy/scipy/tree/main/scipy/constants). Independent confirmation of the API, DNV, B31 and CFR clauses, the BSEE example, the Morison inertia and lift references, and the bending and pull-in references is **not established** in this replay because those publications were inaccessible. The arithmetic uses the stated assumptions.

## Cases

| tool | case | kind | expected (unit) | tool | function | largest rel. diff. | source |
|---|---|---|---|---|---|---|---|
| pipe_burst | thin_wall | typical | burst_pressure_mpa = 45.7641 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | thick_wall | nonlinear | burst_pressure_mpa = 108.694 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | d_over_t_15 | limit | burst_pressure_mpa = 63.4294 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | bsee_1999_example | typical | burst_pressure_mpa = 17.8236 MPa | pass | pass | 1.3e-05 | bsee-smith-1999 |
| pipe_burst | design_pass | typical | allowable_pressure_mpa = 32.9502 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | riser_incidental_fail | typical | allowable_pressure_mpa = 30.8908 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | test_at_limit | limit | burst_pressure_mpa = 28.26 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | zero_pressure_integers | unusual | burst_pressure_mpa = 22.7308 MPa | pass | pass | 0.0e+00 | api1111-burst |
| pipe_burst | factor_without_type | unusual | refuse | pass | pass | 0.0e+00 | api1111-burst |
| pipe_collapse | typical | typical | collapse_pressure_mpa = 34.1475 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | thin_elastic | nonlinear | collapse_pressure_mpa = 3.56737 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | thick_yield | nonlinear | collapse_pressure_mpa = 88.289 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | seamless_1500m | typical | water_pressure_mpa = 15.0829 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | dsaw_2500m | typical | allowable_pressure_mpa = 20.4885 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | zero_depth | limit | water_pressure_mpa = 0 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_collapse | other_modulus | unusual | collapse_pressure_mpa = 33.5767 MPa | pass | pass | 0.0e+00 | api1111-collapse |
| pipe_combined_loading | operational | typical | burst_pressure_mpa = 45.7641 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | extreme | typical | burst_pressure_mpa = 45.7641 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | hydrotest | typical | burst_pressure_mpa = 45.7641 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | pressure_at_limit | limit | burst_pressure_mpa = 28.26 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | compression | unusual | utilisation = 0.485448 - | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | thick_wall | nonlinear | burst_pressure_mpa = 108.694 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_combined_loading | tension_only | limit | burst_pressure_mpa = 45.7641 MPa | pass | pass | 0.0e+00 | api1111-combined |
| pipe_bending_external_pressure | installation | typical | utilisation = 0.453952 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | in_place | typical | utilisation = 0.597182 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | pressure_only_dsaw | limit | utilisation = 0.620837 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | bending_only_round | limit | utilisation = 0.244453 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | d_over_t_50 | limit | utilisation = 1.06415 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | high_strain_fail | nonlinear | utilisation = 1.15302 - | pass | pass | 0.0e+00 | api1111-bending |
| pipe_bending_external_pressure | d_over_t_above_50 | unusual | refuse | pass | pass | 0.0e+00 | api1111-bending |
| propagating_buckle | typical | typical | propagating_buckle_pressure_mpa = 7.79454 MPa | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | shallow | typical | external_pressure_mpa = 1.00553 MPa | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | between_limits | nonlinear | depth_exceeds_arrestor_limit = True - | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | deep | typical | depth_exceeds_arrestor_limit = True - | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | density_1030 | unusual | transition_water_depth_m = 771.408 m | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | zero_depth | limit | external_pressure_mpa = 0 MPa | pass | pass | 0.0e+00 | api1111-propagation |
| propagating_buckle | thin_d_over_t_30 | nonlinear | propagating_buckle_pressure_mpa = 3.06477 MPa | pass | pass | 0.0e+00 | api1111-propagation |
| pipe_pressure_containment_dnv | normal | typical | burst_resistance_mpa = 51.5026 MPa | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | high_tol_corr | typical | burst_resistance_mpa = 34.7841 MPa | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | low_test_governs | nonlinear | burst_resistance_mpa = 51.5026 MPa | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | tensile_governs | nonlinear | burst_resistance_mpa = 53.2443 MPa | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | derated | typical | burst_resistance_mpa = 48.0691 MPa | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | design_within | limit | design_pressure_within_maop = True - | pass | pass | 0.0e+00 | dnv-f101-containment |
| pipe_pressure_containment_dnv | wall_consumed | unusual | refuse | pass | pass | 0.0e+00 | dnv-f101-containment |
| ovality_collapse | typical | typical | collapse_pressure_mpa = 36.2947 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| ovality_collapse | round | limit | collapse_pressure_mpa = 42.4131 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| ovality_collapse | max_ovality | limit | collapse_pressure_mpa = 20.1591 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| ovality_collapse | thin_elastic | nonlinear | collapse_pressure_mpa = 1.93343 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| ovality_collapse | thick_plastic | nonlinear | collapse_pressure_mpa = 81.3 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| ovality_collapse | tiny_ovality | unusual | collapse_pressure_mpa = 42.4131 MPa | FAIL aceengineer-website#510 | pass | 4.2e-02 | dnv-f101-collapse |
| pipe_wall_thickness | b31_4 | typical | governing_code = ASME B31.4 - | pass | pass | 0.0e+00 | asme-b31 |
| pipe_wall_thickness | b31_8_class3_hot | typical | governing_nominal_thickness_mm = 10.8565 mm | pass | pass | 0.0e+00 | cfr-192-105 |
| pipe_wall_thickness | b31_3 | typical | governing_nominal_thickness_mm = 5.15143 mm | pass | pass | 0.0e+00 | asme-b31 |
| pipe_wall_thickness | b31_1_welded | typical | governing_nominal_thickness_mm = 6.41475 mm | pass | pass | 0.0e+00 | asme-b31 |
| pipe_wall_thickness | all_four | nonlinear | governing_code = ASME B31.1 - | pass | pass | 0.0e+00 | asme-b31 |
| pipe_wall_thickness | b31_4_f_max | limit | governing_nominal_thickness_mm = 10.9558 mm | pass | pass | 0.0e+00 | asme-b31 |
| pipe_wall_thickness | small_bore_integers | unusual | governing_nominal_thickness_mm = 1.73611 mm | pass | pass | 0.0e+00 | asme-b31 |
| submerged_pipe_weight | bare_empty | typical | submerged_weight_n_per_m = 356.253 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | concrete_flooded | typical | submerged_weight_n_per_m = 4080.53 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | buoyant | nonlinear | submerged_weight_n_per_m = -1107.89 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | gas_filled | typical | submerged_weight_n_per_m = 432.571 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | fresh_water | unusual | submerged_weight_n_per_m = 241.62 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | integers | unusual | submerged_weight_n_per_m = -2000.35 N/m | pass | pass | 0.0e+00 | archimedes |
| submerged_pipe_weight | tool_minima | limit | submerged_weight_n_per_m = 1.88073 N/m | pass | pass | 0.0e+00 | archimedes |
| slay_strain | geometry_only | typical | sagbend_strain = 0.00107967 - | pass | pass | 0.0e+00 | bend-strain |
| slay_strain | checked | typical | sagbend_strain = 0.00107967 - | pass | pass | 0.0e+00 | api1111-bending |
| slay_strain | radius_10d | limit | sagbend_strain = 0.05 - | pass | pass | 0.0e+00 | bend-strain |
| slay_strain | amplified | nonlinear | overbend_utilisation = 0.158357 - | pass | pass | 0.0e+00 | api1111-bending |
| slay_strain | pressure_uses_all | nonlinear | sagbend_allowable_strain = 0 - | pass | pass | 0.0e+00 | api1111-bending |
| slay_strain | partial_check | unusual | refuse | pass | pass | 0.0e+00 | api1111-bending |
| slay_strain | radius_below_10d | unusual | refuse | pass | n/a | 0.0e+00 | bend-strain |
| thermal_growth | openstax_bridge | typical | free_growth_m = 0.84 m | pass | pass | 1.8e-03 | openstax-thermal |
| thermal_growth | pipeline_spool | typical | free_growth_m = 0.702 m | pass | pass | 0.0e+00 | openstax-thermal |
| thermal_growth | cooling | unusual | free_growth_m = -1.02 m | pass | pass | 0.0e+00 | openstax-thermal |
| thermal_growth | zero_length | limit | free_growth_m = 0 m | pass | pass | 0.0e+00 | openstax-thermal |
| thermal_growth | upper_limits | limit | free_growth_m = 5000 m | pass | pass | 0.0e+00 | openstax-thermal |
| thermal_growth | integers_zero_alpha | unusual | free_growth_m = 0 m | pass | pass | 0.0e+00 | openstax-thermal |
| seabed_pressure | openstax_dam | typical | seabed_pressure_pa = 392000 Pa | pass | pass | 0.0e+00 | openstax-pressure |
| seabed_pressure | seawater_1000m_abs | typical | seabed_pressure_pa = 1.01531e+07 Pa | pass | pass | 0.0e+00 | openstax-pressure |
| seabed_pressure | zero_height | limit | seabed_pressure_pa = 101325 Pa | pass | pass | 0.0e+00 | openstax-pressure |
| seabed_pressure | trench_12000m | limit | seabed_pressure_pa = 1.23858e+08 Pa | pass | pass | 0.0e+00 | openstax-pressure |
| seabed_pressure | one_psi | unusual | seabed_pressure_psi = 1 psi | pass | pass | 0.0e+00 | psi |
| seabed_pressure | mud_column | typical | seabed_pressure_pa = 5.2974e+07 Pa | pass | pass | 0.0e+00 | openstax-pressure |
| morison_pipe_loads | typical | typical | drag_n_per_m = 278.964 N/m | pass | pass | 0.0e+00 | morison |
| morison_pipe_loads | reversed | nonlinear | drag_n_per_m = -278.964 N/m | pass | pass | 0.0e+00 | morison |
| morison_pipe_loads | inertia_only | limit | drag_n_per_m = 0 N/m | pass | pass | 0.0e+00 | morison |
| morison_pipe_loads | drag_only | limit | drag_n_per_m = 581.175 N/m | pass | pass | 0.0e+00 | morison |
| morison_pipe_loads | opposed | nonlinear | drag_n_per_m = 123.984 N/m | pass | pass | 0.0e+00 | morison |
| morison_pipe_loads | max_velocity | limit | drag_n_per_m = 43050 N/m | pass | pass | 0.0e+00 | morison |
| jtube_pull_in | vertical_lift | typical | top_tension_kn = 140 kN | pass | pass | 0.0e+00 | capstan |
| jtube_pull_in | incline_30 | typical | top_tension_kn = 38.6603 kN | pass | pass | 0.0e+00 | capstan |
| jtube_pull_in | capstan_quarter | nonlinear | top_tension_kn = 68.4554 kN | pass | pass | 0.0e+00 | capstan |
| jtube_pull_in | j_shape_weighted | nonlinear | top_tension_kn = 145.759 kN | pass | pass | 0.0e+00 | string-ode |
| jtube_pull_in | no_friction_no_back | limit | top_tension_kn = 90 kN | pass | pass | 0.0e+00 | capstan |
| jtube_pull_in | product_bending | typical | peak_bending_stress_mpa = 183.289 MPa | pass | pass | 0.0e+00 | bend-strain |
| jtube_pull_in | short_line | unusual | refuse | pass | pass | 0.0e+00 | capstan |
| jtube_pull_in | kinked_path | unusual | refuse | pass | pass | 0.0e+00 | capstan |

Screening result. Verify with a qualified engineer before use.
